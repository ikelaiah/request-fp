unit Request.TLS;

{$mode objfpc}{$H+}{$J-}

interface

uses
  SysUtils, fphttpclient, opensslsockets, Request.Proxy, Request.Digest;

type
  { Raised internally and mapped to ECertificateError by Request. }
  ETLSVerificationError = class(Exception);

  TClientCertificateFiles = record
    CertificateFile, KeyFile: string;
  end;

  { Per-client configuration, also used for every redirect and retry. }
  TRequestHTTPClient = class(TFPHTTPClient)
  private
    FUseClientCertificate: Boolean;
    procedure SetUseClientCertificate(Enabled: Boolean);
  protected
    procedure ConnectToServer(const AHost: string; APort: Integer;
      UseSSL: Boolean = False); override;
  public
    CABundle: string;
    ClientCertificate: TClientCertificateFiles;
    Tunnel: TConnectTarget;
    UseEnvironmentProxy: Boolean;
    RequestDigest: TDigestAuth;
    Digest: PDigestAuth; // Borrows either RequestDigest or the session's state.
    procedure ConfigureProxy(const ExplicitProxy: TProxySettings; TrustEnv: Boolean);
    procedure ApplyProxy(const Settings: TProxySettings);
    function RequestTarget(const URL: string): string;
    procedure PrepareDigestRetry(const URL: string); virtual;
    property UseClientCertificate: Boolean read FUseClientCertificate
      write SetUseClientCertificate;
  end;

  TVerifiedSocketHandler = class(TOpenSSLSocketHandler)
  private
    FPeerHost, FPeerError: string;
    FPeerChecked: Boolean;
    procedure ConfigureClientCertificate;
    function ConnectThroughProxy(const Host: string): Boolean;
  protected
    function InitContext(NeedCertificate: Boolean): Boolean; override;
  public
    CABundle: string;
    ClientCertificate: TClientCertificateFiles;
    Tunnel: TConnectTarget;
    function Connect: Boolean; override;
  end;

implementation

uses
  ctypes, dynlibs, ssockets, sockets, openssl, URIParser
  {$IFDEF WINDOWS}, JwaWinCrypt{$ENDIF};

{$IF DEFINED(WINDOWS) OR DEFINED(DARWIN)}
  {$DEFINE NATIVE_TRUST}
{$ENDIF}

const
  IdentityMismatch = 'hostname or IP address does not match the certificate';

{ Resolve against the exact OpenSSL pair loaded by FPC. Its 3.2.2 bindings
  lack the SAN helpers and the OpenSSL 3 peer certificate accessor. }
function RequireSymbol(LibraryHandle: TLibHandle; const Name: string): Pointer;
begin
  Result := GetProcedureAddress(LibraryHandle, Name);
  if Result = nil then
    raise ETLSVerificationError.Create('OpenSSL is missing ' + Name);
end;

function IsIPAddress(const Host: string): Boolean;
var
  Address: in_addr;
begin
  Result := (Pos(':', Host) > 0) or TryStrToHostAddr(Host, Address);
end;

procedure CheckIdentity(Leaf: Pointer; const Host: string);
const
  X509_CHECK_FLAG_NO_PARTIAL_WILDCARDS = $04;
  X509_CHECK_FLAG_NEVER_CHECK_SUBJECT = $20;
var
  CheckHost: function(Cert: Pointer; Name: PAnsiChar; Len: SizeUInt;
    Flags: cuint; PeerName: PPAnsiChar): cint; cdecl;
  CheckIP: function(Cert: Pointer; IP: PAnsiChar; Flags: cuint): cint; cdecl;
  Match: cint;
begin
  if IsIPAddress(Host) then
  begin
    Pointer(CheckIP) := RequireSymbol(SSLUtilHandle, 'X509_check_ip_asc');
    Match := CheckIP(Leaf, PAnsiChar(Host), 0);
  end
  else
  begin
    Pointer(CheckHost) := RequireSymbol(SSLUtilHandle, 'X509_check_host');
    Match := CheckHost(Leaf, PAnsiChar(Host), Length(Host),
      X509_CHECK_FLAG_NO_PARTIAL_WILDCARDS or X509_CHECK_FLAG_NEVER_CHECK_SUBJECT, nil);
  end;
  if Match <> 1 then
    raise ETLSVerificationError.Create(IdentityMismatch);
end;

{$IFDEF NATIVE_TRUST}
type
  TCertificateChain = array of TBytes;

{ The peer stack is borrowed from SSL. Copy the DER for the platform trust
  engine. Only the system store can supply a trusted root. }
function EncodeChain(Stack: Pointer): TCertificateChain;
var
  Count: function(S: Pointer): cint; cdecl;
  Item: function(S: Pointer; Index: cint): Pointer; cdecl;
  Encode: function(Cert: Pointer; Buffer: PPByte): cint; cdecl;
  I, Size: Integer;
  Cert: Pointer;
  Dest: PByte;
begin
  Pointer(Count) := RequireSymbol(SSLUtilHandle, 'OPENSSL_sk_num');
  Pointer(Item) := RequireSymbol(SSLUtilHandle, 'OPENSSL_sk_value');
  Pointer(Encode) := RequireSymbol(SSLUtilHandle, 'i2d_X509');
  Result := nil;
  SetLength(Result, Count(Stack));
  for I := 0 to High(Result) do
  begin
    Cert := Item(Stack, I);
    Size := Encode(Cert, nil);
    if Size <= 0 then
      raise ETLSVerificationError.Create('invalid peer certificate');
    SetLength(Result[I], Size);
    Dest := @Result[I][0];
    if Encode(Cert, @Dest) <> Size then
      raise ETLSVerificationError.Create('cannot encode peer certificate');
  end;
end;
{$ENDIF}

{$IFDEF WINDOWS}
procedure CheckSystemTrust(const Chain: TCertificateChain; const Host: string);
var
  Store: HCERTSTORE;
  Leaf: PCCERT_CONTEXT;
  Context: PCCERT_CHAIN_CONTEXT;
  Params: CERT_CHAIN_PARA;
  Policy: CERT_CHAIN_POLICY_PARA;
  Status: CERT_CHAIN_POLICY_STATUS;
  Extra: SSL_EXTRA_CERT_CHAIN_POLICY_PARA;
  ServerAuth: PAnsiChar;
  ServerName: UnicodeString;
  I: Integer;
begin
  Store := CertOpenStore(CERT_STORE_PROV_MEMORY, 0, 0, CERT_STORE_CREATE_NEW_FLAG, nil);
  if Store = nil then
    raise ETLSVerificationError.Create('cannot create Windows certificate store');
  Leaf := nil;
  Context := nil;
  try
    for I := 1 to High(Chain) do
      if not CertAddEncodedCertificateToStore(Store, X509_ASN_ENCODING,
        @Chain[I][0], Length(Chain[I]), CERT_STORE_ADD_ALWAYS, nil) then
        raise ETLSVerificationError.Create('invalid intermediate certificate');
    Leaf := CertCreateCertificateContext(X509_ASN_ENCODING, @Chain[0][0], Length(Chain[0]));
    if Leaf = nil then
      raise ETLSVerificationError.Create('invalid server certificate');

    Params := Default(CERT_CHAIN_PARA);
    Params.cbSize := SizeOf(Params);
    ServerAuth := szOID_PKIX_KP_SERVER_AUTH;
    Params.RequestedUsage.Usage.cUsageIdentifier := 1;
    // JwaWinCrypt declares the OID array as LPSTR. CryptoAPI expects LPSTR*.
    Params.RequestedUsage.Usage.rgpszUsageIdentifier := PAnsiChar(@ServerAuth);
    if not CertGetCertificateChain(HCCE_CURRENT_USER, Leaf, nil, Store, @Params,
      CERT_CHAIN_CACHE_ONLY_URL_RETRIEVAL, nil, @Context) then
      raise ETLSVerificationError.Create('cannot build Windows certificate chain');

    Extra := Default(SSL_EXTRA_CERT_CHAIN_POLICY_PARA);
    Extra.cbSize := SizeOf(Extra);
    Extra.dwAuthType := AUTHTYPE_SERVER;
    ServerName := UnicodeString(Host);
    Extra.pwszServerName := PWideChar(ServerName);
    Policy := Default(CERT_CHAIN_POLICY_PARA);
    Policy.cbSize := SizeOf(Policy);
    Policy.pvExtraPolicyPara := @Extra;
    Status := Default(CERT_CHAIN_POLICY_STATUS);
    Status.cbSize := SizeOf(Status);
    if not CertVerifyCertificateChainPolicy(CERT_CHAIN_POLICY_SSL, Context, @Policy, @Status) then
      raise ETLSVerificationError.Create('cannot evaluate Windows SSL policy');
    if Status.dwError <> 0 then
      raise ETLSVerificationError.Create('Windows rejected the certificate chain (0x' +
        IntToHex(Status.dwError, 8) + ')');
  finally
    if Context <> nil then
      CertFreeCertificateChain(Context);
    if Leaf <> nil then
      CertFreeCertificateContext(Leaf);
    CertCloseStore(Store, 0);
  end;
end;
{$ENDIF}

{$IFDEF DARWIN}
{$linkframework CoreFoundation}
{$linkframework Security}

{ FPC 3.2.2 lacks bindings for parts of the modern Security framework.
  With cdecl, FPC adds the Mach-O symbol prefix at link time. }
function CFDataCreate(Allocator, Bytes: Pointer; Count: PtrInt): Pointer; cdecl; external name 'CFDataCreate';
function CFStringCreateWithCString(Allocator: Pointer; S: PAnsiChar; Encoding: cuint): Pointer; cdecl; external name 'CFStringCreateWithCString';
function CFArrayCreate(Allocator, Values: Pointer; Count: PtrInt; Callbacks: Pointer): Pointer; cdecl; external name 'CFArrayCreate';
procedure CFRelease(Obj: Pointer); cdecl; external name 'CFRelease';
function SecCertificateCreateWithData(Allocator, Data: Pointer): Pointer; cdecl; external name 'SecCertificateCreateWithData';
function SecPolicyCreateSSL(Server: Boolean; Host: Pointer): Pointer; cdecl; external name 'SecPolicyCreateSSL';
function SecTrustCreateWithCertificates(Certs, Policy: Pointer; out Trust: Pointer): cint; cdecl; external name 'SecTrustCreateWithCertificates';
function SecTrustSetNetworkFetchAllowed(Trust: Pointer; Allow: Boolean): cint; cdecl; external name 'SecTrustSetNetworkFetchAllowed';
function SecTrustEvaluateWithError(Trust, Error: Pointer): Boolean; cdecl; external name 'SecTrustEvaluateWithError';

procedure CheckSystemTrust(const Chain: TCertificateChain; const Host: string);
const
  kCFStringEncodingUTF8 = $08000100;
var
  Certs: array of Pointer;
  Data, List, Name, Policy, Trust: Pointer;
  I: Integer;
begin
  List := nil;
  Name := nil;
  Policy := nil;
  Trust := nil;
  SetLength(Certs, Length(Chain));
  try
    for I := 0 to High(Chain) do
    begin
      Data := CFDataCreate(nil, @Chain[I][0], Length(Chain[I]));
      if Data = nil then
        raise ETLSVerificationError.Create('cannot read certificate data');
      try
        Certs[I] := SecCertificateCreateWithData(nil, Data);
      finally
        CFRelease(Data);
      end;
      if Certs[I] = nil then
        raise ETLSVerificationError.Create('invalid peer certificate');
    end;
    // With nil callbacks the array borrows our certificate references.
    List := CFArrayCreate(nil, @Certs[0], Length(Certs), nil);
    Name := CFStringCreateWithCString(nil, PAnsiChar(Host), kCFStringEncodingUTF8);
    if (Name = nil) or (List = nil) then
      raise ETLSVerificationError.Create('cannot prepare macOS trust evaluation');
    Policy := SecPolicyCreateSSL(True, Name);
    if (Policy = nil) or (SecTrustCreateWithCertificates(List, Policy, Trust) <> 0) or
       (Trust = nil) or (SecTrustSetNetworkFetchAllowed(Trust, False) <> 0) then
      raise ETLSVerificationError.Create('cannot initialize macOS SSL policy');
    if not SecTrustEvaluateWithError(Trust, nil) then
      raise ETLSVerificationError.Create('macOS rejected the certificate chain');
  finally
    if Trust <> nil then CFRelease(Trust);
    if Policy <> nil then CFRelease(Policy);
    if Name <> nil then CFRelease(Name);
    if List <> nil then CFRelease(List);
    for I := 0 to High(Certs) do
      if Certs[I] <> nil then CFRelease(Certs[I]);
  end;
end;
{$ENDIF}

procedure VerifyPeer(Connection: Pointer; const Host: string; NativeTrust: Boolean);
var
  GetChain: function(S: Pointer): Pointer; cdecl;
  Item: function(Stack: Pointer; Index: cint): Pointer; cdecl;
  Stack, Leaf: Pointer;
begin
  Pointer(GetChain) := RequireSymbol(SSLLibHandle, 'SSL_get_peer_cert_chain');
  Pointer(Item) := RequireSymbol(SSLUtilHandle, 'OPENSSL_sk_value');
  Stack := GetChain(Connection);
  if Stack = nil then
    raise ETLSVerificationError.Create('server did not present a certificate');
  Leaf := Item(Stack, 0);
  if Leaf = nil then
    raise ETLSVerificationError.Create('missing server certificate');
  CheckIdentity(Leaf, Host);
  {$IFDEF NATIVE_TRUST}
  if NativeTrust then
    CheckSystemTrust(EncodeChain(Stack), Host);
  {$ENDIF}
end;

{ Never prompt for a private key password on a library user's terminal. }
function RefusePassword(Buffer: PAnsiChar; Size, Writing: cint;
  Data: Pointer): cint; cdecl;
begin
  Result := -1;
end;

{ OpenSSL calls this before sending the client certificate. The usual
  post-handshake name and native trust checks would be too late here. }
function CheckServerForClientAuth(Connection, Data: Pointer): cint; cdecl;
var
  Handler: TVerifiedSocketHandler;
begin
  Handler := TVerifiedSocketHandler(Data);
  Result := 0;
  try
    // Connect reports OpenSSL chain errors using its normal diagnostics.
    if Handler.VerifyPeerCert and (Handler.SSL.VerifyResult <> 0) then Exit;
    VerifyPeer(Connection, Handler.FPeerHost, not Handler.VerifyPeerCert);
    Handler.FPeerChecked := True;
    Result := 1;
  except
    // Return through OpenSSL before reporting the Pascal exception.
    on E: Exception do Handler.FPeerError := E.Message;
  end;
end;

procedure TVerifiedSocketHandler.ConfigureClientCertificate;
var
  SetPasswordCallback: procedure(S, Callback: Pointer); cdecl;
  SetCertificateCallback: procedure(S, Callback, Data: Pointer); cdecl;
  LoadChain: function(S: Pointer; FileName: PAnsiChar): cint; cdecl;
  LoadKey: function(S: Pointer; FileName: PAnsiChar; Kind: cint): cint; cdecl;
  CheckKey: function(S: Pointer): cint; cdecl;
begin
  // FPC has already created SSL from SSL_CTX. Configure this connection
  // directly so the whole PEM chain and non-RSA keys work as well.
  Pointer(SetPasswordCallback) := RequireSymbol(SSLLibHandle, 'SSL_set_default_passwd_cb');
  Pointer(SetCertificateCallback) := RequireSymbol(SSLLibHandle, 'SSL_set_cert_cb');
  Pointer(LoadChain) := RequireSymbol(SSLLibHandle, 'SSL_use_certificate_chain_file');
  Pointer(LoadKey) := RequireSymbol(SSLLibHandle, 'SSL_use_PrivateKey_file');
  Pointer(CheckKey) := RequireSymbol(SSLLibHandle, 'SSL_check_private_key');
  SetPasswordCallback(SSL.SSL, @RefusePassword);
  SetCertificateCallback(SSL.SSL, @CheckServerForClientAuth, Self);
  try
    if LoadChain(SSL.SSL, PAnsiChar(ClientCertificate.CertificateFile)) <> 1 then
      raise ETLSVerificationError.Create('cannot load the PEM client certificate chain');
    if (LoadKey(SSL.SSL, PAnsiChar(ClientCertificate.KeyFile), SSL_FILETYPE_PEM) <> 1) or
       (CheckKey(SSL.SSL) <> 1) then
      raise ETLSVerificationError.Create(
        'client certificate requires a matching unencrypted PEM private key');
  finally
    ErrClearError;
  end;
end;

function TVerifiedSocketHandler.InitContext(NeedCertificate: Boolean): Boolean;
var
  GetContext: function(S: Pointer): Pointer; cdecl;
  LoadDefaults: function(Ctx: Pointer): cint; cdecl;
  Context: Pointer;
begin
  Result := inherited InitContext(NeedCertificate);
  if not Result then Exit;
  if ClientCertificate.CertificateFile <> '' then ConfigureClientCertificate;
  if not VerifyPeerCert then Exit;
  Pointer(GetContext) := RequireSymbol(SSLLibHandle, 'SSL_get_SSL_CTX');
  Context := GetContext(SSL.SSL);
  if Context = nil then
    raise ETLSVerificationError.Create('missing OpenSSL context');
  if CABundle <> '' then
  begin
    if (Pos(#0, CABundle) <> 0) or
       (SslCtxLoadVerifyLocations(Context, CABundle, '') <> 1) then
      raise ETLSVerificationError.Create('cannot load the configured PEM CA bundle');
  end
  else
  begin
    Pointer(LoadDefaults) := RequireSymbol(SSLLibHandle, 'SSL_CTX_set_default_verify_paths');
    if LoadDefaults(Context) <> 1 then
      raise ETLSVerificationError.Create('cannot load the system CA certificates');
  end;
end;

procedure TRequestHTTPClient.SetUseClientCertificate(Enabled: Boolean);
begin
  if Enabled = FUseClientCertificate then Exit;
  // A pooled TLS connection keeps the identity used in its handshake.
  if Connected then DisconnectFromServer;
  FUseClientCertificate := Enabled;
end;

procedure TRequestHTTPClient.ConfigureProxy(const ExplicitProxy: TProxySettings;
  TrustEnv: Boolean);
begin
  UseEnvironmentProxy := TrustEnv and (ExplicitProxy.Host = '');
  if not UseEnvironmentProxy then ApplyProxy(ExplicitProxy);
end;

procedure TRequestHTTPClient.ApplyProxy(const Settings: TProxySettings);
begin
  if SameText(Proxy.Host, Settings.Host) and (Proxy.Port = Settings.Port) and
     (Proxy.UserName = Settings.UserName) and (Proxy.Password = Settings.Password) then
    Exit;
  // A pooled socket may still be connected to the old proxy, or directly
  // to the origin. A CONNECT tunnel also belongs to its original credentials.
  if Connected then DisconnectFromServer;
  Proxy.Host := Settings.Host;
  Proxy.Port := Settings.Port;
  Proxy.UserName := Settings.UserName;
  Proxy.Password := Settings.Password;
end;

function TRequestHTTPClient.RequestTarget(const URL: string): string;
begin
  Result := GetServerURL(ParseURI(URL, False));
end;

procedure TRequestHTTPClient.PrepareDigestRetry(const URL: string);
begin
  // Stateless requests use FPC's response cookies. Sessions have a cookie jar.
end;

procedure TRequestHTTPClient.ConnectToServer(const AHost: string; APort: Integer;
  UseSSL: Boolean);
begin
  if Tunnel.ProxyHost = '' then
    inherited ConnectToServer(AHost, APort, UseSSL)
  else
    inherited ConnectToServer(Tunnel.ProxyHost, Proxy.Port, True);
end;

function TVerifiedSocketHandler.ConnectThroughProxy(const Host: string): Boolean;
begin
  // FPC's Connect derives SNI (and on newer versions, the peer name)
  // from the TCP socket. That host is the proxy, so bind TLS explicitly
  // to the tunnel destination using the same trust context as direct TLS.
  Result := InitContext(False) and CheckSSL(SSL.SetFD(Socket.Handle));
  if Result and not IsIPAddress(Host) then
    Result := CheckSSL(SSL.Ctrl(SSL_CTRL_SET_TLSEXT_HOSTNAME,
      TLSEXT_NAMETYPE_host_name, PAnsiChar(Host)));
  Result := Result and CheckSSL(SSL.Connect) and DoVerifyCert;
  SetSSLActive(Result);
end;

function TVerifiedSocketHandler.Connect: Boolean;
const
  X509_V_ERR_HOSTNAME_MISMATCH = 62;
  X509_V_ERR_IP_ADDRESS_MISMATCH = 64;
var
  Host: string;
  Code: clong;
  ErrorText: function(Error: clong): PAnsiChar; cdecl;
begin
  if Tunnel.ProxyHost <> '' then
  begin
    Host := OpenTunnel(Socket, Tunnel);
    Tunnel.Authorization := '';
  end
  else
    Host := (Socket as TInetSocket).Host;
  // OpenSSL treats a leading dot as a request to match any subdomain.
  if (Host = '') or (Host[1] = '.') or (Pos(#0, Host) > 0) or (Pos('*', Host) > 0) then
    raise ETLSVerificationError.Create('invalid HTTPS hostname');
  SendHostAsSNI := not IsIPAddress(Host);
  FPeerHost := Host;
  FPeerChecked := False;
  FPeerError := '';
  // Choose exactly one trust engine. Native policies need the peer chain
  // before they can validate it against Keychain or Windows trust settings.
  {$IFDEF NATIVE_TRUST}
  VerifyPeerCert := CABundle <> '';
  {$ELSE}
  VerifyPeerCert := True;
  {$ENDIF}
  if Tunnel.ProxyHost <> '' then
    Result := ConnectThroughProxy(Host)
  else
    Result := inherited Connect;
  if FPeerError <> '' then
    raise ETLSVerificationError.Create(FPeerError);
  if VerifyPeerCert and Assigned(SSL) then
  begin
    Code := SSL.VerifyResult;
    // FPC 3.2.4 also calls SSL_set1_host during the handshake.
    if (Code = X509_V_ERR_HOSTNAME_MISMATCH) or (Code = X509_V_ERR_IP_ADDRESS_MISMATCH) then
      raise ETLSVerificationError.Create(IdentityMismatch);
    if Code <> 0 then
    begin
      Pointer(ErrorText) := RequireSymbol(SSLUtilHandle, 'X509_verify_cert_error_string');
      raise ETLSVerificationError.Create(ErrorText(Code));
    end;
  end;
  // FPC sends HTTP headers and body only after Connect returns successfully.
  if Result and not FPeerChecked then
    VerifyPeer(SSL.SSL, Host, not VerifyPeerCert);
end;

end.
