unit Request.Session;

{$mode objfpc}{$H+}{$J-}
{$ModeSwitch advancedrecords}

interface

uses
  Classes, SysUtils, fphttpclient, opensslsockets, fpjson, jsonparser,
  Request, Request.Digest, Request.Proxy, Request.TLS, URIParser;

type


  { TSimpleMap }
  {
    @description Simple key-value map for string pairs, used for headers and cookies.

    @usage Use for storing and retrieving HTTP headers or cookies in a session.

    @example

      var
        Map: TSimpleMap;

      Map.SetItem('Key', 'Value');
      if Map.ContainsKey('Key') then ...
      Map.Remove('Key');

    @note No manual memory management required; dynamic array is managed by Pascal.
  }
  TSimpleMap = record
  private
    FItems: array of TKeyValue;
    function FindIndex(const Key: string): Integer;
  public
    { Adds or updates a key-value pair (alias for SetItem) }
    procedure Add(const Key, Value: string);
    { Removes all items }
    procedure Clear;
    { Returns True if the key exists }
    function ContainsKey(const Key: string): Boolean;
    { Gets the value for a key, or returns Default if not found }
    function Get(const Key: string; const Default: string = ''): string;
    { Returns the number of items }
    function GetCount: Integer;
    { Gets the key at the given index }
    function GetKey(Index: Integer): string;
    { Gets the value at the given index }
    function GetValue(Index: Integer): string;
    { Returns the index of a key, or -1 if not found }
    function IndexOf(const Key: string): Integer;
    { Removes a key-value pair by key }
    procedure Remove(const Key: string);
    { Adds or updates a key-value pair }
    procedure SetItem(const Key, Value: string);
  end;

  { One stored cookie. Domain is lower case, without a leading dot. }
  TSessionCookie = record
    Name: string;
    Value: string;
    Domain: string;
    Path: string;
    HostOnly: Boolean;  // no Domain attribute: only the exact host
    Secure: Boolean;    // only sent over https
    Global: Boolean;    // set with SetCookie: sent to every host called directly
    Expires: TDateTime; // UTC; 0 = until the session ends
  end;

  { Session cookie store with RFC 6265 Domain, Path, Secure, and expiry
    matching. Used by THttpSession; applications rarely need it directly. }
  TCookieJar = record
  private
    FItems: array of TSessionCookie;
    function IndexOf(const Name, Domain, Path: string; Global: Boolean): Integer;
    procedure RemoveName(const Name: string; GlobalOnly: Boolean);
    procedure RemoveExpired;
  public
    procedure Clear;
    procedure Assign(const Source: TCookieJar);
    { Stores a cookie sent to every host (SetCookie). }
    procedure SetGlobal(const Name, Value: string);
    { Stores, replaces, or removes a cookie from a Set-Cookie header value
      received in a response from URL. Invalid Domain attributes are ignored. }
    procedure Apply(const SetCookieValue, URL: string);
    { Cookie header value for a request to URL. }
    function HeaderFor(const URL: string; IncludeGlobal: Boolean): string;
    { Value of the first cookie named Name, or ''. }
    function Get(const Name: string): string;
    function Count: Integer;
  end;

  { THttpSession }
  {
    @description HTTP session with pooled connections, shared headers, and cookies.

    @usage Use for multiple requests that share a base URL, headers, or cookies.
           Every method returns the response for any HTTP status and raises
           ERequestError (or ENetworkError/ETimeoutError) for transport failures.
           Try* methods never raise.

    @example

      var
        Session: THttpSession;

      Session.SetBaseURL('https://api.example.com');
      Session.SetHeader('Authorization', 'Bearer ...');
      Response := Session.Get('/endpoint');
      WriteLn('Status: ', Response.StatusCode);

    @note Advanced record: uses Initialize, Finalize, and Copy for safe resource management.
          Copies start with independent pools. Use one session per thread.
          No manual cleanup needed; memory is managed automatically.
  }
  THttpSession = record
  private type
    THeaderList = array of TKeyValue;
  private
    // Idle clients only, least recently used first. A request owns its
    // client exclusively until the response has been fully consumed.
    FPool: array of TFPHTTPClient;
    FPoolSize: Integer;
    FPoolGeneration: QWord;
    FHeaders: TSimpleMap;
    FDigest: TDigestAuth;
    FDigestOrigin: TURI;
    FCookies: TCookieJar;
    FBaseURL: string;
    FCABundle: string;
    FClientCertificate: TClientCertificateFiles;
    FClientOrigin: TURI;
    FUserAgent: string;
    FTimeout: Integer;
    FRetryCount: Integer;
    FRetryDelay: Integer;
    FAllowRedirects: Boolean;
    FMaxRedirects: Byte;
    FConnectTimeout: Integer;
    FProxy: TProxySettings;
    FTrustEnv: Boolean;

    function AcquireClient(const URI: TURI): TFPHTTPClient;
    procedure ReturnToPool(Client: TFPHTTPClient);
    procedure TrimPool(Limit: Integer);
    function GetFullURL(const URL: string): string;
    function DefaultHeaders(const FullURL: string): THeaderList;
    function DigestFor(const URI: TURI; var Origin: TURI): PDigestAuth;
    function StartRequest(const FullURL: string; const URI: TURI;
      AllowRedirects: Boolean): TRequestHTTPClient;
    procedure FinishRequest(var Client: TRequestHTTPClient;
      const FinalURL: string; Generation: QWord);
    { Target nil keeps the body in memory; otherwise a 2xx body is streamed
      into Target. }
    function DoRequest(const Method, URL: string; Body: TStream;
      const ContentType: string; const Headers: array of TKeyValue;
      const Params: array of TKeyValue; AllowRedirects: Boolean; Target: TStream = nil;
      OnProgress: TProgressProc = nil;
      OnProgressEvent: TProgressEvent = nil): TResponse;
    function DoStreamGet(const URL: string; Target: TStream;
      OnProgress: TProgressProc; OnProgressEvent: TProgressEvent): TResponse;
    function Iterate(const URL: string; Target: TBodyIterator): TResponse;
    function DoDownload(const URL, FilePath: string;
      OnProgress: TProgressProc; OnProgressEvent: TProgressEvent): TResponse;
    function DoTextRequest(const Method, URL, Body: string; HasBody: Boolean;
      const ContentType: string; const Headers: array of TKeyValue;
      const Params: array of TKeyValue): TResponse;

  public
    { Advanced record management: see Initialize, Finalize, and Copy operators below. }
    class operator Initialize(var Session: THttpSession);
    class operator Finalize(var Session: THttpSession);
    class operator Copy(constref Source: THttpSession; var Dest: THttpSession);

    { Resets the session to its defaults. Initialization is automatic. }
    procedure Init;

    { Performs a HTTP GET request }
    function Get(const URL: string): TResponse; overload;
    { Override this session's redirect setting for one GET. }
    function Get(const URL: string; AllowRedirects: Boolean): TResponse; overload;
    function Get(const URL: string; const Headers, Params: array of TKeyValue;
      AllowRedirects: Boolean): TResponse; overload;
    { GET with extra headers for this request only }
    function Get(const URL: string; const Headers: array of TKeyValue): TResponse; overload;
    { Like Http.Get, headers come first and query parameters second. }
    function Get(const URL: string; const Headers, Params: array of TKeyValue): TResponse; overload;
    { GET with URL-encoded query parameters }
    function GetWithParams(const URL: string; const Params: array of TKeyValue): TResponse;
    { Performs a HTTP POST request }
    function Post(const URL: string; const Body: string = '';
                 const ContentType: string = 'application/x-www-form-urlencoded'): TResponse;
    { Posts a JSON string or TJSONData value with the correct content type. }
    function PostJSON(const URL: string; const JSON: string): TResponse; overload;
    function PostJSON(const URL: string; const JSON: TJSONData): TResponse; overload;
    { PUT and PATCH JSON with Content-Type: application/json. }
    function PutJSON(const URL: string; const JSON: string): TResponse; overload;
    function PutJSON(const URL: string; const JSON: TJSONData): TResponse; overload;
    function PatchJSON(const URL: string; const JSON: string): TResponse; overload;
    function PatchJSON(const URL: string; const JSON: TJSONData): TResponse; overload;
    { Posts Fields as application/x-www-form-urlencoded. }
    function PostForm(const URL: string; const Fields: array of TKeyValue): TResponse;
    { Posts multipart/form-data. Files values are file paths. }
    function PostMultipart(const URL: string; const Fields, Files: array of TKeyValue): TResponse;
    { Performs a HTTP PUT request }
    function Put(const URL: string; const Body: string = '';
                const ContentType: string = 'application/json'): TResponse;
    { Performs a HTTP PATCH request }
    function Patch(const URL: string; const Body: string = '';
                  const ContentType: string = 'application/json'): TResponse;
    { Performs a HTTP DELETE request }
    function Delete(const URL: string): TResponse;
    { Performs a HTTP HEAD request; Text is empty }
    function Head(const URL: string): TResponse;
    { Build an editable request without opening a connection. }
    function Prepare(const Method, URL: string; const Body: string = '';
      const ContentType: string = 'application/x-www-form-urlencoded'): TPreparedRequest; overload;
    function Prepare(const Method, URL: string;
      const Headers: array of TKeyValue): TPreparedRequest; overload;
    function Prepare(const Method, URL: string;
      const Headers, Params: array of TKeyValue): TPreparedRequest; overload;
    function Prepare(const Method, URL, Body, ContentType: string;
      const Headers, Params: array of TKeyValue): TPreparedRequest; overload;
    { Send the snapshot using current transport settings. }
    function Send(const Prepared: TPreparedRequest): TResponse; overload;
    function Send(const Prepared: TPreparedRequest; AllowRedirects: Boolean): TResponse; overload;
    function TrySend(const Prepared: TPreparedRequest): TRequestResult; overload;
    function TrySend(const Prepared: TPreparedRequest; AllowRedirects: Boolean): TRequestResult; overload;

    { Sends any request. Headers apply to this request only and override
      session headers with the same name. Use '' for no body. }
    function Send(const Method, URL: string; const Body: string;
      const ContentType: string; const Headers: array of TKeyValue;
      const Params: array of TKeyValue): TResponse; overload;

    { Exception-free variants. Success means a response was received. }
    function TryGet(const URL: string): TRequestResult; overload;
    function TryGet(const URL: string; AllowRedirects: Boolean): TRequestResult; overload;
    function TryGet(const URL: string; const Headers, Params: array of TKeyValue;
      AllowRedirects: Boolean): TRequestResult; overload;
    function TryGet(const URL: string; const Headers: array of TKeyValue): TRequestResult; overload;
    function TryGet(const URL: string; const Headers, Params: array of TKeyValue): TRequestResult; overload;
    function TryGetWithParams(const URL: string; const Params: array of TKeyValue): TRequestResult;
    function TryPost(const URL: string; const Body: string = '';
      const ContentType: string = 'application/x-www-form-urlencoded'): TRequestResult;
    function TryPostJSON(const URL: string; const JSON: string): TRequestResult;
    function TryPutJSON(const URL: string; const JSON: string): TRequestResult;
    function TryPatchJSON(const URL: string; const JSON: string): TRequestResult;
    function TryPostForm(const URL: string; const Fields: array of TKeyValue): TRequestResult;
    function TryPostMultipart(const URL: string; const Fields, Files: array of TKeyValue): TRequestResult;
    function TryPut(const URL: string; const Body: string = '';
      const ContentType: string = 'application/json'): TRequestResult;
    function TryPatch(const URL: string; const Body: string = '';
      const ContentType: string = 'application/json'): TRequestResult;
    function TryDelete(const URL: string): TRequestResult;
    function TryHead(const URL: string): TRequestResult;
    function TrySend(const Method, URL: string; const Body: string;
      const ContentType: string; const Headers: array of TKeyValue;
      const Params: array of TKeyValue): TRequestResult; overload;

    { Streams a GET response to FilePath with session headers and cookies.
      Same rules as THttp.Download: FilePath is replaced only on a 2xx. }
    function Download(const URL, FilePath: string): TResponse; overload;
    function Download(const URL, FilePath: string; OnProgress: TProgressProc): TResponse; overload;
    function Download(const URL, FilePath: string; OnProgress: TProgressEvent): TResponse; overload;
    function TryDownload(const URL, FilePath: string): TRequestResult; overload;
    function TryDownload(const URL, FilePath: string; OnProgress: TProgressProc): TRequestResult; overload;
    function TryDownload(const URL, FilePath: string; OnProgress: TProgressEvent): TRequestResult; overload;
    { Stream a 2xx GET through a function or object method. Return False
      to stop. See THttp.IterContent and THttp.IterLines. }
    function IterContent(const URL: string; OnChunk: TChunkFunc;
      ChunkSize: Integer = DEFAULT_CHUNK_SIZE): TResponse; overload;
    function IterContent(const URL: string; OnChunk: TChunkEvent;
      ChunkSize: Integer = DEFAULT_CHUNK_SIZE): TResponse; overload;
    function IterLines(const URL: string; OnLine: TLineFunc;
      MaxLineBytes: Integer = DEFAULT_MAX_LINE_BYTES): TResponse; overload;
    function IterLines(const URL: string; OnLine: TLineEvent;
      MaxLineBytes: Integer = DEFAULT_MAX_LINE_BYTES): TResponse; overload;
    { Streams a GET response into Stream; see THttp.GetToStream. }
    function GetToStream(const URL: string; Stream: TStream): TResponse; overload;
    function GetToStream(const URL: string; Stream: TStream; OnProgress: TProgressProc): TResponse; overload;
    function GetToStream(const URL: string; Stream: TStream; OnProgress: TProgressEvent): TResponse; overload;
    function TryGetToStream(const URL: string; Stream: TStream): TRequestResult; overload;
    function TryGetToStream(const URL: string; Stream: TStream; OnProgress: TProgressProc): TRequestResult; overload;
    function TryGetToStream(const URL: string; Stream: TStream; OnProgress: TProgressEvent): TRequestResult; overload;

    { Sets a header for all requests }
    procedure SetHeader(const Name, Value: string);
    { Sets a cookie sent with every request, whatever the host or path.
      Cookies from servers follow their Domain and Path instead. }
    procedure SetCookie(const Name, Value: string);
    { Sets the base URL for relative requests }
    procedure SetBaseURL(const URL: string);
    { Sets the User-Agent header }
    procedure SetUserAgent(const UserAgent: string);
    { Close idle sockets and keep session settings and cookies. }
    procedure Close;
    { Maximum idle origins (default 10). Zero disables connection reuse.
      Negative sizes raise ERequestError. }
    procedure SetPoolSize(MaxIdle: Integer);
    { Sets the timeout in milliseconds }
    procedure SetTimeout(Timeout: Integer);
    { Trust a PEM CA file for this session. Empty restores system trust. }
    procedure SetCABundle(const FilePath: string);
    { Authenticate to the HTTPS base origin or the first HTTPS destination.
      Omit KeyFile for a combined PEM. An empty certificate clears it. }
    procedure SetClientCertificate(const CertificateFile: string;
      const KeyFile: string = '');
    { Retries for this session; same rules as THttp.SetRetry (default 2
      retries, 250 ms first delay). SetRetry(0, 0) disables. }
    procedure SetRetry(MaxRetries, BaseDelayMS: Integer);
    { Redirect policy for this session, independent of Http.SetRedirects. }
    procedure SetRedirects(AllowRedirects: Boolean;
      MaxRedirects: Integer = DEFAULT_MAX_REDIRECTS);
    property AllowRedirects: Boolean read FAllowRedirects;
    property MaxRedirects: Byte read FMaxRedirects;
    { Connect timeout in milliseconds (default 3000; 0 = system default). }
    procedure SetConnectTimeout(Timeout: Integer);
    { Read proxy environment variables unless SetProxy overrides them.
      Enabled by default, independent of Http.SetTrustEnv. }
    procedure SetTrustEnv(Enabled: Boolean);
    property TrustEnv: Boolean read FTrustEnv write SetTrustEnv;
    { Override the HTTP proxy for both schemes. SetProxy('', 0) clears it. }
    procedure SetProxy(const Host: string; Port: Integer;
      const UserName: string = ''; const Password: string = '');
    { Sends Authorization: Basic for every request. }
    procedure SetBasicAuth(const UserName, Password: string);
    { Use Digest for the base origin, or the first request's origin.
      An empty user name clears authentication. }
    procedure SetDigestAuth(const UserName, Password: string);
    { Sends Authorization: Bearer for every request. }
    procedure SetBearerToken(const Token: string);

    { Clears all cookies }
    procedure ClearCookies;
    { Gets a cookie value by name }
    function GetCookie(const Name: string): string;

    { Clears all headers (except Accept) }
    procedure ClearHeaders;
  end;

implementation

uses
  DateUtils, ssockets
  {$IFDEF WINDOWS}, WinSock2{$ENDIF}
  {$IFDEF UNIX}, BaseUnix{$ENDIF};

const
  DEFAULT_POOL_SIZE = 10;

type
  PCookieJar = ^TCookieJar;

  { The session owns the cookie jar. The initial origin stays fixed across
    redirects so manual cookies cannot travel to another origin. }
  TSessionHTTPClient = class(TRequestHTTPClient)
  private
    FInitialURL: string;
    FOrigin: TURI;
    FHandler: TSocketHandler; // borrowed while Connected
    function SocketIdle: Boolean;
    function ResponseComplete(HeadersOnly: Boolean; Written: Int64): Boolean;
    procedure UpdateCookies(const Source, Dest: string);
    procedure HandleRedirect(Sender: TObject; const ASrc: string;
      var ADest: string);
  protected
    function GetSocketHandler(const UseSSL: Boolean): TSocketHandler; override;
    procedure DoKeepConnectionRequest(const AURI: TURI; const AMethod: string;
      AStream: TStream; const AAllowedResponseCodes: array of Integer;
      AHeadersOnly, AIsHttps: Boolean); override;
    function AllowHeader(var AHeader: string): Boolean; override;
  public
    CookieJar: PCookieJar;
    procedure PrepareDigestRetry(const URL: string); override;
  end;

procedure ApplySetCookieHeaders(var Cookies: TCookieJar; Headers: TStrings;
  const URL: string); forward;

function TSessionHTTPClient.GetSocketHandler(const UseSSL: Boolean): TSocketHandler;
begin
  Result := inherited GetSocketHandler(UseSSL);
  FHandler := Result;
end;

{ A readable idle socket has a pending close, an error or unexpected data.
  Check without consuming bytes, including on TLS connections. }
function TSessionHTTPClient.SocketIdle: Boolean;
{$IFDEF WINDOWS}
var
  Readers: TFDSet;
  Timeout: TTimeVal;
begin
  FD_ZERO(Readers);
  FD_SET(FHandler.Socket.Handle, Readers);
  Timeout := Default(TTimeVal);
  Result := WinSock2.Select(0, @Readers, nil, nil, @Timeout) = 0;
{$ELSE}
var
  Descriptor: TPollFD;
begin
  Descriptor := Default(TPollFD);
  Descriptor.fd := FHandler.Socket.Handle;
  Descriptor.events := POLLIN;
  Result := fpPoll(@Descriptor, 1, 0) = 0;
{$ENDIF}
end;

function ConnectionClose(const Value: string): Boolean;
var
  Token: string;
begin
  for Token in Value.Split([',']) do
    if SameText(Trim(Token), 'close') then Exit(True);
  Result := False;
end;

function RequestsClose(Headers: TStrings): Boolean;
var
  I: Integer;
begin
  for I := 0 to Headers.Count - 1 do
    if SameText(Trim(Headers.Names[I]), 'Connection') and
       ConnectionClose(Headers.ValueFromIndex[I]) then Exit(True);
  Result := False;
end;

function TSessionHTTPClient.ResponseComplete(HeadersOnly: Boolean;
  Written: Int64): Boolean;
var
  Expected: Int64;
begin
  if Terminated or (ServerHTTPVersion <> '1.1') or (ResponseStatusCode < 200)
    or RequestsClose(ResponseHeaders) then
    Exit(False);
  if HeadersOnly or (ResponseStatusCode = 204) or (ResponseStatusCode = 304) then
    Exit(True);
  // FPC can leave chunk trailers unread. Only retain
  // a connection when the message boundary is known and fully consumed.
  if ResponseHeaders.IndexOfName('Transfer-Encoding') >= 0 then
    Exit(False);
  Expected := StrToInt64Def(GetHeader(ResponseHeaders, 'Content-Length'), -1);
  Result := (Expected >= 0) and (Expected = Written);
end;

{ Keep only origin fields. A full URL may contain sensitive query data. }
function OriginOf(const URI: TURI): TURI;
begin
  Result := Default(TURI);
  Result.Protocol := URI.Protocol;
  Result.Host := URI.Host;
  Result.Port := URI.Port;
end;

procedure TSessionHTTPClient.DoKeepConnectionRequest(const AURI: TURI;
  const AMethod: string; AStream: TStream; const AAllowedResponseCodes: array of Integer;
  AHeadersOnly, AIsHttps: Boolean);
var
  Start: Int64;
  Reusable: Boolean;
begin
  // FPC's keep-alive loop can replay even POST on an empty response.
  // Make one exchange per hop. RunWithRetries owns the retry decision.
  if Connected and (not SameHTTPOrigin(FOrigin, AURI) or not SocketIdle) then
    DisconnectFromServer;
  if not Connected then
  begin
    if ProxyActive then
      ConnectToServer(Proxy.Host, Proxy.Port, AIsHttps)
    else
      ConnectToServer(AURI.Host, AURI.Port, AIsHttps);
    FOrigin := OriginOf(AURI);
  end;
  Reusable := False;
  try
    Start := AStream.Position;
    SendRequest(AMethod, AURI);
    if not Terminated and ReadResponse(AStream, AAllowedResponseCodes, AHeadersOnly) then
      Reusable := ResponseComplete(AHeadersOnly, AStream.Position - Start);
  finally
    if not Reusable then
      DisconnectFromServer;
  end;
end;

{ Suppress the empty Cookie header FPC emits for an empty list. }
function TSessionHTTPClient.AllowHeader(var AHeader: string): Boolean;
var
  P: Integer;
begin
  P := Pos(':', AHeader);
  if (P > 0) and SameText(Trim(Copy(AHeader, 1, P - 1)), 'Cookie') and
     (Trim(Copy(AHeader, P + 1, MaxInt)) = '') then
    Exit(False);
  Result := inherited AllowHeader(AHeader);
end;

procedure TSessionHTTPClient.HandleRedirect(Sender: TObject;
  const ASrc: string; var ADest: string);
begin
  DropAuthOnHostChange(Self, ASrc, ADest);
  UpdateCookies(ASrc, ADest);
end;

procedure TSessionHTTPClient.PrepareDigestRetry(const URL: string);
begin
  UpdateCookies(URL, URL);
end;

procedure TSessionHTTPClient.UpdateCookies(const Source, Dest: string);
var
  CookieStr: string;
  Idx: Integer;
begin
  ApplySetCookieHeaders(CookieJar^, ResponseHeaders, Source);
  // FPC would resend only the last response's cookies; send ours instead.
  Cookies.Clear;

  Idx := RequestHeaders.IndexOfName('Cookie');
  if Idx >= 0 then
    RequestHeaders.Delete(Idx);

  CookieStr := CookieJar^.HeaderFor(Dest, SameHTTPOrigin(FInitialURL, Dest));
  if CookieStr <> '' then
    AddHeader('Cookie', CookieStr);
end;

procedure SetTryFailure(var R: TRequestResult; E: Exception);
begin
  R.Success := False;
  R.Error := E.Message;
  R.Response.SetContent('');
  R.Response.SetHeadersText('');
  R.Response.URL := '';
  R.Response.History := nil;
  R.Response.StatusCode := 0;
  R.Response.Stopped := False;
end;

{ TSimpleMap }

function TSimpleMap.FindIndex(const Key: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to High(FItems) do
  begin
    if SameText(FItems[I].Key, Key) then // Case-insensitive comparison
    begin
      Result := I;
      Exit;
    end;
  end;
end;

procedure TSimpleMap.Add(const Key, Value: string);
begin
  SetItem(Key, Value);
end;

procedure TSimpleMap.Clear;
begin
  SetLength(FItems, 0);
end;

function TSimpleMap.ContainsKey(const Key: string): Boolean;
begin
  Result := FindIndex(Key) >= 0;
end;

function TSimpleMap.Get(const Key: string; const Default: string): string;
var
  Index: Integer;
begin
  Index := FindIndex(Key);
  if Index >= 0 then
    Result := FItems[Index].Value
  else
    Result := Default;
end;

function TSimpleMap.GetCount: Integer;
begin
  Result := Length(FItems);
end;

function TSimpleMap.GetKey(Index: Integer): string;
begin
  if (Index >= 0) and (Index < Length(FItems)) then
    Result := FItems[Index].Key
  else
    Result := '';
end;

function TSimpleMap.GetValue(Index: Integer): string;
begin
  if (Index >= 0) and (Index < Length(FItems)) then
    Result := FItems[Index].Value
  else
    Result := '';
end;

function TSimpleMap.IndexOf(const Key: string): Integer;
begin
  Result := FindIndex(Key);
end;

procedure TSimpleMap.Remove(const Key: string);
var
  Index, I: Integer;
begin
  Index := FindIndex(Key);
  if Index >= 0 then
  begin
    // Remove item by shifting remaining items left
    for I := Index to Length(FItems) - 2 do
      FItems[I] := FItems[I + 1];
    SetLength(FItems, Length(FItems) - 1);
  end;
end;

procedure TSimpleMap.SetItem(const Key, Value: string);
var
  Index: Integer;
begin
  Index := FindIndex(Key);
  if Index >= 0 then
  begin
    // Update existing item
    FItems[Index].Value := Value;
  end
  else
  begin
    // Add new item
    SetLength(FItems, Length(FItems) + 1);
    FItems[High(FItems)].Key := Key;
    FItems[High(FItems)].Value := Value;
  end;
end;

{ THttpSession }

class operator THttpSession.Initialize(var Session: THttpSession);
begin
  Session.FPoolGeneration := 0;
  Session.Init;
end;

class operator THttpSession.Finalize(var Session: THttpSession);
begin
  Session.Close;
end;

class operator THttpSession.Copy(constref Source: THttpSession; var Dest: THttpSession);
var
  I: Integer;
begin
  // Skip if source and destination are the same
  if @Source = @Dest then
    Exit;

  Dest.Close;
  Dest.FPoolSize := Source.FPoolSize;
  // Copy simple fields
  Dest.FBaseURL := Source.FBaseURL;
  Dest.FDigest := Source.FDigest;
  Dest.FDigest.ForgetChallenge;
  Dest.FDigestOrigin := Source.FDigestOrigin;
  Dest.FCABundle := Source.FCABundle;
  Dest.FClientCertificate := Source.FClientCertificate;
  Dest.FClientOrigin := Source.FClientOrigin;
  Dest.FUserAgent := Source.FUserAgent;
  Dest.FTimeout := Source.FTimeout;
  Dest.FRetryCount := Source.FRetryCount;
  Dest.FRetryDelay := Source.FRetryDelay;
  Dest.FAllowRedirects := Source.FAllowRedirects;
  Dest.FMaxRedirects := Source.FMaxRedirects;
  Dest.FConnectTimeout := Source.FConnectTimeout;
  Dest.FProxy := Source.FProxy;
  Dest.FTrustEnv := Source.FTrustEnv;

  // Copy headers
  Dest.FHeaders.Clear;
  for I := 0 to Source.FHeaders.GetCount - 1 do
    Dest.FHeaders.SetItem(Source.FHeaders.GetKey(I), Source.FHeaders.GetValue(I));

  // Copy cookies (a separate copy, not shared)
  Dest.FCookies.Assign(Source.FCookies);
end;

procedure THttpSession.TrimPool(Limit: Integer);
var
  I, RemoveCount: Integer;
begin
  RemoveCount := Length(FPool) - Limit;
  if RemoveCount <= 0 then
    Exit;
  for I := 0 to RemoveCount - 1 do
    FPool[I].Free;
  System.Delete(FPool, 0, RemoveCount);
end;

procedure THttpSession.Close;
begin
  // A progress callback can close the session during a download. Do not
  // return the in-flight socket to the pool when the callback finishes.
  Inc(FPoolGeneration);
  TrimPool(0);
end;

procedure THttpSession.SetPoolSize(MaxIdle: Integer);
begin
  if MaxIdle < 0 then
    raise ERequestError.Create('Pool size must be zero or greater');
  FPoolSize := MaxIdle;
  TrimPool(MaxIdle);
end;

function THttpSession.AcquireClient(const URI: TURI): TFPHTTPClient;
var
  I: Integer;
begin
  for I := High(FPool) downto 0 do
    if SameHTTPOrigin(TSessionHTTPClient(FPool[I]).FOrigin, URI) then
    begin
      Result := FPool[I];
      System.Delete(FPool, I, 1);
      Exit;
    end;
  Result := TSessionHTTPClient.Create(nil);
end;

procedure THttpSession.ReturnToPool(Client: TFPHTTPClient);
var
  I: Integer;
  C: TSessionHTTPClient;
begin
  C := TSessionHTTPClient(Client);
  // A redirect may have finished at another origin already in the pool.
  for I := High(FPool) downto 0 do
    if SameHTTPOrigin(TSessionHTTPClient(FPool[I]).FOrigin, C.FOrigin) then
    begin
      FPool[I].Free;
      System.Delete(FPool, I, 1);
      Break;
    end;
  TrimPool(FPoolSize - 1);
  // Release request state and the borrowed jar before storing the socket.
  C.FInitialURL := '';
  C.ClientCertificate := Default(TClientCertificateFiles);
  C.CookieJar := nil;
  C.Digest := nil;
  C.RequestDigest := Default(TDigestAuth);
  C.RequestHeaders.Clear;
  C.ResponseHeaders.Clear;
  C.Cookies.Clear;
  SetLength(FPool, Length(FPool) + 1);
  FPool[High(FPool)] := C;
end;

function THttpSession.GetFullURL(const URL: string): string;
begin
  if (Pos('http://', LowerCase(URL)) = 1) or (Pos('https://', LowerCase(URL)) = 1) then
    Result := URL
  else if FBaseURL = '' then
    Result := URL
  else if URL = '' then
    Result := FBaseURL
  else if (FBaseURL[Length(FBaseURL)] = '/') and
          (URL[1] = '/') then
    Result := FBaseURL + Copy(URL, 2, MaxInt)
  else if (FBaseURL[Length(FBaseURL)] <> '/') and
          (URL[1] <> '/') then
    Result := FBaseURL + '/' + URL
  else
    Result := FBaseURL + URL;
end;

function THttpSession.DefaultHeaders(const FullURL: string): THeaderList;
var
  CookieStr: string;
begin
  Result := FHeaders.FItems;
  if not FHeaders.ContainsKey('User-Agent') then
  begin
    if FUserAgent = '' then FUserAgent := DEFAULT_USER_AGENT;
    Insert(KV('User-Agent', FUserAgent), Result, Length(Result));
  end;
  // Matching cookies take precedence over a session Cookie header.
  CookieStr := FCookies.HeaderFor(FullURL, True);
  if CookieStr <> '' then
    Insert(KV('Cookie', CookieStr), Result, Length(Result));
end;

function THttpSession.DigestFor(const URI: TURI; var Origin: TURI): PDigestAuth;
begin
  Result := nil;
  if not FDigest.Enabled then Exit;
  if Origin.Host = '' then Origin := OriginOf(URI);
  if SameHTTPOrigin(Origin, URI) then Result := @FDigest;
end;

{ TCookieJar }

function IsIPAddress(const Host: string): Boolean;
var
  I: Integer;
begin
  Result := (Host <> '') and (Pos(':', Host) > 0);
  if Result then
    Exit;
  for I := 1 to Length(Host) do
    if not (Host[I] in ['0'..'9', '.']) then
      Exit(False);
  Result := Host <> '';
end;

{ RFC 6265 5.1.3: Host is Domain, or a subdomain of it (never for IPs). }
function DomainMatches(const Host, Domain: string): Boolean;
begin
  Result := (Host = Domain) or
    (not IsIPAddress(Host) and (Length(Host) > Length(Domain)) and
     (Copy(Host, Length(Host) - Length(Domain), MaxInt) = '.' + Domain));
end;

{ RFC 6265 5.1.4. }
function PathMatches(const RequestPath, CookiePath: string): Boolean;
begin
  Result := (RequestPath = CookiePath) or
    ((Pos(CookiePath, RequestPath) = 1) and
     ((CookiePath[Length(CookiePath)] = '/') or
      (RequestPath[Length(CookiePath) + 1] = '/')));
end;

function URLPath(const URI: TURI): string;
begin
  Result := URI.Path + URI.Document;
  if Result = '' then
    Result := '/'
  else if Result[1] <> '/' then
    Result := '/' + Result;
end;

{ RFC 6265 5.1.4 default-path: the request path up to its last '/'. }
function DefaultCookiePath(const URI: TURI): string;
var
  P: Integer;
begin
  Result := URLPath(URI);
  P := Length(Result);
  while (P > 1) and (Result[P] <> '/') do
    Dec(P);
  if P <= 1 then
    Result := '/'
  else
    Result := Copy(Result, 1, P - 1);
end;

function TCookieJar.IndexOf(const Name, Domain, Path: string;
  Global: Boolean): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FItems) do
    if (FItems[I].Name = Name) and (FItems[I].Global = Global) and
       (Global or ((FItems[I].Domain = Domain) and (FItems[I].Path = Path))) then
      Exit(I);
  Result := -1;
end;

procedure TCookieJar.RemoveName(const Name: string; GlobalOnly: Boolean);
var
  I: Integer;
begin
  for I := High(FItems) downto 0 do
    if (FItems[I].Name = Name) and (FItems[I].Global or not GlobalOnly) then
      Delete(FItems, I, 1);
end;

procedure TCookieJar.RemoveExpired;
var
  I: Integer;
  NowUTC: TDateTime;
begin
  NowUTC := LocalTimeToUniversal(Now);
  for I := High(FItems) downto 0 do
    if (FItems[I].Expires <> 0) and (FItems[I].Expires <= NowUTC) then
      Delete(FItems, I, 1);
end;

procedure TCookieJar.Clear;
begin
  FItems := nil;
end;

procedure TCookieJar.Assign(const Source: TCookieJar);
begin
  FItems := Copy(Source.FItems);
end;

procedure TCookieJar.SetGlobal(const Name, Value: string);
var
  C: TSessionCookie;
begin
  // Replaces any cookie of that name, as SetCookie always has.
  RemoveName(Name, False);
  C := Default(TSessionCookie);
  C.Name := Name;
  C.Value := Value;
  C.Path := '/';
  C.Global := True;
  Insert(C, FItems, Length(FItems));
end;

procedure TCookieJar.Apply(const SetCookieValue, URL: string);
var
  URI: TURI;
  Parts: TStringArray;
  Pair, AttrName, AttrValue, Host: string;
  C: TSessionCookie;
  P, I, Idx: Integer;
  MaxAge: Int64;
  HasMaxAge, Expired: Boolean;
  ExpiresAt: TDateTime;
begin
  Parts := SetCookieValue.Split([';']);
  if Length(Parts) = 0 then
    Exit;
  Pair := Trim(Parts[0]);
  P := Pos('=', Pair);
  if P <= 1 then
    Exit;

  URI := ParseURI(URL);
  Host := LowerCase(URI.Host);
  C := Default(TSessionCookie);
  C.Name := Trim(Copy(Pair, 1, P - 1));
  C.Value := Trim(Copy(Pair, P + 1, MaxInt));
  C.Domain := Host;
  C.HostOnly := True;
  C.Path := DefaultCookiePath(URI);
  HasMaxAge := False;
  Expired := False;

  for I := 1 to High(Parts) do
  begin
    Pair := Trim(Parts[I]);
    P := Pos('=', Pair);
    if P = 0 then
    begin
      if SameText(Pair, 'Secure') then
        C.Secure := True;
      Continue;
    end;
    AttrName := Trim(Copy(Pair, 1, P - 1));
    AttrValue := Trim(Copy(Pair, P + 1, MaxInt));
    if SameText(AttrName, 'Domain') then
    begin
      AttrValue := LowerCase(AttrValue);
      if (AttrValue <> '') and (AttrValue[1] = '.') then
        Delete(AttrValue, 1, 1);
      if AttrValue = '' then
        Continue;
      // Reject a domain the host is not part of, or a bare top-level name.
      if not DomainMatches(Host, AttrValue) or
         ((Pos('.', AttrValue) = 0) and (AttrValue <> Host)) then
        Exit;
      C.Domain := AttrValue;
      C.HostOnly := AttrValue = Host;
    end
    else if SameText(AttrName, 'Path') then
    begin
      if (AttrValue <> '') and (AttrValue[1] = '/') then
        C.Path := AttrValue;
    end
    else if SameText(AttrName, 'Max-Age') and TryStrToInt64(AttrValue, MaxAge) then
    begin
      // Max-Age wins over Expires (RFC 6265).
      HasMaxAge := True;
      Expired := MaxAge <= 0;
      if not Expired then
        C.Expires := IncSecond(LocalTimeToUniversal(Now), MaxAge);
    end
    else if SameText(AttrName, 'Expires') and not HasMaxAge and
       TryParseHTTPDate(AttrValue, ExpiresAt) then
    begin
      Expired := ExpiresAt <= LocalTimeToUniversal(Now);
      C.Expires := ExpiresAt;
    end;
  end;

  // A server cookie supersedes a SetCookie cookie of the same name.
  RemoveName(C.Name, True);
  Idx := IndexOf(C.Name, C.Domain, C.Path, False);
  if Expired then
  begin
    if Idx >= 0 then
      Delete(FItems, Idx, 1);
  end
  else if Idx >= 0 then
    FItems[Idx] := C
  else
    Insert(C, FItems, Length(FItems));
end;

function TCookieJar.HeaderFor(const URL: string;
  IncludeGlobal: Boolean): string;
var
  URI: TURI;
  Host, Path: string;
  IsHTTPS, Send: Boolean;
  I: Integer;
begin
  Result := '';
  RemoveExpired;
  URI := ParseURI(URL);
  Host := LowerCase(URI.Host);
  Path := URLPath(URI);
  IsHTTPS := SameText(URI.Protocol, 'https');
  for I := 0 to High(FItems) do
  begin
    if FItems[I].Global then
      Send := IncludeGlobal
    else
    begin
      if FItems[I].HostOnly then
        Send := Host = FItems[I].Domain
      else
        Send := DomainMatches(Host, FItems[I].Domain);
      Send := Send and PathMatches(Path, FItems[I].Path) and
        (IsHTTPS or not FItems[I].Secure);
    end;
    if Send then
    begin
      if Result <> '' then
        Result := Result + '; ';
      Result := Result + FItems[I].Name + '=' + FItems[I].Value;
    end;
  end;
end;

function TCookieJar.Get(const Name: string): string;
var
  I: Integer;
begin
  RemoveExpired;
  for I := 0 to High(FItems) do
    if FItems[I].Name = Name then
      Exit(FItems[I].Value);
  Result := '';
end;

function TCookieJar.Count: Integer;
begin
  RemoveExpired;
  Result := Length(FItems);
end;

procedure ApplySetCookieHeaders(var Cookies: TCookieJar; Headers: TStrings;
  const URL: string);
var
  I: Integer;
begin
  for I := 0 to Headers.Count - 1 do
    if SameText(Trim(Headers.Names[I]), 'Set-Cookie') then
      Cookies.Apply(Trim(Headers.ValueFromIndex[I]), URL);
end;

function THttpSession.StartRequest(const FullURL: string; const URI: TURI;
  AllowRedirects: Boolean): TRequestHTTPClient;
var
  Client: TSessionHTTPClient;
begin
  Client := TSessionHTTPClient(AcquireClient(URI));
  try
    Client.CABundle := FCABundle;
    if (FClientCertificate.CertificateFile <> '') and SameText(URI.Protocol, 'https') then
    begin
      if FClientOrigin.Host = '' then FClientOrigin := OriginOf(URI);
      if SameHTTPOrigin(FClientOrigin, URI) then
        Client.ClientCertificate := FClientCertificate;
    end;
    Client.FInitialURL := FullURL;
    Client.AllowRedirect := AllowRedirects;
    Client.MaxRedirects := FMaxRedirects;
    Client.OnRedirect := @Client.HandleRedirect;
    if FTimeout <= 0 then FTimeout := 30000;
    Client.IOTimeout := FTimeout;
    Client.ConnectTimeout := FConnectTimeout;
    Client.ConfigureProxy(FProxy, FTrustEnv);
    Client.CookieJar := @FCookies;
    Result := Client;
  except
    Client.Free;
    raise;
  end;
end;

procedure THttpSession.FinishRequest(var Client: TRequestHTTPClient;
  const FinalURL: string; Generation: QWord);
begin
  ApplySetCookieHeaders(FCookies, Client.ResponseHeaders, FinalURL);
  if Client.Connected and (Generation = FPoolGeneration) and (FPoolSize > 0) then
  begin
    ReturnToPool(Client);
    Client := nil;
  end;
end;

function THttpSession.DoRequest(const Method, URL: string; Body: TStream;
  const ContentType: string; const Headers: array of TKeyValue;
  const Params: array of TKeyValue; AllowRedirects: Boolean; Target: TStream;
  OnProgress: TProgressProc; OnProgressEvent: TProgressEvent): TResponse;
var
  Client: TRequestHTTPClient;
  FullURL: string;
  Generation: QWord;
  URI: TURI;
begin
  FullURL := AppendQueryParams(GetFullURL(URL), Params);
  URI := ParseURI(FullURL, False);
  Generation := FPoolGeneration;
  Client := StartRequest(FullURL, URI, AllowRedirects);
  try
    ApplyRequestHeaders(Client, DefaultHeaders(FullURL), True);
    if ContentType <> '' then Client.AddHeader('Content-Type', ContentType);
    Client.Digest := DigestFor(URI, FDigestOrigin);
    ApplyRequestHeaders(Client, Headers, True);
    Client.KeepConnection := (FPoolSize > 0) and not RequestsClose(Client.RequestHeaders);
    if Assigned(Target) then
      Result := ExecuteRequest(Client, Method, FullURL, Body, Target,
        OnProgress, OnProgressEvent, FRetryCount, FRetryDelay)
    else
      Result := ExecuteRequest(Client, Method, FullURL, Body, FRetryCount,
        FRetryDelay);
    FinishRequest(Client, Result.URL, Generation);
  finally
    Client.Free;
  end;
end;

function THttpSession.DoStreamGet(const URL: string; Target: TStream;
  OnProgress: TProgressProc; OnProgressEvent: TProgressEvent): TResponse;
begin
  if Target = nil then
    raise ERequestError.Create('Stream cannot be nil');
  Result := DoRequest('GET', URL, nil, '', [], [], FAllowRedirects, Target, OnProgress,
    OnProgressEvent);
end;

function THttpSession.DoDownload(const URL, FilePath: string;
  OnProgress: TProgressProc; OnProgressEvent: TProgressEvent): TResponse;
var
  PartFile: TDownloadFile;
begin
  PartFile := TDownloadFile.Create(FilePath);
  try
    Result := DoStreamGet(URL, PartFile.Stream, OnProgress, OnProgressEvent);
    if Result.OK then
      PartFile.Commit;
  finally
    PartFile.Free;
  end;
end;

function THttpSession.DoTextRequest(const Method, URL, Body: string;
  HasBody: Boolean; const ContentType: string;
  const Headers: array of TKeyValue;
  const Params: array of TKeyValue): TResponse;
var
  Stream: TStringStream;
begin
  if HasBody then
    Stream := TStringStream.Create(Body)
  else
    Stream := nil;
  try
    if HasBody then
      Result := DoRequest(Method, URL, Stream, ContentType, Headers, Params, FAllowRedirects)
    else
      Result := DoRequest(Method, URL, nil, '', Headers, Params, FAllowRedirects);
  finally
    Stream.Free;
  end;
end;

function THttpSession.Get(const URL: string; AllowRedirects: Boolean): TResponse;
begin
  Result := Get(URL, [], [], AllowRedirects);
end;

function THttpSession.Get(const URL: string): TResponse;
begin
  Result := Get(URL, [], []);
end;

function THttpSession.Get(const URL: string;
  const Headers: array of TKeyValue): TResponse;
begin
  Result := Get(URL, Headers, []);
end;

function THttpSession.Get(const URL: string;
  const Headers, Params: array of TKeyValue): TResponse;
begin
  Result := Get(URL, Headers, Params, FAllowRedirects);
end;

function THttpSession.Get(const URL: string; const Headers, Params: array of TKeyValue;
  AllowRedirects: Boolean): TResponse;
begin
  Result := DoRequest('GET', URL, nil, '', Headers, Params, AllowRedirects);
end;

function THttpSession.GetWithParams(const URL: string;
  const Params: array of TKeyValue): TResponse;
begin
  Result := Get(URL, [], Params);
end;

function THttpSession.Post(const URL: string; const Body: string; const ContentType: string): TResponse;
begin
  Result := DoTextRequest('POST', URL, Body, True, ContentType, [], []);
end;

function THttpSession.PostJSON(const URL: string; const JSON: string): TResponse;
begin
  Result := Post(URL, JSON, 'application/json');
end;

function THttpSession.PostJSON(const URL: string;
  const JSON: TJSONData): TResponse;
begin
  if JSON = nil then
    raise ERequestError.Create('JSON data cannot be nil');
  Result := PostJSON(URL, JSON.AsJSON);
end;

function THttpSession.PutJSON(const URL: string; const JSON: string): TResponse;
begin
  Result := Put(URL, JSON, 'application/json');
end;

function THttpSession.PutJSON(const URL: string;
  const JSON: TJSONData): TResponse;
begin
  if JSON = nil then
    raise ERequestError.Create('JSON data cannot be nil');
  Result := PutJSON(URL, JSON.AsJSON);
end;

function THttpSession.PatchJSON(const URL: string;
  const JSON: string): TResponse;
begin
  Result := Patch(URL, JSON, 'application/json');
end;

function THttpSession.PatchJSON(const URL: string;
  const JSON: TJSONData): TResponse;
begin
  if JSON = nil then
    raise ERequestError.Create('JSON data cannot be nil');
  Result := PatchJSON(URL, JSON.AsJSON);
end;

function THttpSession.PostForm(const URL: string;
  const Fields: array of TKeyValue): TResponse;
begin
  Result := Post(URL, EncodeFormFields(Fields),
    'application/x-www-form-urlencoded');
end;

function THttpSession.PostMultipart(const URL: string;
  const Fields, Files: array of TKeyValue): TResponse;
var
  Body: TStream;
  ContentType: string;
begin
  Body := BuildMultipartBody(Fields, Files, ContentType);
  try
    Result := DoRequest('POST', URL, Body, ContentType, [], [], FAllowRedirects);
  finally
    Body.Free;
  end;
end;

function THttpSession.Put(const URL: string; const Body: string;
                        const ContentType: string): TResponse;
begin
  Result := DoTextRequest('PUT', URL, Body, True, ContentType, [], []);
end;

function THttpSession.Patch(const URL: string; const Body: string;
                          const ContentType: string): TResponse;
begin
  Result := DoTextRequest('PATCH', URL, Body, True, ContentType, [], []);
end;

function THttpSession.Delete(const URL: string): TResponse;
begin
  Result := DoTextRequest('DELETE', URL, '', False, '', [], []);
end;

function THttpSession.Head(const URL: string): TResponse;
begin
  Result := DoTextRequest('HEAD', URL, '', False, '', [], []);
end;

function THttpSession.Prepare(const Method, URL: string; const Body: string;
  const ContentType: string): TPreparedRequest;
begin
  Result := Prepare(Method, URL, Body, ContentType, [], []);
end;

function THttpSession.Prepare(const Method, URL: string;
  const Headers: array of TKeyValue): TPreparedRequest;
begin
  Result := Prepare(Method, URL, Headers, []);
end;

function THttpSession.Prepare(const Method, URL: string;
  const Headers, Params: array of TKeyValue): TPreparedRequest;
begin
  Result := Prepare(Method, URL, '', '', Headers, Params);
end;

function THttpSession.Prepare(const Method, URL, Body, ContentType: string;
  const Headers, Params: array of TKeyValue): TPreparedRequest;
var
  FullURL: string;
  Origin: TURI;
begin
  FullURL := GetFullURL(URL);
  // A failed validation must not bind Digest credentials to a new origin.
  Origin := FDigestOrigin;
  Result := BuildPreparedRequest(Method, FullURL, Body, ContentType,
    DefaultHeaders(FullURL), Headers, Params, DigestFor(ParseURI(FullURL, False), Origin));
  FDigestOrigin := Origin;
end;

function THttpSession.Send(const Prepared: TPreparedRequest): TResponse;
begin
  Result := Send(Prepared, FAllowRedirects);
end;

function THttpSession.Send(const Prepared: TPreparedRequest;
  AllowRedirects: Boolean): TResponse;
var
  Client: TRequestHTTPClient;
  Generation: QWord;
begin
  Generation := FPoolGeneration;
  Client := StartRequest(Prepared.URL, ParseURI(Prepared.URL, False), AllowRedirects);
  try
    Client.KeepConnection := (FPoolSize > 0) and
      not ConnectionClose(Prepared.HeaderValue('Connection'));
    Result := ExecutePreparedRequest(Client, Prepared, FRetryCount, FRetryDelay);
    FinishRequest(Client, Result.URL, Generation);
  finally
    Client.Free;
  end;
end;

function THttpSession.TrySend(const Prepared: TPreparedRequest): TRequestResult;
begin
  Result := TrySend(Prepared, FAllowRedirects);
end;

function THttpSession.TrySend(const Prepared: TPreparedRequest;
  AllowRedirects: Boolean): TRequestResult;
begin
  try
    Result.Response := Send(Prepared, AllowRedirects);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.Send(const Method, URL: string; const Body: string;
  const ContentType: string; const Headers: array of TKeyValue;
  const Params: array of TKeyValue): TResponse;
begin
  Result := DoTextRequest(UpperCase(Method), URL, Body, Body <> '',
    ContentType, Headers, Params);
end;

// Exception-free variants

function THttpSession.TryGet(const URL: string; AllowRedirects: Boolean): TRequestResult;
begin
  Result := TryGet(URL, [], [], AllowRedirects);
end;

function THttpSession.TryGet(const URL: string; const Headers, Params: array of TKeyValue;
  AllowRedirects: Boolean): TRequestResult;
begin
  try
    Result.Response := Get(URL, Headers, Params, AllowRedirects);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryGet(const URL: string): TRequestResult;
begin
  Result := TryGet(URL, [], []);
end;

function THttpSession.TryGet(const URL: string;
  const Headers: array of TKeyValue): TRequestResult;
begin
  Result := TryGet(URL, Headers, []);
end;

function THttpSession.TryGetWithParams(const URL: string;
  const Params: array of TKeyValue): TRequestResult;
begin
  Result := TryGet(URL, [], Params);
end;

function THttpSession.TryGet(const URL: string;
  const Headers, Params: array of TKeyValue): TRequestResult;
begin
  Result := TryGet(URL, Headers, Params, FAllowRedirects);
end;

function THttpSession.TryPost(const URL: string; const Body: string;
  const ContentType: string): TRequestResult;
begin
  try
    Result.Response := Post(URL, Body, ContentType);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryPutJSON(const URL: string;
  const JSON: string): TRequestResult;
begin
  try
    Result.Response := PutJSON(URL, JSON);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryPatchJSON(const URL: string;
  const JSON: string): TRequestResult;
begin
  try
    Result.Response := PatchJSON(URL, JSON);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryPostJSON(const URL: string;
  const JSON: string): TRequestResult;
begin
  try
    Result.Response := PostJSON(URL, JSON);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryPostForm(const URL: string;
  const Fields: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := PostForm(URL, Fields);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryPostMultipart(const URL: string;
  const Fields, Files: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := PostMultipart(URL, Fields, Files);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryPut(const URL: string; const Body: string;
  const ContentType: string): TRequestResult;
begin
  try
    Result.Response := Put(URL, Body, ContentType);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryPatch(const URL: string; const Body: string;
  const ContentType: string): TRequestResult;
begin
  try
    Result.Response := Patch(URL, Body, ContentType);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryDelete(const URL: string): TRequestResult;
begin
  try
    Result.Response := Delete(URL);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryHead(const URL: string): TRequestResult;
begin
  try
    Result.Response := Head(URL);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TrySend(const Method, URL: string; const Body: string;
  const ContentType: string; const Headers: array of TKeyValue;
  const Params: array of TKeyValue): TRequestResult;
begin
  try
    Result.Response := Send(Method, URL, Body, ContentType, Headers, Params);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

// Streaming downloads

function THttpSession.Download(const URL, FilePath: string): TResponse;
begin
  Result := DoDownload(URL, FilePath, nil, nil);
end;

function THttpSession.Download(const URL, FilePath: string;
  OnProgress: TProgressProc): TResponse;
begin
  Result := DoDownload(URL, FilePath, OnProgress, nil);
end;

function THttpSession.Download(const URL, FilePath: string;
  OnProgress: TProgressEvent): TResponse;
begin
  Result := DoDownload(URL, FilePath, nil, OnProgress);
end;

function THttpSession.TryDownload(const URL, FilePath: string): TRequestResult;
begin
  Result := TryDownload(URL, FilePath, TProgressProc(nil));
end;

function THttpSession.TryDownload(const URL, FilePath: string;
  OnProgress: TProgressProc): TRequestResult;
begin
  try
    Result.Response := DoDownload(URL, FilePath, OnProgress, nil);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryDownload(const URL, FilePath: string;
  OnProgress: TProgressEvent): TRequestResult;
begin
  try
    Result.Response := DoDownload(URL, FilePath, nil, OnProgress);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.Iterate(const URL: string; Target: TBodyIterator): TResponse;
begin
  try
    Result := GetToStream(URL, Target);
  finally
    Target.Free;
  end;
end;

function THttpSession.IterContent(const URL: string; OnChunk: TChunkFunc;
  ChunkSize: Integer): TResponse;
begin
  Result := Iterate(URL, TBodyIterator.CreateChunks(ChunkSize, OnChunk, nil));
end;

function THttpSession.IterContent(const URL: string; OnChunk: TChunkEvent;
  ChunkSize: Integer): TResponse;
begin
  Result := Iterate(URL, TBodyIterator.CreateChunks(ChunkSize, nil, OnChunk));
end;

function THttpSession.IterLines(const URL: string; OnLine: TLineFunc;
  MaxLineBytes: Integer): TResponse;
begin
  Result := Iterate(URL, TBodyIterator.CreateLines(MaxLineBytes, OnLine, nil));
end;

function THttpSession.IterLines(const URL: string; OnLine: TLineEvent;
  MaxLineBytes: Integer): TResponse;
begin
  Result := Iterate(URL, TBodyIterator.CreateLines(MaxLineBytes, nil, OnLine));
end;

function THttpSession.GetToStream(const URL: string; Stream: TStream): TResponse;
begin
  Result := DoStreamGet(URL, Stream, nil, nil);
end;

function THttpSession.GetToStream(const URL: string; Stream: TStream;
  OnProgress: TProgressProc): TResponse;
begin
  Result := DoStreamGet(URL, Stream, OnProgress, nil);
end;

function THttpSession.GetToStream(const URL: string; Stream: TStream;
  OnProgress: TProgressEvent): TResponse;
begin
  Result := DoStreamGet(URL, Stream, nil, OnProgress);
end;

function THttpSession.TryGetToStream(const URL: string;
  Stream: TStream): TRequestResult;
begin
  Result := TryGetToStream(URL, Stream, TProgressProc(nil));
end;

function THttpSession.TryGetToStream(const URL: string; Stream: TStream;
  OnProgress: TProgressProc): TRequestResult;
begin
  try
    Result.Response := DoStreamGet(URL, Stream, OnProgress, nil);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

function THttpSession.TryGetToStream(const URL: string; Stream: TStream;
  OnProgress: TProgressEvent): TRequestResult;
begin
  try
    Result.Response := DoStreamGet(URL, Stream, nil, OnProgress);
    Result.Success := True;
    Result.Error := '';
  except
    on E: Exception do
      SetTryFailure(Result, E);
  end;
end;

// Session Configuration

procedure THttpSession.SetHeader(const Name, Value: string);
begin
  if FDigest.Enabled and SameText(Name, 'Authorization') then SetDigestAuth('', '');
  FHeaders.SetItem(Name, Value);
end;

procedure THttpSession.SetCookie(const Name, Value: string);
begin
  FCookies.SetGlobal(Name, Value);
end;

procedure THttpSession.SetBaseURL(const URL: string);
begin
  FBaseURL := URL;
  if (FClientCertificate.CertificateFile <> '') and (FClientOrigin.Host = '') and
     (URL <> '') then FClientOrigin := OriginOf(ParseURI(URL, False));
  if FDigest.Enabled and (FDigestOrigin.Host = '') and (URL <> '') then
    FDigestOrigin := OriginOf(ParseURI(URL, False));
end;

procedure THttpSession.SetUserAgent(const UserAgent: string);
begin
  FUserAgent := UserAgent;
end;

procedure THttpSession.SetClientCertificate(const CertificateFile, KeyFile: string);
begin
  FClientCertificate := ClientCertificateFiles(CertificateFile, KeyFile);
  Close;
  FClientOrigin := Default(TURI);
  if (CertificateFile <> '') and (FBaseURL <> '') then
    FClientOrigin := OriginOf(ParseURI(FBaseURL, False));
end;

procedure THttpSession.SetCABundle(const FilePath: string);
begin
  Close;
  FCABundle := FilePath;
end;

procedure THttpSession.SetTimeout(Timeout: Integer);
begin
  FTimeout := Timeout;
end;

procedure THttpSession.SetConnectTimeout(Timeout: Integer);
begin
  if Timeout < 0 then
    Timeout := 0;
  FConnectTimeout := Timeout;
end;

procedure THttpSession.SetTrustEnv(Enabled: Boolean);
begin
  if FTrustEnv = Enabled then Exit;
  Close;
  FTrustEnv := Enabled;
end;

procedure THttpSession.SetProxy(const Host: string; Port: Integer;
  const UserName: string; const Password: string);
begin
  ValidateProxy(Host, Port);
  Close;
  FProxy.Host := Host;
  FProxy.Port := Port;
  FProxy.UserName := UserName;
  FProxy.Password := Password;
end;

procedure THttpSession.SetBasicAuth(const UserName, Password: string);
begin
  SetHeader('Authorization', KVBasic(UserName, Password).Value);
end;

procedure THttpSession.SetDigestAuth(const UserName, Password: string);
begin
  if UserName <> '' then ValidateDigestUser(UserName);
  FHeaders.Remove('Authorization');
  FDigestOrigin := Default(TURI);
  if UserName = '' then
  begin
    FDigest := Default(TDigestAuth);
    Exit;
  end;
  FDigest.Init(UserName, Password);
  if FBaseURL <> '' then FDigestOrigin := OriginOf(ParseURI(FBaseURL, False));
end;

procedure THttpSession.SetBearerToken(const Token: string);
begin
  SetHeader('Authorization', KVBearer(Token).Value);
end;

procedure THttpSession.SetRedirects(AllowRedirects: Boolean; MaxRedirects: Integer);
begin
  FMaxRedirects := CheckedRedirectLimit(MaxRedirects);
  FAllowRedirects := AllowRedirects;
end;

procedure THttpSession.SetRetry(MaxRetries, BaseDelayMS: Integer);
begin
  if MaxRetries < 0 then
    MaxRetries := 0;
  if BaseDelayMS < 0 then
    BaseDelayMS := 0;
  FRetryCount := MaxRetries;
  FRetryDelay := BaseDelayMS;
end;

// Cookie Management

procedure THttpSession.ClearCookies;
begin
  FCookies.Clear;
end;

function THttpSession.GetCookie(const Name: string): string;
begin
  Result := FCookies.Get(Name);
end;

// Header Management

procedure THttpSession.ClearHeaders;
begin
  FHeaders.Clear;
  FDigest := Default(TDigestAuth);
  FDigestOrigin := Default(TURI);
  FHeaders.SetItem('Accept', 'application/json');
  // Do NOT set Content-Type here; set per-request
end;

procedure THttpSession.Init;
begin
  // Init is now an optional reset method. Local variables and fields are
  // initialized automatically by the advanced-record Initialize operator.
  Close;
  FPoolSize := DEFAULT_POOL_SIZE;
  ClearHeaders;
  ClearCookies;
  FBaseURL := '';
  FCABundle := '';
  FClientCertificate := Default(TClientCertificateFiles);
  FClientOrigin := Default(TURI);
  FUserAgent := DEFAULT_USER_AGENT;
  FTimeout := 30000;
  FRetryCount := DEFAULT_RETRY_COUNT;
  FRetryDelay := DEFAULT_RETRY_DELAY_MS;
  SetRedirects(True);
  FConnectTimeout := 3000;
  FProxy := Default(TProxySettings);
  FTrustEnv := True;
end;

end.
