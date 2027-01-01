unit Request.TLS.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Request, Request.Session, Test.Support;

type
  TTLSVerificationTests = class(TTestCase)
  private
    FRoot, FPreviousBundle: string;
    FClientCert, FClientKey, FCombined: string;
    function URL(const Site: string; const Host: string = 'localhost'): string;
    procedure AssertRejected(const Address, Detail: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure SystemRejectsUnknownCA;
    procedure PrivateRootAndIntermediate;
    procedure HostnameAndIPAddress;
    procedure ExpiredAndWrongPurpose;
    procedure InvalidBundleFailsClosed;
    procedure SessionTrustIsIndependent;
    procedure RedirectsVerifyEachServer;
    procedure StreamingFailureKeepsDestination;
    procedure SessionReusesVerifiedConnection;
    procedure ClientCertificateFiles;
    procedure ClientCertificateErrors;
    procedure ClientCertificateServerTrust;
    procedure ClientCertificateSession;
    procedure ClientCertificateRedirects;
    procedure ClientCertificateReturnToOrigin;
    procedure ClientCertificateTunnel;
    procedure ProxyConnect;
    procedure ProxyAuthentication;
    procedure DigestThroughTunnel;
    procedure ProxyTrust;
    procedure ProxyRedirectsAndReuse;
    procedure ProxyRejectsInvalidResponses;
    procedure ProxySettingsAndAuthority;
  end;

implementation

const
  {$IF DEFINED(WINDOWS) OR DEFINED(DARWIN)}
  UnknownCAError = 'rejected the certificate chain';
  {$ELSE}
  UnknownCAError = 'issuer certificate';
  {$ENDIF}

procedure TTLSVerificationTests.SetUp;
begin
  inherited SetUp;
  FRoot := GetEnvironmentVariable('REQUEST_FP_TEST_CA');
  FClientCert := GetEnvironmentVariable('REQUEST_FP_TEST_CLIENT_CERT');
  FClientKey := GetEnvironmentVariable('REQUEST_FP_TEST_CLIENT_KEY');
  FCombined := GetEnvironmentVariable('REQUEST_FP_TEST_CLIENT_PEM');
  FPreviousBundle := Http.GetCABundle;
  Http.SetCABundle('');
end;

procedure TTLSVerificationTests.TearDown;
begin
  Http.SetClientCertificate('');
  Http.SetCABundle(FPreviousBundle);
  inherited TearDown;
end;

function TTLSVerificationTests.URL(const Site, Host: string): string;
begin
  Result := 'https://' + Host + ':' +
    GetEnvironmentVariable('REQUEST_FP_TEST_TLS_' + Site);
end;

procedure TTLSVerificationTests.AssertRejected(const Address, Detail: string);
begin
  try
    Http.Get(Address);
    Fail('Expected certificate rejection');
  except
    on E: ECertificateError do
      AssertTrue(E.Message, Pos(Detail, LowerCase(E.Message)) > 0);
  end;
end;

procedure TTLSVerificationTests.SystemRejectsUnknownCA;
var
  Attempt: TRequestResult;
begin
  AssertRejected(URL('DNS') + '/health', UnknownCAError);
  Attempt := Http.TryGet(URL('DNS') + '/health');
  AssertFalse(Attempt.Success);
  AssertEquals(0, Attempt.Response.StatusCode);
  AssertTrue(Attempt.Error, Pos('TLS certificate verification failed', Attempt.Error) > 0);
end;

procedure TTLSVerificationTests.PrivateRootAndIntermediate;
var
  Response: TResponse;
begin
  Http.SetCABundle(FRoot);
  Response := Http.Get(URL('DNS') + '/health');
  AssertEquals(200, Response.StatusCode);
  AssertEquals('ok', Response.Text);
  Http.SetCABundle('');
  AssertRejected(URL('DNS') + '/health', UnknownCAError);
end;

procedure TTLSVerificationTests.HostnameAndIPAddress;
begin
  Http.SetCABundle(FRoot);
  AssertEquals('ok', Http.Get(URL('IP', '127.0.0.1') + '/health').Text);
  AssertRejected(URL('DNS', '127.0.0.1') + '/get', 'does not match');
  // Both certificates have CN=localhost. Only a matching SAN is valid.
  AssertRejected(URL('IP') + '/get', 'does not match');
  AssertRejected(URL('WRONG') + '/get', 'does not match');
end;

procedure TTLSVerificationTests.ExpiredAndWrongPurpose;
begin
  Http.SetCABundle(FRoot);
  AssertRejected(URL('EXPIRED') + '/get', 'expired');
  AssertRejected(URL('CLIENT') + '/get', 'purpose');
end;

procedure TTLSVerificationTests.InvalidBundleFailsClosed;
begin
  Http.SetCABundle(FRoot + '.missing');
  AssertRejected(URL('DNS') + '/get', 'ca bundle');
  AssertEquals('HTTP is independent of CA settings', 'ok', Http.Get(TestURL('/health')).Text);
end;

procedure TTLSVerificationTests.SessionTrustIsIndependent;
var
  Session, Other: THttpSession;
  Attempt: TRequestResult;
begin
  Session.SetBaseURL(URL('DNS'));
  Session.SetCABundle(FRoot);
  AssertEquals('ok', Session.Get('/health').Text);
  Other := Session;
  Session.Init;
  Attempt := Session.TryGet(URL('DNS') + '/get');
  AssertFalse(Attempt.Success);
  AssertTrue(Other.TryGet('/health').OK);
  AssertRejected(URL('DNS') + '/get', UnknownCAError);
  Other.SetCABundle('');
  AssertFalse(Other.TryGet('/health').Success);
end;

procedure TTLSVerificationTests.RedirectsVerifyEachServer;
var
  Session: THttpSession;
  Attempt: TRequestResult;
begin
  Http.SetCABundle(FRoot);
  AssertEquals('ok', Http.GetWithParams(TestURL('/redirect-to'),
    [KV('url', URL('DNS') + '/health')]).Text);
  AssertRejected(AppendQueryParams(TestURL('/redirect-to'),
    [KV('url', URL('WRONG') + '/get')]), 'does not match');
  Session.SetCABundle(FRoot);
  Attempt := Session.TryGetWithParams(URL('DNS') + '/redirect-to',
    [KV('url', URL('WRONG') + '/get')]);
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('does not match', Attempt.Error) > 0);
  Attempt := Http.TryGetWithParams(URL('DNS') + '/redirect-to',
    [KV('url', TestURL('/health'))]);
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('Refusing redirect', Attempt.Error) > 0);
end;

procedure TTLSVerificationTests.StreamingFailureKeepsDestination;
var
  Target: TMemoryStream;
  Attempt: TRequestResult;
begin
  Target := TMemoryStream.Create;
  try
    Target.WriteByte(42);
    Attempt := Http.TryGetToStream(URL('DNS') + '/bytes/1024', Target);
    AssertFalse(Attempt.Success);
    AssertEquals(1, Target.Size);
  finally
    Target.Free;
  end;
end;

procedure TTLSVerificationTests.SessionReusesVerifiedConnection;
var
  Session: THttpSession;
  ID: string;
begin
  Session.SetBaseURL(URL('DNS'));
  Session.SetCABundle(FRoot);
  ID := Session.Get('/health').HeaderValue('X-Fixture-Connection');
  AssertTrue(ID <> '');
  AssertEquals(ID, Session.Get('/get').HeaderValue('X-Fixture-Connection'));
  AssertFalse('A different port requires its own handshake',
    Session.TryGet(URL('WRONG') + '/get').Success);
  AssertEquals(ID, Session.Get('/health').HeaderValue('X-Fixture-Connection'));
  Session.SetCABundle('');
  AssertFalse('Changing trust invalidates live connections', Session.TryGet('/health').Success);
end;

function ProxyPort(const Name: string = 'PROXY'): Integer;
begin
  Result := StrToInt(GetEnvironmentVariable('REQUEST_FP_TEST_' + Name));
end;

procedure TTLSVerificationTests.ClientCertificateFiles;
var
  Address: string;
  R: TResponse;
begin
  Address := URL('MTLS') + '/health';
  Http.SetCABundle(FRoot);
  AssertFalse('The server requires a client certificate', Http.TryGet(Address).Success);
  Http.SetClientCertificate(FClientCert, FClientKey);
  R := Http.Get(Address);
  AssertEquals('device', R.HeaderValue('X-Fixture-Client'));
  AssertEquals('ok', R.Text);
  Http.SetClientCertificate(FCombined);
  AssertEquals('device', Http.Get(Address).HeaderValue('X-Fixture-Client'));
  Http.SetClientCertificate('');
  AssertEquals('', Http.Get(URL('OPTIONAL') + '/health').HeaderValue('X-Fixture-Client'));
end;

procedure TTLSVerificationTests.ClientCertificateErrors;
var
  Directory: string;
  Attempt: TRequestResult;
begin
  Directory := ExtractFilePath(FClientKey);
  Http.SetCABundle(FRoot);
  Http.SetClientCertificate(FClientCert + '.missing', FClientKey);
  AssertRejected(URL('MTLS') + '/health', 'client certificate');
  AssertEquals('ok', Http.Get(TestURL('/health')).Text);
  Http.SetClientCertificate(FClientCert, FClientKey + '.missing');
  AssertRejected(URL('MTLS') + '/health', 'private key');
  Http.SetClientCertificate(FClientCert, Directory + 'server.key');
  AssertRejected(URL('MTLS') + '/health', 'private key');
  Http.SetClientCertificate(FClientCert, Directory + 'encrypted.key');
  Attempt := Http.TryGet(URL('MTLS') + '/health');
  AssertFalse(Attempt.Success);
  AssertEquals(0, Attempt.Response.StatusCode);
  AssertTrue(Attempt.Error, Pos('private key', Attempt.Error) > 0);
  AssertEquals(0, Pos(Directory, Attempt.Error));
  Http.SetClientCertificate(FClientCert);
  AssertRejected(URL('MTLS') + '/health', 'private key');
  Http.SetClientCertificate(Directory + 'device.pem', FClientKey);
  AssertFalse('The issuer is required in the client chain',
    Http.TryGet(URL('MTLS') + '/health').Success);
  try
    Http.SetClientCertificate('', FClientKey);
    Fail('A key alone cannot identify a client');
  except
    on E: ECertificateError do AssertEquals(0, Pos(FClientKey, E.Message));
  end;
  Http.SetClientCertificate(FCombined);
  try
    Http.SetClientCertificate(FCombined + #0 + '.other');
    Fail('Reject truncated file paths');
  except
    on E: ECertificateError do AssertEquals(0, Pos(FCombined, E.Message));
  end;
  AssertEquals('ok', Http.Get(URL('MTLS') + '/health').Text);
end;

procedure TTLSVerificationTests.ClientCertificateServerTrust;
begin
  Http.SetClientCertificate(FCombined);
  AssertRejected(URL('UNTRUSTED') + '/health', UnknownCAError);
  Http.SetCABundle(FRoot);
  AssertRejected(URL('WRONG') + '/health', 'does not match');
  AssertRejected(URL('EXPIRED') + '/health', 'expired');
end;

procedure TTLSVerificationTests.ClientCertificateSession;
var
  S, Other: THttpSession;
  ID: string;
  R: TResponse;
begin
  S.SetBaseURL(URL('OPTIONAL'));
  S.SetCABundle(FRoot);
  Http.SetClientCertificate(FCombined);
  AssertEquals('', S.Get('/health').HeaderValue('X-Fixture-Client'));
  S.SetClientCertificate(FClientCert, FClientKey);
  R := S.Get('/health');
  AssertEquals('device', R.HeaderValue('X-Fixture-Client'));
  ID := R.HeaderValue('X-Fixture-Connection');
  AssertEquals(ID, S.Get('/get').HeaderValue('X-Fixture-Connection'));
  Other := S;
  S.SetClientCertificate('');
  AssertEquals('', S.Get('/health').HeaderValue('X-Fixture-Client'));
  AssertEquals('device', Other.Get('/health').HeaderValue('X-Fixture-Client'));
  Other.Init;
  Other.SetCABundle(FRoot);
  AssertEquals('', Other.Get(URL('OPTIONAL') + '/health').HeaderValue('X-Fixture-Client'));
end;

procedure TTLSVerificationTests.ClientCertificateRedirects;
var
  S: THttpSession;
  R: TResponse;
  Dest: string;
begin
  Dest := URL('OPTIONAL') + '/health';
  S.SetClientCertificate(FCombined);
  S.SetBaseURL(URL('MTLS'));
  S.SetCABundle(FRoot);
  R := S.Get('/redirect-to?url=/health');
  AssertEquals('device', R.HeaderValue('X-Fixture-Client'));
  R := S.GetWithParams('/redirect-to', [KV('url', Dest)]);
  AssertEquals(1, Length(R.History));
  AssertEquals('', R.HeaderValue('X-Fixture-Client'));
  AssertEquals('', S.Get(Dest).HeaderValue('X-Fixture-Client'));
  Http.SetClientCertificate(FCombined);
  Http.SetCABundle(FRoot);
  R := Http.GetWithParams(TestURL('/redirect-to'), [KV('url', Dest)]);
  AssertEquals('', R.HeaderValue('X-Fixture-Client'));
end;

procedure TTLSVerificationTests.ClientCertificateReturnToOrigin;
var
  S: THttpSession;
  Via, Dest: string;
  R: TResponse;
begin
  S.SetCABundle(FRoot);
  S.SetClientCertificate(FCombined);
  Dest := URL('OPTIONAL') + '/health';
  Via := AppendQueryParams(URL('DNS') + '/redirect-to', [KV('url', Dest)]);
  R := S.GetWithParams(URL('OPTIONAL') + '/redirect-to', [KV('url', Via)]);
  AssertEquals(2, Length(R.History));
  AssertEquals('', R.HeaderValue('X-Fixture-Client'));
  // A direct call must not reuse the anonymous connection from the redirect.
  AssertEquals('device', S.Get(Dest).HeaderValue('X-Fixture-Client'));
  S.SetBaseURL(URL('MTLS'));
  AssertFalse('Changing the base URL must not move the certificate',
    S.TryGet('/health').Success);
end;

procedure TTLSVerificationTests.ClientCertificateTunnel;
var
  S: THttpSession;
  Target: TStringStream;
begin
  S.SetCABundle(FRoot);
  S.SetClientCertificate(FCombined);
  S.SetProxy('127.0.0.1', ProxyPort);
  Target := TStringStream.Create('');
  try
    AssertEquals(200, S.GetToStream(URL('MTLS', 'origin.invalid') + '/health',
      Target).StatusCode);
    AssertEquals('ok', Target.DataString);
  finally
    Target.Free;
  end;
end;

procedure TTLSVerificationTests.ProxyConnect;
var
  R: TResponse;
  Origin: string;
begin
  Http.SetCABundle(FRoot);
  Http.SetProxy('127.0.0.1', ProxyPort);
  try
    // Only the fixture proxy knows how to reach this host.
    Origin := URL('DNS', 'origin.invalid');
    R := Http.Get(Origin + '/proxy-echo?x=a%2Fb');
    AssertEquals(200, R.StatusCode);
    AssertEquals('origin.invalid', R.HeaderValue('X-Fixture-SNI'));
    AssertEquals('', R.HeaderValue('X-Proxy-Only'));
    AssertEquals('/proxy-echo?x=a%2Fb', R.JSON.GetPath('target').AsString);
    AssertEquals(Copy(Origin, 9, MaxInt), R.JSON.GetPath('host').AsString);
    AssertEquals('', R.JSON.GetPath('proxy_authorization').AsString);
    R := Http.Get(URL('IP', '127.0.0.1') + '/health');
    AssertEquals('ok', R.Text);
    AssertEquals('', R.HeaderValue('X-Fixture-SNI'));
    R := Http.Get(URL('IP', '[::1]') + '/proxy-echo');
    AssertEquals('[::1]:' + GetEnvironmentVariable('REQUEST_FP_TEST_TLS_IP'),
      R.JSON.GetPath('host').AsString);
    AssertEquals('', R.HeaderValue('X-Fixture-SNI'));
  finally
    Http.SetProxy('', 0);
  end;
end;

procedure TTLSVerificationTests.ProxyAuthentication;
var
  S: THttpSession;
  R: TResponse;
  Attempt: TRequestResult;
begin
  S.SetCABundle(FRoot);
  S.SetBaseURL(URL('DNS'));
  S.SetProxy('127.0.0.1', ProxyPort('AUTH_PROXY'), 'proxyuser', 'wrong');
  Attempt := S.TryGet('/health');
  AssertFalse(Attempt.Success);
  AssertEquals(0, Attempt.Response.StatusCode);
  AssertTrue(Attempt.Error, Pos('407', Attempt.Error) > 0);
  AssertEquals(0, Pos('wrong', Attempt.Error));
  AssertEquals(0, Pos('private', Attempt.Error));
  S.SetProxy('127.0.0.1', ProxyPort('AUTH_PROXY'), 'proxyuser', 'proxypass');
  S.SetHeader('Authorization', 'Bearer origin-only');
  S.SetHeader('Proxy-Authorization', 'must not reach the origin');
  S.SetCookie('session', 'origin-only');
  R := S.Post('/post', 'payload');
  AssertEquals('payload', R.JSON.GetPath('data').AsString);
  AssertEquals('Bearer origin-only', R.JSON.GetPath('headers.Authorization').AsString);
  AssertEquals('session=origin-only', R.JSON.GetPath('headers.Cookie').AsString);
  AssertTrue(R.JSON.FindPath('headers.Proxy-Authorization') = nil);
  AssertEquals('', S.Get('/proxy-echo').JSON.GetPath('proxy_authorization').AsString);
  S.SetProxy('127.0.0.1', ProxyPort('AUTH_PROXY'));
  AssertFalse('New credentials require a new tunnel', S.TryGet('/health').Success);
  S.SetProxy('', 0);
  AssertEquals('', S.Get('/proxy-echo').JSON.GetPath('proxy_authorization').AsString);
end;

procedure TTLSVerificationTests.DigestThroughTunnel;
var
  S: THttpSession;
begin
  S.SetCABundle(FRoot);
  S.SetBaseURL(URL('DNS', 'origin.invalid'));
  S.SetProxy('127.0.0.1', ProxyPort('AUTH_PROXY'), 'proxyuser', 'proxypass');
  S.SetDigestAuth('alice', 'test-password');
  AssertEquals('00000001:', S.Get('/digest-auth?q=a%2Fb').Text);
  AssertEquals('00000002:', S.Get('/digest-auth').Text);
end;

procedure TTLSVerificationTests.ProxyTrust;
begin
  Http.SetProxy('127.0.0.1', ProxyPort);
  try
    AssertRejected(URL('DNS') + '/get', UnknownCAError);
    Http.SetCABundle(FRoot);
    AssertRejected(URL('WRONG') + '/get', 'does not match');
    AssertRejected(URL('DNS', '127.0.0.1') + '/get', 'does not match');
  finally
    Http.SetProxy('', 0);
  end;
end;

procedure TTLSVerificationTests.ProxyRedirectsAndReuse;
var
  S: THttpSession;
  R: TResponse;
  ID: string;
  Attempt: TRequestResult;
begin
  S.SetProxy('127.0.0.1', ProxyPort);
  S.SetCABundle(FRoot);
  S.SetBaseURL(URL('DNS', 'origin.invalid'));
  R := S.GetWithParams('http://start.invalid/redirect-to',
    [KV('url', URL('DNS', 'origin.invalid') + '/health')]);
  AssertEquals(1, Length(R.History));
  AssertEquals('ok', R.Text);
  ID := R.HeaderValue('X-Fixture-Connection');
  AssertTrue(ID <> '');
  AssertEquals(ID, S.Get('/gzip').HeaderValue('X-Fixture-Connection'));
  R := S.GetWithParams('/redirect-to', [KV('url', URL('DNS') + '/health')]);
  AssertTrue('New host requires a new tunnel', ID <> R.HeaderValue('X-Fixture-Connection'));
  AssertEquals('localhost', R.HeaderValue('X-Fixture-SNI'));
  Attempt := S.TryGetWithParams('/redirect-to', [KV('url', URL('WRONG') + '/get')]);
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('does not match', Attempt.Error) > 0);
  Attempt := S.TryGetWithParams('/redirect-to', [KV('url', 'http://start.invalid/get')]);
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('Refusing redirect', Attempt.Error) > 0);
end;

procedure TTLSVerificationTests.ProxyRejectsInvalidResponses;
var
  S: THttpSession;

  procedure Reject(const Host, Detail: string);
  begin
    try
      S.Get('https://' + Host + '.invalid/get');
      Fail('Expected rejected proxy response for ' + Host);
    except
      on E: EProxyError do AssertTrue(Host + ' returned ' + E.Message,
        (Pos('CONNECT', E.Message) > 0) and (Pos(Detail, E.Message) > 0));
    end;
  end;

begin
  S.SetProxy('127.0.0.1', ProxyPort);
  S.SetRetry(0, 0);
  Reject('malformed', 'status');
  Reject('oversized', '32 KiB');
  Reject('truncated', 'Incomplete');
  Reject('bad-header', 'Invalid proxy CONNECT header');
end;

procedure TTLSVerificationTests.ProxySettingsAndAuthority;
var
  S: THttpSession;
  Attempt: TRequestResult;
begin
  S.SetProxy('127.0.0.1', ProxyPort);
  S.SetCABundle(FRoot);
  S.SetPoolSize(0);
  try
    S.SetProxy('127.0.0.1', 0);
    Fail('Port zero must not silently bypass the proxy');
  except
    on E: EProxyError do AssertTrue(Pos('port', E.Message) > 0);
  end;
  AssertEquals('Invalid settings preserve the previous proxy', 'ok',
    S.Get(URL('DNS', 'origin.invalid') + '/health').Text);
  Attempt := S.TryGet('https://bad host.invalid/get');
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('Invalid host', Attempt.Error) > 0);
  Attempt := S.TryGet('https://bad' + #13#10 + 'Header.invalid/get');
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('Invalid host', Attempt.Error) > 0);
  try
    Http.SetProxy('127.0.0.1', 65536);
    Fail('Out-of-range ports must not wrap');
  except
    on E: EProxyError do AssertTrue(Pos('port', E.Message) > 0);
  end;
end;

initialization
  if GetEnvironmentVariable('REQUEST_FP_TEST_CA') <> '' then
    RegisterTest(TTLSVerificationTests);
end.
