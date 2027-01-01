unit Request.TLS.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Request, Request.Session, Test.Support;

type
  TTLSVerificationTests = class(TTestCase)
  private
    FRoot, FPreviousBundle: string;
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
  FPreviousBundle := Http.GetCABundle;
  Http.SetCABundle('');
end;

procedure TTLSVerificationTests.TearDown;
begin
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

initialization
  if GetEnvironmentVariable('REQUEST_FP_TEST_CA') <> '' then
    RegisterTest(TTLSVerificationTests);
end.
