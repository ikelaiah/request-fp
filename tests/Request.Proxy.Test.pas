unit Request.Proxy.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  SysUtils, fpcunit, testregistry, Request, Request.Session, Request.Proxy,
  Test.Support;

type
  TEnvironmentProxyTests = class(TTestCase)
  private
    function ProxyURL(const Credentials: string = ''): string;
    function Target(const R: TResponse): string;
  protected
    procedure TearDown; override;
  published
    procedure HTTPForwarding;
    procedure HTTPSConnect;
    procedure SchemeSelection;
    procedure NoProxyRules;
    procedure RedirectRouting;
    procedure SessionPool;
    procedure ExplicitSettings;
    procedure InvalidSettings;
    procedure VariablePrecedence;
  end;

implementation

{$IFDEF UNIX}
function SetEnv(Name, Value: PChar; Overwrite: Integer): Integer; cdecl; external 'c' name 'setenv';
function UnsetEnv(Name: PChar): Integer; cdecl; external 'c' name 'unsetenv';
{$ENDIF}

const
  Echo = '/proxy-echo';
  ForeignURL = 'http://example.invalid/proxy-echo';

{ with_tls.py starts this test process with an isolated environment. }
procedure PutEnv(const Name, Value: string);
begin
  {$IFDEF WINDOWS}
  if Value = '' then
    Win32Check(SetEnvironmentVariable(PChar(Name), nil) or
      (GetLastError = ERROR_ENVVAR_NOT_FOUND))
  else
    Win32Check(SetEnvironmentVariable(PChar(Name), PChar(Value)));
  {$ELSE}
  if Value = '' then
  begin
    if UnsetEnv(PChar(Name)) <> 0 then RaiseLastOSError;
  end
  else if SetEnv(PChar(Name), PChar(Value), 1) <> 0 then RaiseLastOSError;
  {$ENDIF}
end;

procedure TEnvironmentProxyTests.TearDown;
begin
  Http.SetProxy('', 0);
  Http.SetTrustEnv(True);
  PutEnv('HTTP_PROXY', '');
  PutEnv('HTTPS_PROXY', '');
  PutEnv('NO_PROXY', '');
  PutEnv('REQUEST_METHOD', '');
  {$IFDEF UNIX}
  PutEnv('http_proxy', '');
  PutEnv('https_proxy', '');
  PutEnv('no_proxy', '');
  {$ENDIF}
  inherited TearDown;
end;

function TEnvironmentProxyTests.ProxyURL(const Credentials: string): string;
begin
  Result := StringReplace(TestBaseURL, '://', '://' + Credentials, []);
end;

function TEnvironmentProxyTests.Target(const R: TResponse): string;
begin
  AssertEquals(200, R.StatusCode);
  Result := R.JSON.GetPath('target').AsString;
end;

procedure TEnvironmentProxyTests.HTTPForwarding;
var
  R: TResponse;
begin
  PutEnv('HTTP_PROXY', ProxyURL('alice%40work:a+b%3Ac%2F@') + '/');
  PutEnv('HTTPS_PROXY', 'unsupported://unused');
  R := Http.Get(ForeignURL);
  AssertEquals(ForeignURL, Target(R));
  AssertEquals(KVBasic('alice@work', 'a+b:c/').Value,
    R.JSON.GetPath('proxy_authorization').AsString);
  PutEnv('NO_PROXY', 'localhost, 127.0.0.1');
  R := Http.Get(TestURL(Echo));
  AssertEquals(Echo, Target(R));
  AssertEquals('', R.JSON.GetPath('proxy_authorization').AsString);
end;

procedure TEnvironmentProxyTests.HTTPSConnect;
var
  S: THttpSession;
  URL: string;
  Attempt: TRequestResult;
begin
  URL := 'https://origin.invalid:' + GetEnvironmentVariable('REQUEST_FP_TEST_TLS_DNS');
  S.SetCABundle(GetEnvironmentVariable('REQUEST_FP_TEST_CA'));
  PutEnv('HTTP_PROXY', 'unsupported://unused');
  PutEnv('HTTPS_PROXY', 'http://proxyuser:proxypass@127.0.0.1:' +
    GetEnvironmentVariable('REQUEST_FP_TEST_AUTH_PROXY'));
  AssertEquals('ok', S.Get(URL + '/health').Text);
  PutEnv('HTTPS_PROXY', 'http://proxyuser:wrong@127.0.0.1:' +
    GetEnvironmentVariable('REQUEST_FP_TEST_AUTH_PROXY'));
  Attempt := S.TryGet(URL + '/health');
  AssertFalse('New credentials require a new CONNECT', Attempt.Success);
  AssertTrue(Attempt.Error, Pos('407', Attempt.Error) > 0);
  PutEnv('NO_PROXY', 'localhost');
  AssertEquals('ok', S.Get(StringReplace(URL, 'origin.invalid', 'localhost', []) +
    '/health').Text);
end;

procedure TEnvironmentProxyTests.SchemeSelection;
var
  S: THttpSession;
  R: TResponse;
  Port: string;
begin
  Port := GetEnvironmentVariable('REQUEST_FP_TEST_TLS_DNS');
  S.SetCABundle(GetEnvironmentVariable('REQUEST_FP_TEST_CA'));
  PutEnv('HTTP_PROXY', 'unsupported://unused');
  AssertEquals('ok', S.Get('https://localhost:' + Port + '/health').Text);
  PutEnv('HTTP_PROXY', TestBaseURL);
  PutEnv('https_proxy', '127.0.0.1:' + GetEnvironmentVariable('REQUEST_FP_TEST_PROXY'));
  R := S.GetWithParams('http://example.invalid/redirect-to',
    [KV('url', 'https://origin.invalid:' + Port + Echo)]);
  AssertEquals(1, Length(R.History));
  AssertEquals(Echo, Target(R));
  AssertEquals('', R.JSON.GetPath('proxy_authorization').AsString);
end;

procedure TEnvironmentProxyTests.NoProxyRules;
begin
  AssertTrue(MatchesNoProxy('EXAMPLE.org', 80, 'other, .example.org'));
  AssertTrue(MatchesNoProxy('api.example.org.', 443, 'EXAMPLE.ORG:443'));
  AssertFalse(MatchesNoProxy('notexample.org', 80, 'example.org'));
  AssertFalse(MatchesNoProxy('api.example.org', 80, 'example.org:443'));
  AssertTrue(MatchesNoProxy('127.0.0.1', 8000, '127.0.0.1:8000'));
  AssertFalse(MatchesNoProxy('127.0.0.1', 8000, '0.0.1'));
  AssertFalse(MatchesNoProxy('host.127.0.0.1', 80, '127.0.0.1'));
  AssertTrue(MatchesNoProxy('10.23.4.12', 80, '10.23.0.0/16'));
  AssertFalse(MatchesNoProxy('10.24.4.12', 80, '10.23.0.0/16'));
  AssertFalse(MatchesNoProxy('10.23.4.12', 80, '10.23.0.0/33'));
  AssertTrue(MatchesNoProxy('[::1]', 443, 'localhost, ::1'));
  AssertTrue(MatchesNoProxy('[::1]', 443, '[::1]:443'));
  AssertFalse(MatchesNoProxy('[::1]', 443, '[::1]:80'));
  AssertTrue(MatchesNoProxy('any.host', 80, ' * '));
end;

procedure TEnvironmentProxyTests.RedirectRouting;
var
  S: THttpSession;
  R: TResponse;
begin
  PutEnv('HTTP_PROXY', ProxyURL('user:pass@'));
  PutEnv('NO_PROXY', '127.0.0.1');
  R := S.GetWithParams('http://example.invalid/redirect-to', [KV('url', TestURL(Echo))]);
  AssertEquals(Echo, Target(R));
  AssertEquals('', R.JSON.GetPath('proxy_authorization').AsString);
  R := Http.GetWithParams(TestURL('/redirect-to'), [KV('url', ForeignURL)]);
  AssertEquals(ForeignURL, Target(R));
end;

procedure TEnvironmentProxyTests.SessionPool;
var
  S: THttpSession;
  R: TResponse;
  ID: string;
begin
  S.SetBaseURL(TestBaseURL);
  AssertEquals(Echo, Target(S.Get(Echo)));
  PutEnv('HTTP_PROXY', Copy(TestBaseURL, Length('http://') + 1, MaxInt));
  R := S.Get(Echo);
  AssertEquals(TestURL(Echo), Target(R));
  ID := R.HeaderValue('X-Fixture-Connection');
  AssertEquals(ID, S.Get(Echo).HeaderValue('X-Fixture-Connection'));
  PutEnv('NO_PROXY', '*');
  R := S.Get(Echo);
  AssertEquals(Echo, Target(R));
  AssertTrue('Discard old proxy socket', ID <> R.HeaderValue('X-Fixture-Connection'));
end;

procedure TEnvironmentProxyTests.ExplicitSettings;
var
  S, Other: THttpSession;
  Host: string;
  Port: Integer;
begin
  AssertTrue(LocalFixtureHostPort(Host, Port));
  AssertTrue(Http.GetTrustEnv);
  AssertTrue(S.TrustEnv);
  PutEnv('HTTP_PROXY', 'invalid://unused');
  S.SetTrustEnv(False);
  Other := S;
  AssertFalse(Other.TrustEnv);
  AssertEquals(Echo, Target(Other.Get(TestURL(Echo))));
  Other.Init;
  AssertFalse(Other.TryGet(TestURL(Echo)).Success);
  Http.SetTrustEnv(False);
  AssertEquals(Echo, Target(Http.Get(TestURL(Echo))));
  PutEnv('NO_PROXY', '*');
  S.SetProxy(Host, Port);
  AssertEquals(ForeignURL, Target(S.Get(ForeignURL)));
  Http.SetTrustEnv(True);
  Http.SetProxy(Host, Port);
  AssertEquals(ForeignURL, Target(Http.Get(ForeignURL)));
  Http.SetProxy('', 0);
  AssertEquals(Echo, Target(Http.Get(TestURL(Echo))));
  PutEnv('NO_PROXY', '');
  PutEnv('HTTP_PROXY', TestBaseURL);
  AssertEquals(ForeignURL, Target(Http.Get(ForeignURL)));
  S.SetProxy('', 0);
  AssertEquals(Echo, Target(S.Get(TestURL(Echo))));
  S.TrustEnv := True;
  AssertEquals(ForeignURL, Target(S.Get(ForeignURL)));
end;

procedure TEnvironmentProxyTests.InvalidSettings;
const
  Invalid: array[0..9] of string = ('https://alice:secret@localhost:3128',
    'http://:3128', 'localhost:65536', 'localhost:0', 'localhost:abc',
    'socks5://localhost:1080', 'http://alice:secret%0D@localhost', 'http://',
    'http://alice:secret%ZZ@localhost', 'http://localhost/path');
var
  Value: string;
  Attempt: TRequestResult;
begin
  for Value in Invalid do
  begin
    PutEnv('HTTP_PROXY', Value);
    Attempt := Http.TryGet(TestURL('/health'));
    AssertFalse('Never silently go direct', Attempt.Success);
    AssertEquals(0, Attempt.Response.StatusCode);
    AssertTrue(Pos('HTTP_PROXY', Attempt.Error) > 0);
    AssertEquals(0, Pos('secret', Attempt.Error));
  end;
  PutEnv('NO_PROXY', '*');
  AssertEquals('ok', Http.Get(TestURL('/health')).Text);
  PutEnv('NO_PROXY', '');
  PutEnv('HTTP_PROXY', 'http://proxy.example/');
  AssertEquals(80, EnvironmentProxy('http', 'example.org', 80).Port);
end;

procedure TEnvironmentProxyTests.VariablePrecedence;
begin
  PutEnv('HTTP_PROXY', 'invalid://ignored');
  PutEnv('REQUEST_METHOD', 'GET');
  AssertEquals(Echo, Target(Http.Get(TestURL(Echo))));
  {$IFDEF UNIX}
  PutEnv('http_proxy', TestBaseURL);
  AssertEquals(ForeignURL, Target(Http.Get(ForeignURL)));
  PutEnv('REQUEST_METHOD', '');
  PutEnv('NO_PROXY', '*');
  PutEnv('no_proxy', 'localhost');
  AssertEquals(ForeignURL, Target(Http.Get(ForeignURL)));
  {$ENDIF}
end;

initialization
  if GetEnvironmentVariable('REQUEST_FP_TEST_CA') <> '' then
    RegisterTest(TEnvironmentProxyTests);
end.
