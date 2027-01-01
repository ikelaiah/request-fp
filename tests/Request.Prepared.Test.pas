unit Request.Prepared.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  SysUtils, fpcunit, testregistry, Request, Request.Session, Test.Support;

type
  TPreparedRequestTests = class(TTestCase)
  published
    procedure InspectWithoutSending;
    procedure EditAndReplay;
    procedure IndependentCopies;
    procedure SessionSnapshot;
    procedure SessionCookies;
    procedure ReuseConnection;
    procedure DigestSnapshot;
    procedure RedirectPolicy;
    procedure TrySendResults;
    procedure RejectInvalidEdits;
    procedure RejectInvalidInputs;
  end;

implementation

procedure TPreparedRequestTests.InspectWithoutSending;
var
  P: TPreparedRequest;
begin
  P := Http.Prepare('get', 'https://example.invalid/search?lang=en#top',
    [KV('X-Trace', 'a:b'), KV('x-trace', 'last')], [KV('q', 'a b')]);
  AssertEquals('GET', P.Method);
  AssertEquals('https://example.invalid/search?lang=en&q=a%20b#top', P.URL);
  AssertEquals('last', P.HeaderValue('X-Trace'));
  AssertEquals(DEFAULT_USER_AGENT, P.HeaderValue('user-agent'));
  AssertEquals('gzip, deflate', P.HeaderValue('Accept-Encoding'));
  AssertEquals(3, Length(P.HeaderNames));
  AssertFalse(P.HasBody);
  AssertEquals('', P.HeaderValue('Content-Length'));
end;

procedure TPreparedRequestTests.EditAndReplay;
var
  P: TPreparedRequest;
  R: TResponse;
begin
  P := Http.Prepare('POST', TestURL('/post'), 'x=1');
  AssertEquals('application/x-www-form-urlencoded', P.HeaderValue('Content-Type'));
  AssertEquals('3', P.HeaderValue('Content-Length'));
  P.SetBody('{"id":42}', 'application/json');
  P.SetHeader('X-Trace', 'a:b');
  P.Method := 'put';
  P.URL := TestURL('/put?q=2');
  R := Http.Send(P);
  AssertEquals('PUT', R.JSON.GetPath('method').AsString);
  AssertEquals('2', R.JSON.GetPath('args.q').AsString);
  AssertEquals('a:b', R.JSON.GetPath('headers.X-Trace').AsString);
  AssertEquals('9', R.JSON.GetPath('headers.Content-Length').AsString);
  AssertEquals(42, R.JSON.GetPath('json.id').AsInteger);
  AssertEquals(P.Body, Http.Send(P).JSON.GetPath('data').AsString);
  P.Body := '';
  AssertTrue(P.HasBody);
  AssertEquals('0', Http.Send(P).JSON.GetPath('headers.Content-Length').AsString);
  P.ClearBody;
  AssertFalse(P.HasBody);
  AssertEquals('', P.HeaderValue('Content-Type'));
end;

procedure TPreparedRequestTests.IndependentCopies;
var
  P, Other: TPreparedRequest;
  R: TResponse;
begin
  P := Http.Prepare('POST', TestURL('/post'), 'a=b', 'text/plain',
    [KVBearer('original'), KV('X-Trace', 'first')], [KV('n', '1')]);
  Other := P;
  Other.RemoveHeader('AUTHORIZATION');
  AssertEquals('Bearer original', P.HeaderValue('Authorization'));
  Other := P;
  Other.SetHeader('x-trace', 'second');
  Other.RemoveHeader('AUTHORIZATION');
  Other.RemoveHeader('User-Agent');
  Other.RemoveHeader('Accept-Encoding');
  Other.Body := 'a'#0'b';
  R := Http.Send(Other);
  AssertFalse(Assigned(R.JSON.FindPath('headers.Authorization')));
  AssertFalse(Assigned(R.JSON.FindPath('headers.User-Agent')));
  AssertFalse(Assigned(R.JSON.FindPath('headers.Accept-Encoding')));
  // Check the fixture's escaped bytes before FPC's JSON parser decodes NUL.
  AssertTrue(R.Text, Pos('"data":"a\u0000b"', R.Text) > 0);
  AssertEquals('first', P.HeaderValue('X-Trace'));
  AssertEquals('Bearer original', P.HeaderValue('Authorization'));
  AssertEquals('a=b', P.Body);
end;

procedure TPreparedRequestTests.SessionSnapshot;
var
  S: THttpSession;
  P: TPreparedRequest;
  R: TResponse;
begin
  S.SetBaseURL(TestBaseURL);
  S.SetUserAgent('before');
  S.SetHeader('X-Trace', 'default');
  S.SetCookie('theme', 'light');
  AssertEquals('custom', S.Prepare('GET', '/get', [KV('X-Trace', 'custom')]).HeaderValue('X-Trace'));
  P := S.Prepare('GET', '/get', [KV('X-Trace', 'custom')], [KV('q', 'a b')]);
  AssertEquals(TestURL('/get?q=a%20b'), P.URL);
  AssertEquals('application/json', P.HeaderValue('Accept'));
  AssertEquals('theme=light', P.HeaderValue('Cookie'));
  P.RemoveHeader('Accept');
  S.SetUserAgent('after');
  S.SetHeader('X-Late', 'later');
  S.SetCookie('theme', 'dark');
  R := S.Send(P);
  AssertEquals('custom', R.JSON.GetPath('headers.X-Trace').AsString);
  AssertEquals('before', R.JSON.GetPath('headers.User-Agent').AsString);
  AssertEquals('theme=light', R.JSON.GetPath('headers.Cookie').AsString);
  AssertFalse(Assigned(R.JSON.FindPath('headers.Accept')));
  AssertFalse(Assigned(R.JSON.FindPath('headers.X-Late')));
  R := S.Send(Http.Prepare('GET', TestURL('/get')));
  AssertFalse(Assigned(R.JSON.FindPath('headers.Cookie')));
  AssertFalse(Assigned(R.JSON.FindPath('headers.X-Trace')));
  AssertEquals('default', S.Get('/get').JSON.GetPath('headers.X-Trace').AsString);
end;

procedure TPreparedRequestTests.SessionCookies;
var
  S: THttpSession;
  P: TPreparedRequest;
begin
  S.SetBaseURL(TestBaseURL);
  P := S.Prepare('GET', '/scope/a/set', [], [KV('h', 'id=42; Path=/scope/a')]);
  AssertEquals(200, S.Send(P).StatusCode);
  AssertEquals('id=42', S.Prepare('GET', '/scope/a/items').HeaderValue('Cookie'));
  AssertEquals('', S.Prepare('GET', '/scope/b').HeaderValue('Cookie'));
  P := S.Prepare('GET', '/scope/a/items');
  try
    P.URL := TestURL('/scope/b');
    Fail('Moved a scoped cookie to another path');
  except
    on E: ERequestError do ;
  end;
  P.RemoveHeader('Cookie');
  P.URL := TestURL('/scope/b');
  AssertEquals(200, S.Send(P).StatusCode);
end;

procedure TPreparedRequestTests.ReuseConnection;
var
  S: THttpSession;
  P: TPreparedRequest;
  ID: string;
begin
  S.SetBaseURL(TestBaseURL);
  P := S.Prepare('POST', '/post', 'x=1', 'text/plain', [KV('X-Test', 'one')], []);
  ID := S.Get('/get').HeaderValue('X-Fixture-Connection');
  AssertTrue(ID <> '');
  AssertEquals(ID, S.Send(P).HeaderValue('X-Fixture-Connection'));
  AssertEquals(ID, S.Send(P).HeaderValue('X-Fixture-Connection'));
  AssertEquals(ID, S.Get('/get').HeaderValue('X-Fixture-Connection'));
end;

procedure TPreparedRequestTests.DigestSnapshot;
var
  S: THttpSession;
  P: TPreparedRequest;
begin
  S.SetDigestAuth('alice', 'test-password');
  try
    S.Prepare('BAD METHOD', 'https://example.invalid/');
    Fail('Invalid method accepted');
  except
    on E: ERequestError do ;
  end;
  P := S.Prepare('POST', TestURL('/digest-auth'), 'a=b');
  S.SetDigestAuth('', '');
  AssertEquals('', P.HeaderValue('Authorization'));
  AssertEquals('00000001:a=b', S.Send(P).Text);
  P.RemoveHeader('Authorization');
  AssertEquals(401, S.Send(P).StatusCode);
  P := Http.Prepare('GET', TestURL('/digest-auth'), [KVDigest('alice', 'test-password')]);
  AssertEquals(200, Http.Send(P).StatusCode);
end;

procedure TPreparedRequestTests.RedirectPolicy;
var
  S: THttpSession;
  P: TPreparedRequest;
  R: TResponse;
begin
  P := Http.Prepare('POST', TestURL('/redirect-to'), 'x=1');
  AssertEquals(302, Http.Send(P, False).StatusCode);
  S.SetRedirects(False);
  AssertEquals(302, S.Send(P).StatusCode);
  R := S.Send(P, True);
  AssertEquals(200, R.StatusCode);
  AssertEquals(1, Length(R.History));
  AssertEquals('POST', P.Method);
  AssertEquals('x=1', P.Body);
end;

procedure TPreparedRequestTests.TrySendResults;
var
  S: THttpSession;
  P: TPreparedRequest;
  A: TRequestResult;
begin
  P := Default(TPreparedRequest);
  A := Http.TrySend(P);
  AssertFalse(A.Success);
  AssertTrue(A.Error <> '');
  AssertFalse(S.TrySend(P).Success);
  A := S.TrySend(S.Prepare('GET', TestURL('/status/404')));
  AssertTrue(A.Error, A.Success);
  AssertEquals(404, A.Response.StatusCode);
end;

procedure TPreparedRequestTests.RejectInvalidEdits;
const
  InvalidNames: array[0..3] of string = ('Host', 'Content-Length',
    'Transfer-Encoding', 'Bad:Name');
var
  P: TPreparedRequest;
  Name: string;
begin
  P := Http.Prepare('GET', TestURL('/get'));
  for Name in InvalidNames do
    try
      P.SetHeader(Name, '1');
      Fail('Accepted ' + Name);
    except
      on E: ERequestError do ;
    end;
  try
    P.SetHeader('X-Trace', 'ok'#13#10'Other: 1');
    Fail('Accepted a line break');
  except
    on E: ERequestError do ;
  end;
  try
    P.Method := 'BAD METHOD';
    Fail('Accepted an invalid method');
  except
    on E: ERequestError do ;
  end;
  try
    P.URL := 'https://example.invalid/';
    Fail('Allowed a change of origin');
  except
    on E: ERequestError do ;
  end;
  AssertEquals('GET', P.Method);
  AssertEquals(TestURL('/get'), P.URL);
end;

procedure TPreparedRequestTests.RejectInvalidInputs;
const
  BadURLs: array[0..4] of string = ('/relative', 'file:///a', 'http://',
    'https://user@example.invalid/', 'https://example.invalid/a'#10'b');
var
  URL: string;
  S: THttpSession;
begin
  for URL in BadURLs do
    try
      Http.Prepare('GET', URL);
      Fail('Unexpected URL accepted');
    except
      on E: ERequestError do ;
    end;
  S.SetHeader('X-Trace', 'a'#13'b');
  try
    S.Prepare('GET', TestURL('/get'));
    Fail('Invalid session header accepted');
  except
    on E: ERequestError do ;
  end;
end;

initialization
  RegisterTest(TPreparedRequestTests);
end.
