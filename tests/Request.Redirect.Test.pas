unit Request.Redirect.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Request, Request.Session, Test.Support;

type
  TRedirectTests = class(TTestCase)
  published
    procedure PostBecomesGet;
    procedure HeadStaysHead;
    procedure MissingLocation;
    procedure HistoryAndFinalURL;
    procedure EscapedLocations;
    procedure InspectOneRedirect;
    procedure SessionPolicy;
    procedure RedirectLimit;
    procedure PreservedUploads;
    procedure Streaming;
    procedure RejectUnsafeTargets;
  end;

implementation

procedure TRedirectTests.PostBecomesGet;
var
  R: TResponse;
  Status: Integer;
begin
  for Status := 301 to 303 do
  begin
    R := Http.Post(TestURL('/redirect-to?status=' + IntToStr(Status)), 'a=1');
    AssertEquals(200, R.StatusCode);
    AssertEquals('GET has no upload', '', R.JSON.GetPath('data').AsString);
    AssertTrue(R.JSON.FindPath('headers.Content-Type') = nil);
    AssertTrue(R.JSON.FindPath('headers.Content-Length') = nil);
  end;
end;

procedure TRedirectTests.HeadStaysHead;
var
  R: TResponse;
begin
  R := Http.Head(TestURL('/redirect-to?status=303'));
  AssertEquals('yes', R.HeaderValue('X-Fixture-Head'));
  AssertEquals('', R.Text);
end;

procedure TRedirectTests.MissingLocation;
var
  R: TResponse;
begin
  R := Http.Get(TestURL('/redirect/missing'));
  AssertEquals(302, R.StatusCode);
  AssertEquals('no location', R.Text);
  AssertFalse(R.IsRedirect);
  AssertEquals(0, Length(R.History));
  R := Http.Get(TestURL('/redirect-to?url='));
  AssertEquals(302, R.StatusCode);
  AssertFalse(R.IsRedirect);
  R := Http.Get(TestURL('/redirect-to?status=304'));
  AssertEquals(304, R.StatusCode);
  AssertFalse(R.IsRedirect);
end;

procedure TRedirectTests.HistoryAndFinalURL;
var
  R, Other: TResponse;
begin
  R := Http.Get(TestURL('/redirect/2'));
  AssertEquals('ok', R.Text);
  AssertEquals(TestURL('/health'), R.URL);
  AssertFalse(R.IsRedirect);
  AssertEquals(2, Length(R.History));
  AssertEquals(302, R.History[0].StatusCode);
  AssertEquals('GET', R.History[0].Method);
  AssertEquals(TestURL('/redirect/2'), R.History[0].URL);
  AssertEquals('1', R.History[0].Location);
  AssertEquals(TestURL('/redirect/1'), R.History[0].NextURL);
  AssertEquals(R.History[0].NextURL, R.History[1].URL);
  AssertEquals(R.URL, R.History[1].NextURL);
  Other := R;
  Other.History[0].URL := '';
  AssertEquals(TestURL('/redirect/2'), R.History[0].URL);
  R := Http.GetWithParams(TestURL('/get'), [KV('page', '2')]);
  AssertEquals(TestURL('/get?page=2'), R.URL);
  AssertEquals(0, Length(R.History));
end;

procedure TRedirectTests.EscapedLocations;
const
  Path = '/get?value=a%2Fb%26c%3Dd';
var
  R: TResponse;
begin
  R := Http.GetWithParams(TestURL('/redirect-to'), [KV('url', Path)]);
  AssertEquals(Path, R.History[0].Location);
  AssertEquals(TestURL(Path), R.URL);
  AssertEquals('a/b&c=d', R.JSON.GetPath('args.value').AsString);
  R := Http.GetWithParams(TestURL('/redirect-to'),
    [KV('url', Copy(TestURL('/health'), Pos(':', TestBaseURL) + 1, MaxInt))]);
  AssertEquals(TestURL('/health'), R.URL);
end;

procedure TRedirectTests.InspectOneRedirect;
var
  R: TResponse;
  Attempt: TRequestResult;
  S: THttpSession;
begin
  R := Http.Get(TestURL('/redirect/2'), False);
  AssertTrue(R.IsRedirect);
  AssertEquals(302, R.StatusCode);
  AssertEquals('redirecting', R.Text);
  AssertEquals('1', R.HeaderValue('Location'));
  AssertEquals(TestURL('/redirect/2'), R.URL);
  AssertEquals(0, Length(R.History));
  AssertEquals('ok', Http.Get(TestURL('/redirect/2')).Text);
  AssertTrue(Http.TryGet(TestURL('/redirect/2'), False).Response.IsRedirect);
  R := Http.Get(TestURL('/redirect-to'), [KV('X-Trace', 'test')],
    [KV('url', '/health')], False);
  AssertEquals('/health', R.HeaderValue('Location'));
  Http.SetRedirects(False);
  try
    Attempt := Http.TryGet(TestURL('/redirect/1'));
    AssertTrue(Attempt.Success);
    AssertFalse(Attempt.OK);
    AssertTrue(Attempt.Response.IsRedirect);
    AssertEquals('ok', Http.Get(TestURL('/redirect/2'), True).Text);
    AssertTrue(Http.Post(TestURL('/redirect-to'), 'x=1').IsRedirect);
    AssertEquals('ok', S.Get(TestURL('/redirect/1')).Text);
  finally
    Http.SetRedirects(True);
  end;
end;

procedure TRedirectTests.SessionPolicy;
var
  S, Other: THttpSession;
  R: TResponse;
begin
  S.SetBaseURL(TestBaseURL);
  S.Get('/health');
  S.SetRedirects(False);
  R := S.Get('/redirect-set-cookie?name=login&value=yes');
  AssertTrue(R.IsRedirect);
  AssertEquals('yes', S.GetCookie('login'));
  AssertEquals('ok', S.Get('/redirect/2', True).Text);
  AssertTrue(S.TryGet('/redirect/2', True).OK);
  R := S.TryGet('/redirect-to', [KV('X-Trace', 'test')],
    [KV('url', '/headers')], True).Response;
  AssertEquals('test', R.JSON.GetPath('headers.X-Trace').AsString);
  AssertTrue(S.Get('/redirect/2').IsRedirect);
  Other := S;
  S.SetRedirects(True);
  R := S.Get('/redirect/2');
  AssertEquals(2, Length(R.History));
  AssertTrue(Other.Get('/redirect/2').IsRedirect);
  AssertEquals(0, Length(S.Get('/health').History));
  Other.Init;
  AssertEquals('ok', Other.Get(TestURL('/redirect/2')).Text);
end;

procedure TRedirectTests.RedirectLimit;
var
  S: THttpSession;
  Attempt: TRequestResult;
begin
  S.SetBaseURL(TestBaseURL);
  S.SetRedirects(True, 1);
  AssertTrue(S.AllowRedirects);
  AssertEquals(1, S.MaxRedirects);
  AssertEquals('ok', S.Get('/redirect/1').Text);
  try
    S.Get('/redirect/2');
    Fail('Expected the second redirect to exceed the limit');
  except
    on E: ETooManyRedirects do AssertTrue(Pos('1', E.Message) > 0);
  end;
  S.SetRedirects(True, 0);
  AssertTrue(S.Get('/redirect/1', False).IsRedirect);
  AssertFalse(S.TryGet('/redirect/1').Success);
  try
    S.SetRedirects(False, 256);
    Fail('Out-of-range limits must not wrap');
  except
    on E: ERequestError do AssertTrue(S.AllowRedirects);
  end;
  Http.SetRedirects(True, 2);
  try
    Attempt := Http.TryGet(TestURL('/redirect/2'));
    AssertEquals(2, Length(Attempt.Response.History));
    Attempt := Http.TryGet(TestURL('/redirect/loop'));
    AssertFalse(Attempt.Success);
    AssertEquals(0, Attempt.Response.StatusCode);
    AssertEquals('', Attempt.Response.URL);
    AssertEquals(0, Length(Attempt.Response.History));
    AssertTrue(Attempt.Error, Pos('redirect', Attempt.Error) > 0);
    try
      Http.SetRedirects(False, -1);
      Fail('Negative limits should fail');
    except
      on E: ERequestError do AssertEquals(2, Http.GetMaxRedirects);
    end;
  finally
    Http.SetRedirects(True);
  end;
  AssertTrue(Http.GetAllowRedirects);
  AssertEquals(DEFAULT_MAX_REDIRECTS, Http.GetMaxRedirects);
end;

procedure TRedirectTests.PreservedUploads;
var
  S: THttpSession;
  R: TResponse;
  Status: Integer;
begin
  S.SetBaseURL(TestBaseURL);
  for Status := 307 to 308 do
  begin
    R := S.Post('/redirect-to?status=' + IntToStr(Status), 'name=Ada');
    AssertEquals('POST', R.History[0].Method);
    AssertEquals('Ada', R.JSON.GetPath('form.name').AsString);
  end;
  R := S.Put('/redirect-to?status=301', 'name=Ada');
  AssertEquals('name=Ada', R.JSON.GetPath('data').AsString);
  R := S.Put('/redirect-to?status=302', 'name=Ada');
  AssertEquals('', R.JSON.GetPath('data').AsString);
end;

procedure TRedirectTests.Streaming;
var
  S: THttpSession;
  R: TResponse;
  Target: TStringStream;
begin
  S.SetBaseURL(TestBaseURL);
  Target := TStringStream.Create('');
  try
    S.SetRedirects(False);
    R := S.GetToStream('/redirect/2', Target);
    AssertEquals('redirecting', R.Text);
    AssertEquals('', Target.DataString);
    S.SetRedirects(True);
    R := S.GetToStream('/redirect/2', Target);
    AssertEquals(2, Length(R.History));
    AssertEquals('ok', Target.DataString);
    AssertEquals('', R.Text);
  finally
    Target.Free;
  end;
end;

procedure TRedirectTests.RejectUnsafeTargets;
var
  Attempt: TRequestResult;
begin
  Attempt := Http.TryGetWithParams(TestURL('/redirect-to'),
    [KV('url', 'file:///private')]);
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('redirect', Attempt.Error) > 0);
end;

initialization
  RegisterTest(TRedirectTests);
end.
