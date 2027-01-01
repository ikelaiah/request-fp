unit Request.Digest.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Request, Request.Session, Test.Support;

type
  TDigestTests = class(TTestCase)
  published
    procedure AlgorithmsAndTarget;
    procedure ReplaysPost;
    procedure RejectedCredentials;
    procedure UnsupportedChallenges;
    procedure StaleNonce;
    procedure MultipleChallenges;
    procedure InvalidCredentials;
    procedure SessionReuse;
    procedure Redirects;
    procedure StreamFinalBody;
  end;

implementation

const
  Endpoint = '/digest-auth';
  User = 'alice';
  Password = 'test-password';

procedure TDigestTests.AlgorithmsAndTarget;
const
  Algorithms: array[0..5] of string = ('MD5', 'MD5-sess', 'SHA-256',
    'SHA-256-sess', 'SHA-512-256', 'SHA-512-256-sess');
var
  Algorithm: string;
  R: TResponse;
begin
  for Algorithm in Algorithms do
  begin
    R := Http.Get(TestURL(Endpoint + '?value=a%2Fb#skip'),
      [KVDigest(User, Password)], [KV('algorithm', Algorithm)]);
    AssertEquals(Algorithm, 200, R.StatusCode);
    AssertEquals('00000001:', R.Text);
    AssertEquals(0, Length(R.History));
  end;
  R := Http.Get(TestURL(Endpoint + '?mode=legacy&algorithm=MD5'),
    [KVDigest(User, Password)]);
  AssertEquals(':', R.Text);
end;

procedure TDigestTests.ReplaysPost;
var
  R: TResponse;
begin
  R := Http.Post(TestURL(Endpoint), 'name=Ada', [KVDigest(User, Password)]);
  AssertEquals('00000001:name=Ada', R.Text);
end;

procedure TDigestTests.RejectedCredentials;
var
  Attempt: TRequestResult;
begin
  Attempt := Http.TryGet(TestURL(Endpoint), [KVDigest(User, 'incorrect')]);
  AssertTrue(Attempt.Error, Attempt.Success);
  AssertEquals(401, Attempt.Response.StatusCode);
  AssertEquals('denied', Attempt.Response.Text);
  AssertEquals('yes', Attempt.Response.HeaderValue('X-Digest-Sent'));
  AssertEquals('no', Http.Get(TestURL(Endpoint)).HeaderValue('X-Digest-Sent'));
end;

procedure TDigestTests.UnsupportedChallenges;
const
  Params: array[0..4] of string = ('mode=unsupported', 'mode=malformed',
    'algorithm=unknown', 'mode=userhash', 'mode=duplicate');
var
  Param: string;
  R: TResponse;
begin
  for Param in Params do
  begin
    R := Http.Get(TestURL(Endpoint + '?' + Param), [KVDigest(User, Password)]);
    AssertEquals(Param, 401, R.StatusCode);
    AssertEquals('no', R.HeaderValue('X-Digest-Sent'));
  end;
end;

procedure TDigestTests.StaleNonce;
var
  R: TResponse;
begin
  AssertEquals('00000001:', Http.Get(TestURL(Endpoint + '?mode=stale'),
    [KVDigest(User, Password)]).Text);
  R := Http.Get(TestURL(Endpoint + '?mode=rotating'), [KVDigest(User, Password)]);
  AssertEquals(401, R.StatusCode);
  AssertEquals('another', R.HeaderValue('X-Challenge'));
end;

procedure TDigestTests.MultipleChallenges;
begin
  AssertEquals('00000001:', Http.Get(TestURL(Endpoint + '?mode=multiple'),
    [KVDigest(User, Password)]).Text);
end;

procedure TDigestTests.InvalidCredentials;
var
  S: THttpSession;
  Attempt: TRequestResult;
begin
  AssertEquals('', KVDigest(User, Password).Value);
  try
    S.SetDigestAuth('invalid:user', Password);
    Fail('Digest user names cannot contain a colon');
  except
    on E: ERequestError do AssertEquals(0, Pos(Password, E.Message));
  end;
  try
    KVDigest(User + #13#10 + 'X-Extra', Password);
    Fail('Digest user names cannot contain a header break');
  except
    on E: ERequestError do AssertEquals(0, Pos(Password, E.Message));
  end;
  Attempt := Http.TryGet(StringReplace(TestURL(Endpoint), '://', '://user@', []),
    [KVDigest(User, Password)]);
  AssertFalse(Attempt.Success);
  AssertEquals(0, Pos(Password, Attempt.Error));
end;

procedure TDigestTests.SessionReuse;
var
  S, Other: THttpSession;
begin
  S.SetBaseURL(TestBaseURL);
  S.SetBearerToken('replaced');
  S.SetDigestAuth(User, Password);
  AssertEquals('00000001:', S.Get(Endpoint + '?mode=cookies').Text);
  AssertEquals('yes', S.GetCookie('challenge'));
  S.Close;
  AssertEquals('00000002:', S.Get(Endpoint).Text);
  AssertEquals(400, S.Get(Endpoint, [KVBearer('override')]).StatusCode);
  AssertEquals('00000003:', S.Get(Endpoint).Text);
  Other := S;
  AssertEquals('00000001:', Other.Get(Endpoint).Text);
  Other.ClearHeaders;
  AssertEquals(401, Other.Get(Endpoint).StatusCode);
  AssertEquals(200, Other.Get(Endpoint, [KVDigest(User, Password)]).StatusCode);
  AssertEquals(401, Other.Get(Endpoint).StatusCode);
  AssertEquals('00000004:', S.Get(Endpoint).Text);
  AssertEquals('00000001:', S.Get(Endpoint, [KVDigest(User, Password)]).Text);
  AssertEquals('00000005:', S.Get(Endpoint).Text);
  S.SetBasicAuth(User, Password);
  AssertEquals(400, S.Get(Endpoint).StatusCode);
  S.SetDigestAuth('', '');
  AssertEquals(401, S.Get(Endpoint).StatusCode);
end;

procedure TDigestTests.Redirects;
var
  S: THttpSession;
  R: TResponse;
  OtherURL: string;
begin
  S.SetBaseURL(TestBaseURL);
  S.SetDigestAuth(User, Password);
  R := S.Get(Endpoint + '?mode=redirect');
  AssertEquals(1, Length(R.History));
  AssertEquals('00000002:', R.Text);
  if Pos('127.0.0.1', TestBaseURL) = 0 then Exit;
  OtherURL := StringReplace(TestURL(Endpoint), '127.0.0.1', 'localhost', []);
  R := S.GetWithParams('/redirect-to', [KV('url', OtherURL)]);
  AssertEquals(401, R.StatusCode);
  AssertEquals('no', R.HeaderValue('X-Digest-Sent'));
  AssertEquals(401, S.Get(OtherURL).StatusCode);
end;

procedure TDigestTests.StreamFinalBody;
var
  Target: TStringStream;
  S: THttpSession;
begin
  S.SetDigestAuth(User, Password);
  Target := TStringStream.Create('');
  try
    AssertEquals(200, S.GetToStream(TestURL(Endpoint), Target).StatusCode);
    AssertEquals('00000001:', Target.DataString);
  finally
    Target.Free;
  end;
end;

initialization
  RegisterTest(TDigestTests);
end.
