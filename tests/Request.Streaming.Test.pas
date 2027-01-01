unit Request.Streaming.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  SysUtils, fpcunit, testregistry, Request, Request.Session, Test.Support;

type
  TStreamingTests = class(TTestCase)
  private
    FCount, FBytes, FLargest: Integer;
    FFirst: TBytes;
    FLines: TStringArray;
    function CollectChunk(const Chunk: TBytes): Boolean;
    function CollectLine(const Line: string): Boolean;
    function FailChunk(const Chunk: TBytes): Boolean;
  published
    procedure BinaryChunks;
    procedure CompressedChunks;
    procedure SplitLines;
    procedure LineEndings;
    procedure EmptyAndErrorBodies;
    procedure StopEarly;
    procedure LiveFeed;
    procedure CorruptTail;
    procedure SessionReuse;
    procedure CallbackFailure;
    procedure TruncatedBody;
    procedure InvalidArguments;
    procedure LineLimit;
  end;

implementation

function TStreamingTests.CollectChunk(const Chunk: TBytes): Boolean;
var
  B: Byte;
begin
  if FCount = 0 then FFirst := Chunk;
  Inc(FCount);
  AssertTrue(Length(Chunk) > 0);
  if Length(Chunk) > FLargest then FLargest := Length(Chunk);
  for B in Chunk do
  begin
    if B <> FBytes mod 256 then Fail('Unexpected byte at ' + IntToStr(FBytes));
    Inc(FBytes);
  end;
  Result := True;
end;

function TStreamingTests.CollectLine(const Line: string): Boolean;
begin
  SetLength(FLines, Length(FLines) + 1);
  FLines[High(FLines)] := Line;
  Result := True;
end;

function TStreamingTests.FailChunk(const Chunk: TBytes): Boolean;
begin
  Inc(FCount);
  Result := False;
  raise ENetworkError.Create('callback failure');
end;

function StopChunk(const Chunk: TBytes): Boolean;
begin
  Result := False;
end;

function StopLine(const Line: string): Boolean;
begin
  Result := False;
end;

procedure TStreamingTests.BinaryChunks;
var
  R: TResponse;
begin
  R := Http.IterContent(TestURL('/stream-bytes/10003'), @CollectChunk, 37);
  AssertTrue(R.OK);
  AssertFalse(R.Stopped);
  AssertTrue(FLargest <= 37);
  AssertEquals(10003, FBytes);
  AssertEquals('Retained chunks stay valid', 0, FFirst[0]);
  AssertEquals(0, Length(R.Bytes));
end;

procedure TStreamingTests.CompressedChunks;
var
  S: THttpSession;
  R: TResponse;
begin
  S.SetBaseURL(TestBaseURL);
  R := S.IterContent('/redirect-to?url=/gzip%3Fbinary%3D1', @CollectChunk);
  AssertEquals(1, Length(R.History));
  AssertEquals('gzip', R.HeaderValue('Content-Encoding'));
  AssertTrue(FCount > 1);
  AssertEquals(262144, FBytes);
  AssertEquals('', R.Text);
end;

procedure TStreamingTests.SplitLines;
var
  R: TResponse;
begin
  R := Http.IterLines(TestURL('/stream-lines'), @CollectLine, 5);
  AssertTrue(R.OK);
  AssertEquals('', R.Text);
  AssertEquals(5, Length(FLines));
  AssertEquals('alpha', FLines[0]);
  AssertEquals('', FLines[1]);
  AssertEquals('caf'#$C3#$A9, FLines[2]);
  AssertEquals('gamma', FLines[3]);
  AssertEquals('last', FLines[4]);
end;

procedure TStreamingTests.LineEndings;
begin
  Http.IterLines(TestURL('/bytes/14'), @CollectLine);
  AssertEquals('Final CR produces no extra line', 2, Length(FLines));
  AssertEquals(10, Length(FLines[0]));
  AssertEquals(0, Ord(FLines[0][1]));
  AssertEquals(#11#12, FLines[1]);
  Http.IterLines(TestURL('/deflate?chunked=1'), @CollectLine);
  AssertEquals('{"message":"hello"}', FLines[2]);
end;

procedure TStreamingTests.EmptyAndErrorBodies;
var
  R: TResponse;
begin
  Http.IterContent(TestURL('/bytes/0'), @CollectChunk);
  Http.IterLines(TestURL('/bytes/0'), @CollectLine);
  R := Http.IterLines(TestURL('/gzip?error=1'), @CollectLine);
  AssertEquals(400, R.StatusCode);
  AssertEquals('{"message":"hello"}', R.Text);
  AssertEquals(0, FCount);
  AssertEquals(0, Length(FLines));
end;

procedure TStreamingTests.StopEarly;
var
  R: TResponse;
  S: THttpSession;
  ID: string;
begin
  S.SetBaseURL(TestBaseURL);
  R := S.IterContent('/bytes/4096', @StopChunk, 1);
  AssertTrue(R.OK);
  AssertTrue(R.Stopped);
  ID := R.HeaderValue('X-Fixture-Connection');
  AssertTrue(ID <> '');
  AssertTrue(ID <> S.Get('/health').HeaderValue('X-Fixture-Connection'));
  R := Http.IterLines(TestURL('/stream-lines'), @StopLine);
  AssertTrue(R.Stopped);
  R := S.IterLines('/health', @StopLine);
  AssertTrue('Final line can stop too', R.Stopped);
  AssertFalse(S.Get('/health').Stopped);
end;

procedure TStreamingTests.LiveFeed;
var
  S: THttpSession;
  R: TResponse;
begin
  S.SetTimeout(2000);
  R := S.IterLines(TestURL('/stream-live'), @StopLine);
  AssertTrue(R.Stopped);
  AssertEquals(200, R.StatusCode);
  AssertEquals('1024', R.HeaderValue('Content-Length'));
end;

procedure TStreamingTests.CorruptTail;
begin
  try
    Http.IterLines(TestURL('/gzip?corrupt=1'), @CollectLine);
    Fail('Expected a checksum failure');
  except
    on E: EContentDecodingError do
      AssertEquals('Do not flush an unverified tail', 0, Length(FLines));
  end;
  AssertTrue(Http.IterContent(TestURL('/gzip?binary=1'), @StopChunk).Stopped);
end;

procedure TStreamingTests.SessionReuse;
var
  S: THttpSession;
  R: TResponse;
  ID: string;
begin
  S.SetBaseURL(TestBaseURL);
  ID := S.Get('/health').HeaderValue('X-Fixture-Connection');
  R := S.IterLines('/redirect/2', @CollectLine);
  AssertEquals(2, Length(R.History));
  AssertEquals(TestURL('/health'), R.URL);
  AssertEquals(1, Length(FLines));
  AssertEquals('ok', FLines[0]);
  AssertEquals(ID, R.HeaderValue('X-Fixture-Connection'));
  AssertEquals(ID, S.Get('/health').HeaderValue('X-Fixture-Connection'));
end;

procedure TStreamingTests.CallbackFailure;
var
  S: THttpSession;
begin
  S.SetBaseURL(TestBaseURL);
  S.SetRetry(2, 0);
  try
    S.IterContent('/bytes/10', @FailChunk);
    Fail('Expected callback error');
  except
    on E: ERequestError do AssertTrue(Pos('callback failure', E.Message) > 0);
  end;
  AssertEquals('Callbacks must not be replayed', 1, FCount);
  AssertEquals('ok', S.Get('/health').Text);
end;

procedure TStreamingTests.TruncatedBody;
begin
  try
    Http.IterContent(TestURL('/truncated-bytes/128'), @CollectChunk);
    Fail('Expected short read');
  except
    on E: ENetworkError do AssertEquals('Deliver bytes before EOF only once', 64, FBytes);
  end;
  try
    Http.IterLines(TestURL('/truncated-bytes/16'), @CollectLine);
    Fail('Expected short read');
  except
    on E: ENetworkError do AssertEquals('Do not emit a partial tail', 0, Length(FLines));
  end;
end;

procedure TStreamingTests.InvalidArguments;
begin
  try
    Http.IterContent(TestURL('/health'), @StopChunk, 0);
    Fail('Expected invalid chunk size');
  except
    on E: ERequestError do AssertTrue(Pos('chunk', LowerCase(E.Message)) > 0);
  end;
  try
    Http.IterLines(TestURL('/health'), TLineFunc(nil));
    Fail('Expected missing callback');
  except
    on E: ERequestError do AssertTrue(Pos('callback', LowerCase(E.Message)) > 0);
  end;
  try
    Http.IterLines(TestURL('/health'), @StopLine, -1);
    Fail('Expected invalid line limit');
  except
    on E: ERequestError do AssertTrue(Pos('line', LowerCase(E.Message)) > 0);
  end;
end;

procedure TStreamingTests.LineLimit;
begin
  try
    Http.IterLines(TestURL('/stream-lines'), @CollectLine, 4);
    Fail('Expected line limit');
  except
    on E: ERequestError do AssertTrue(Pos('line', LowerCase(E.Message)) > 0);
  end;
  AssertEquals(0, Length(FLines));
end;

initialization
  RegisterTest(TStreamingTests);
end.
