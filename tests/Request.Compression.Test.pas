unit Request.Compression.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Request, Request.Session, Test.Support;

type
  TCompressionTests = class(TTestCase)
  private
    FCalls: Integer;
    FReceived, FTotal: Int64;
    procedure Progress(Received, Total: Int64);
    procedure Cancel(Received, Total: Int64);
  published
    procedure Negotiation;
    procedure GzipJSONAndHeaders;
    procedure WrappedAndRawDeflate;
    procedure SplitAndLayeredBodies;
    procedure ExactWindowBoundary;
    procedure SessionReuse;
    procedure StreamsDecodedBytes;
    procedure DecodesErrorBody;
    procedure RejectsBrokenStreams;
    procedure DownloadPreservesDestination;
    procedure LeavesArchivesAlone;
    procedure DecodingLimits;
  end;

implementation

const
  MessageBody = '{"message":"hello"}';

procedure TCompressionTests.Negotiation;
var
  R: TResponse;
  Session: THttpSession;
begin
  R := Http.Get(TestURL('/get'));
  AssertEquals('gzip, deflate', R.JSON.GetPath('headers.Accept-Encoding').AsString);
  R := Http.Get(TestURL('/get'), [KV('Accept-Encoding', 'identity')]);
  AssertEquals('identity', R.JSON.GetPath('headers.Accept-Encoding').AsString);
  Session.SetBaseURL(TestBaseURL);
  R := Session.Get('/get');
  AssertEquals('gzip, deflate', R.JSON.GetPath('headers.Accept-Encoding').AsString);
  Session.SetHeader('Accept-Encoding', 'identity');
  R := Session.Get('/get', [KV('Accept-Encoding', 'gzip')]);
  AssertEquals('gzip', R.JSON.GetPath('headers.Accept-Encoding').AsString);
  R := Session.Get('/get');
  AssertEquals('identity', R.JSON.GetPath('headers.Accept-Encoding').AsString);
end;

procedure TCompressionTests.GzipJSONAndHeaders;
var
  R: TResponse;
begin
  R := Http.Get(TestURL('/gzip'));
  AssertEquals(MessageBody, R.Text);
  AssertEquals('hello', R.JSON.GetPath('message').AsString);
  AssertEquals('gzip', R.HeaderValue('Content-Encoding'));
  AssertTrue(StrToInt(R.HeaderValue('Content-Length')) > Length(R.Bytes));
  AssertEquals('', Http.Head(TestURL('/gzip')).Text);
  AssertEquals('', Http.Get(TestURL('/gzip?empty=1')).Text);
  AssertEquals(MessageBody, Http.Get(TestURL('/gzip?label=X-GZip')).Text);
end;

procedure TCompressionTests.WrappedAndRawDeflate;
begin
  AssertEquals(MessageBody, Http.Get(TestURL('/deflate')).Text);
  AssertEquals(MessageBody, Http.Get(TestURL('/deflate?raw=1')).Text);
  AssertEquals(MessageBody, Http.Get(TestURL('/deflate?chunked=1')).Text);
end;

procedure TCompressionTests.SplitAndLayeredBodies;
begin
  AssertEquals(MessageBody, Http.Get(TestURL('/gzip?chunked=1&options=1')).Text);
  AssertEquals(MessageBody, Http.Get(TestURL('/gzip?chunked=1&members=1')).Text);
  AssertEquals(MessageBody, Http.Get(TestURL('/gzip?stacked=1')).Text);
end;

procedure TCompressionTests.ExactWindowBoundary;
const
  Paths: array[0..2] of string = ('/deflate?window=1&raw=1',
    '/deflate?window=1&chunked=1', '/gzip?window=1&chunked=1');
var
  Path: string;
  Data: TBytes;
  I: Integer;
begin
  // PasZLib 3.2.2 may repeat the last window when a write ends at the
  // DEFLATE end marker, even for valid input.
  for Path in Paths do
  begin
    Data := Http.Get(TestURL(Path)).Bytes;
    AssertEquals(Path, 32768, Length(Data));
    for I := 0 to High(Data) do
      if Data[I] <> I mod 256 then
        Fail(Path + ' at byte ' + IntToStr(I));
  end;
end;

procedure TCompressionTests.SessionReuse;
var
  Session: THttpSession;
  ID: string;
  R: TResponse;
begin
  Session.SetBaseURL(TestBaseURL);
  ID := Session.Get('/health').HeaderValue('X-Fixture-Connection');
  R := Session.Get('/redirect-to?url=/gzip');
  AssertEquals(MessageBody, R.Text);
  AssertEquals(ID, R.HeaderValue('X-Fixture-Connection'));
  R := Session.Get('/deflate');
  AssertEquals(MessageBody, R.Text);
  AssertEquals('Pooling uses wire length', ID, R.HeaderValue('X-Fixture-Connection'));
  AssertEquals('ok', Session.Get('/health').Text);
end;

procedure TCompressionTests.Progress(Received, Total: Int64);
begin
  Inc(FCalls);
  FReceived := Received;
  FTotal := Total;
end;

procedure TCompressionTests.StreamsDecodedBytes;
var
  Target: TMemoryStream;
  Session: THttpSession;
  R: TResponse;
  I: Integer;
begin
  Target := TMemoryStream.Create;
  try
    Target.WriteByte(42);
    R := Session.GetToStream(TestURL('/gzip?binary=1'), Target, @Progress);
    AssertEquals('', R.Text);
    AssertEquals(262145, Target.Size);
    AssertTrue('Incremental progress', FCalls > 1);
    AssertEquals(262144, FReceived);
    AssertEquals(-1, FTotal);
    AssertEquals(42, PByte(Target.Memory)[0]);
    for I := 1 to Target.Size - 1 do
      if PByte(Target.Memory)[I] <> Byte((I - 1) mod 256) then
        Fail('Incorrect byte at ' + IntToStr(I));
  finally
    Target.Free;
  end;
end;

procedure TCompressionTests.DecodesErrorBody;
var
  Target: TMemoryStream;
  Attempt: TRequestResult;
begin
  Target := TMemoryStream.Create;
  try
    Attempt := Http.TryGetToStream(TestURL('/deflate?error=1'), Target);
    AssertTrue(Attempt.Success);
    AssertEquals(400, Attempt.Response.StatusCode);
    AssertEquals(MessageBody, Attempt.Response.Text);
    AssertEquals(0, Target.Size);
  finally
    Target.Free;
  end;
end;

procedure TCompressionTests.RejectsBrokenStreams;
const
  Paths: array[0..5] of string = ('/gzip?bad=1', '/gzip?truncated=1',
    '/gzip?corrupt=1', '/deflate?bad=1', '/deflate?corrupt=1', '/deflate?truncated=1');
var
  Path: string;
  Attempt: TRequestResult;
begin
  for Path in Paths do
  begin
    Attempt := Http.TryGet(TestURL(Path));
    AssertFalse(Path, Attempt.Success);
    AssertTrue(Attempt.Error, Pos('decod', LowerCase(Attempt.Error)) > 0);
    AssertEquals(0, Attempt.Response.StatusCode);
  end;
end;

procedure TCompressionTests.Cancel(Received, Total: Int64);
begin
  raise ERequestError.Create('Cancelled by progress callback');
end;

procedure TCompressionTests.DownloadPreservesDestination;
var
  Path: string;
  Data: TStringList;
begin
  Path := GetTempFileName(GetTempDir, 'rfp');
  Data := TStringList.Create;
  try
    Http.Download(TestURL('/deflate'), Path);
    AssertFalse(Http.TryDownload(TestURL('/gzip?corrupt=1'), Path).Success);
    AssertFalse(HasPartialDownload(Path));
    AssertFalse(Http.TryDownload(TestURL('/gzip?binary=1'), Path, @Cancel).Success);
    AssertFalse(HasPartialDownload(Path));
    Data.LoadFromFile(Path);
    AssertEquals(MessageBody, Data[0]);
  finally
    Data.Free;
    DeleteFile(Path);
  end;
end;

procedure TCompressionTests.LeavesArchivesAlone;
var
  Data: TBytes;
begin
  Data := Http.Get(TestURL('/gzip?archive=1')).Bytes;
  AssertEquals($1f, Data[0]);
  AssertEquals($8b, Data[1]);
  Data := Http.Get(TestURL('/gzip?label=unknown')).Bytes;
  AssertEquals($1f, Data[0]);
  AssertEquals($8b, Data[1]);
end;

procedure TCompressionTests.DecodingLimits;
var
  Attempt: TRequestResult;
begin
  Attempt := Http.TryGet(TestURL('/gzip?label=deep'));
  AssertFalse(Attempt.Success);
  AssertTrue(Attempt.Error, Pos('too many content encodings', Attempt.Error) > 0);
  try
    Http.Get(TestURL('/gzip?oversize=1'));
    Fail('Expected a buffered size limit');
  except
    on E: EContentDecodingError do
      AssertTrue(E.Message, Pos('64 MiB', E.Message) > 0);
  end;
end;

initialization
  RegisterTest(TCompressionTests);
end.
