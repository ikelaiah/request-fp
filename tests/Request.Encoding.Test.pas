unit Request.Encoding.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, Request, Request.Session,
  Test.Support;

type
  TEncodingTests = class(TTestCase)
  published
    procedure TextAndBytes;
    procedure CompressedSessionJSON;
    procedure UnicodeJSONKeysAndEscapes;
    procedure UnicodeSignatures;
    procedure CharsetParameters;
    procedure AutomaticFallback;
    procedure OverrideAndCopy;
    procedure InvalidSequences;
    procedure WideJSON;
    procedure UnlabelledJSON;
    procedure BinaryBody;
    procedure UnknownContentCoding;
  end;

implementation

const
  Cafe = 'caf'#$C3#$A9;
  Smile = #$F0#$9F#$98#$80;

// Compare octets directly. String equality can transcode the expected
// literals when the system code page differs from UTF-8.
procedure AssertBytes(const Expected, Actual: RawByteString);
var
  I: SizeInt;
begin
  TAssert.AssertEquals('Byte count', Length(Expected), Length(Actual));
  for I := 1 to Length(Expected) do
    TAssert.AssertEquals('Byte ' + IntToStr(I), Ord(Expected[I]), Ord(Actual[I]));
end;

procedure TEncodingTests.TextAndBytes;
var
  R: TResponse;
  Data: TBytes;
  Stream: TMemoryStream;
begin
  R := Http.Get(TestURL('/latin1'));
  AssertEquals('iso-8859-1', R.Encoding);
  AssertBytes(Cafe, R.Text);
  AssertEquals(CP_UTF8, StringCodePage(R.Text));
  AssertEquals('Already decoded text must be percent-encoded once',
    'name=caf%C3%A9', EncodeFormFields([KV('name', R.Text)]));
  Data := R.Bytes;
  AssertEquals(4, Length(Data));
  AssertEquals($E9, Data[3]);
  Stream := TMemoryStream.Create;
  try
    R.SaveToStream(Stream);
    AssertEquals(4, Stream.Size);
    AssertTrue(CompareMem(Stream.Memory, @Data[0], 4));
    Stream.Clear;
    R := Http.GetToStream(TestURL('/latin1'), Stream);
    AssertEquals('', R.Text);
    AssertEquals(4, Stream.Size);
    AssertTrue(CompareMem(Stream.Memory, @Data[0], 4));
  finally
    Stream.Free;
  end;
end;

procedure TEncodingTests.CompressedSessionJSON;
var
  Session: THttpSession;
  R: TResponse;
  Value: TJSONData;
begin
  Session.SetBaseURL(TestBaseURL);
  R := Session.Get('/gzip?latin1=1&error=1');
  AssertEquals(400, R.StatusCode);
  AssertTrue(R.TryJSON(Value));
  AssertBytes(Cafe, Value.FindPath('message').AsString);
  AssertBytes('{"message":"' + Cafe + '"}', R.Text);
  AssertEquals('ok', Session.Get('/health').Text);
end;

procedure TEncodingTests.UnicodeJSONKeysAndEscapes;
var
  R: TResponse;
begin
  R.SetContent('{"caf'#$C3#$A9'":"\uD83D\uDE00","accent":"\u00e9"}');
  AssertBytes(Cafe, TJSONObject(R.JSON).Names[0]);
  AssertBytes(Smile, R.JSON.Items[0].AsString);
  AssertBytes(#$C3#$A9, R.JSON.Items[1].AsString);
  R.SetContent('["\u4e2d\u6587","\\u00e9","\u0022"]');
  AssertBytes(#$E4#$B8#$AD#$E6#$96#$87, R.JSON.Items[0].AsString);
  AssertBytes('\u00e9', R.JSON.Items[1].AsString);
  AssertBytes('"', R.JSON.Items[2].AsString);
end;

procedure TEncodingTests.UnicodeSignatures;
var
  R: TResponse;
begin
  R.SetContent(#$EF#$BB#$BF + Cafe);
  AssertBytes(Cafe, R.Text);
  R.SetContent(#$FF#$FE#$3D#$D8#$00#$DE);
  AssertBytes(Smile, R.Text);
  R.SetContent(#$FE#$FF#$D8#$3D#$DE#$00);
  AssertBytes(Smile, R.Text);
  R.SetContent(#$FF#$FE#0#0#0#$F6#1#0);
  AssertBytes(Smile, R.Text);
  R.SetContent(#0#0#$FE#$FF#0#1#$F6#0);
  AssertBytes(Smile, R.Text);
end;

procedure TEncodingTests.CharsetParameters;
var
  R: TResponse;
begin
  R.SetContent(#$80);
  R.SetHeadersText('content-type: text/plain; note="a; charset=ascii"; ChArSeT = "Cp1252"; x=1');
  AssertEquals('windows-1252', R.Encoding);
  AssertBytes(#$E2#$82#$AC, R.Text);
  R.SetHeadersText('Content-Type: text/plain; charset=latin1');
  AssertBytes(#$C2#$80, R.Text);
  R.SetHeadersText('Content-Type: text/plain; charset=windows-1251');
  R.SetContent(#$DF);
  AssertBytes(#$D0#$AF, R.Text);
end;

procedure TEncodingTests.AutomaticFallback;
var
  R: TResponse;
begin
  AssertEquals('', R.Text);
  R.SetContent(Cafe + Smile);
  AssertEquals('utf-8', R.Encoding);
  AssertBytes(Cafe + Smile, R.Text);
  R.SetHeadersText('Content-Type: text/plain; charset=not-a-charset');
  AssertBytes(Cafe + Smile, R.Text);
  R.SetContent('caf'#$E9);
  AssertEquals('windows-1252', R.Encoding);
  AssertBytes(Cafe, R.Text);
  R.SetHeadersText('Content-Type: text/plain; charset=latin1');
  R.SetContent(#$EF#$BB#$BF + Cafe);
  AssertEquals('utf-8', R.Encoding);
  AssertBytes(Cafe, R.Text);
end;

procedure TEncodingTests.OverrideAndCopy;
var
  R, Other: TResponse;
begin
  R.SetHeadersText('Content-Type: application/json; charset=iso-8859-1');
  R.SetContent('"'#$80'"');
  AssertBytes(#$C2#$80, R.JSON.AsString);
  R.Encoding := 'CP1252';
  AssertBytes(#$E2#$82#$AC, R.JSON.AsString);
  Other := R;
  R.Encoding := '';
  AssertBytes(#$C2#$80, R.JSON.AsString);
  AssertEquals('windows-1252', Other.Encoding);
  AssertBytes(#$E2#$82#$AC, Other.JSON.AsString);
  try
    Other.Encoding := 'unknown';
    Fail('Expected an unsupported override to be rejected');
  except
    on E: ERequestError do
      AssertEquals('windows-1252', Other.Encoding);
  end;
  Other.SetHeadersText('Content-Type: application/json; charset=latin1');
  AssertBytes(#$C2#$80, Other.JSON.AsString);
end;

procedure TEncodingTests.InvalidSequences;
const
  Replacement = #$EF#$BF#$BD;
var
  R: TResponse;
begin
  R.SetHeadersText('Content-Type: application/problem+json');
  R.SetContent('"a'#$FF'b"');
  AssertEquals('utf-8', R.Encoding);
  AssertBytes('"a' + Replacement + 'b"', R.Text);
  R.SetContent(#$E2#$82);
  AssertBytes(Replacement, R.Text);
  R.SetContent(#$ED#$A0#$80);
  AssertBytes(Replacement + Replacement + Replacement, R.Text);
  R.SetContent(#$FE#$FF#$D8#0#0'A'#1);
  AssertBytes(Replacement + 'A' + Replacement, R.Text);
  R.SetContent(#$FE#$FF#$D8#0#1);
  AssertBytes(Replacement, R.Text);
  R.SetContent(#$FF#$FE#0#0#0#0#$11#0);
  AssertBytes(Replacement, R.Text);
  R.SetContent('a'#$80'b');
  R.Encoding := 'ASCII';
  AssertBytes('a' + Replacement + 'b', R.Text);
end;

procedure TEncodingTests.WideJSON;
var
  R: TResponse;
begin
  R.SetHeadersText('Content-Type: application/json; charset=UTF-16BE');
  R.SetContent(#0'"'#0#$E9#0'"');
  AssertEquals('utf-16be', R.Encoding);
  AssertBytes(#$C3#$A9, R.JSON.AsString);
  R.SetContent(#$FF#$FE'"'#0'A'#0'"'#0);
  AssertEquals('utf-16le', R.Encoding);
  AssertEquals('A', R.JSON.AsString);
  R.SetContent(#$EF#$BB#$BF);
  AssertEquals('', R.Text);
  AssertTrue(R.JSON = nil);
end;

procedure TEncodingTests.UnlabelledJSON;
var
  R: TResponse;
begin
  R.SetHeadersText('Content-Type: application/json');
  R.SetContent('['#0'1'#0']'#0);
  AssertEquals('utf-16le', R.Encoding);
  AssertEquals(1, R.JSON.Items[0].AsInteger);
  R.SetContent(#0'['#0'2'#0']');
  AssertEquals('utf-16be', R.Encoding);
  AssertEquals(2, R.JSON.Items[0].AsInteger);
  R.SetContent('3'#0#0#0);
  AssertEquals('utf-32le', R.Encoding);
  AssertEquals(3, R.JSON.AsInteger);
  R.SetContent(#0#0#0'4');
  AssertEquals('utf-32be', R.Encoding);
  AssertEquals(4, R.JSON.AsInteger);
end;

procedure TEncodingTests.BinaryBody;
var
  R: TResponse;
begin
  R.SetHeadersText('Content-Type: application/octet-stream');
  R.SetContent(#$FF#$FE#0#0);
  AssertEquals('', R.Encoding);
  AssertBytes(#$FF#$FE#0#0, R.Text);
  AssertEquals(4, Length(R.Bytes));
end;

procedure TEncodingTests.UnknownContentCoding;
var
  R: TResponse;
  Data: TBytes;
  Body: string;
begin
  R := Http.Get(TestURL('/gzip?latin1=1&label=unknown'));
  Data := R.Bytes;
  AssertEquals('', R.Encoding);
  Body := R.Text;
  AssertEquals(Length(Data), Length(Body));
  AssertTrue(CompareMem(@Body[1], @Data[0], Length(Data)));
end;

initialization
  RegisterTest(TEncodingTests);
end.
