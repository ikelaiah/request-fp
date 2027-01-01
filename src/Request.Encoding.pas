unit Request.Encoding;

{$mode objfpc}{$H+}{$J-}

interface

{ Internal helpers for the text view of a response. An empty encoding
  means the body should pass through unchanged. }
function NormalizeEncoding(const Name: string): string;
function DetectEncoding(const Body, ContentType: string; out ValidatedText: string): string;
function DecodeText(const Body, Encoding: string): string;

implementation

uses
  Classes, SysUtils, StrUtils, charset, cpall;

const
  Replacement = $FFFD;

function SingleByteMap(const Name: string): PUnicodeMap;
begin
  case Name of
    'us-ascii': Exit(GetMap('ISO646-US'));
    'koi8-r', 'koi8-u': Exit(GetMap(Name));
  end;
  if StartsStr('windows-125', Name) and (Length(Name) = 12) then
    Exit(GetMap('cp' + Copy(Name, 9, 4)));
  if StartsStr('iso-8859-', Name) then
    Exit(GetMap(Copy(Name, 5, MaxInt)));
  Result := nil;
end;

function NormalizeEncoding(const Name: string): string;
begin
  Result := LowerCase(StringReplace(Trim(Name), '_', '-', [rfReplaceAll]));
  case Result of
    'utf8', 'utf-8': Exit('utf-8');
    'utf16', 'utf-16': Exit('utf-16');
    'utf16le', 'utf-16le': Exit('utf-16le');
    'utf16be', 'utf-16be': Exit('utf-16be');
    'utf32', 'utf-32': Exit('utf-32');
    'utf32le', 'utf-32le': Exit('utf-32le');
    'utf32be', 'utf-32be': Exit('utf-32be');
    'ascii', 'us-ascii': Exit('us-ascii');
    'latin1', 'latin-1': Exit('iso-8859-1');
  end;
  if StartsStr('cp125', Result) then
    Result := 'windows-' + Copy(Result, 3, MaxInt)
  else if StartsStr('iso8859-', Result) then
    Insert('-', Result, 4);
  if SingleByteMap(Result) = nil then Result := '';
end;

function HeaderEncoding(const ContentType: string): string;
var
  Parts: TStringList;
  I: Integer;
  Value: string;
begin
  Result := '';
  if Pos(';', ContentType) = 0 then Exit;
  Parts := TStringList.Create;
  try
    // A quoted parameter may itself contain semicolons.
    ExtractStrings([';'], [' ', #9], PChar(ContentType), Parts);
    for I := 1 to Parts.Count - 1 do
      if SameText(Trim(Parts.Names[I]), 'charset') then
      begin
        Value := Trim(Parts.ValueFromIndex[I]);
        if (Length(Value) >= 2) and (Value[1] in ['"', '''']) and
           (Value[Length(Value)] = Value[1]) then
          Value := Copy(Value, 2, Length(Value) - 2);
        Exit(NormalizeEncoding(Value));
      end;
  finally
    Parts.Free;
  end;
end;

function ByteOrderMark(const Body: string; out Size: Integer): string;

  // String comparison can transcode the signature to the system code page.
  function Matches(const Bytes: array of Byte): Boolean;
  begin
    Result := (Length(Body) >= Length(Bytes)) and
      CompareMem(@Body[1], @Bytes[0], Length(Bytes));
  end;

begin
  Size := 0;
  if (Body = '') or not (Body[1] in [#0, #$EF, #$FE, #$FF]) then Exit('');
  // UTF-32LE shares its first two bytes with UTF-16LE.
  Size := 4;
  if Matches([$FF, $FE, 0, 0]) then Exit('utf-32le');
  if Matches([0, 0, $FE, $FF]) then Exit('utf-32be');
  Size := 3;
  if Matches([$EF, $BB, $BF]) then Exit('utf-8');
  Size := 2;
  if Matches([$FF, $FE]) then Exit('utf-16le');
  if Matches([$FE, $FF]) then Exit('utf-16be');
  Size := 0;
  Result := '';
end;

{ Return the first invalid sequence and the number of bytes to replace.
  Utf8CodePointLen checks continuation bytes. Also reject overlong forms,
  surrogate code points and values above U+10FFFF. }
function FindInvalidUTF8(const S: string; I: SizeInt; out Count: SizeInt): SizeInt;
var
  N: SizeInt;
begin
  while I <= Length(S) do
  begin
    if S[I] < #$80 then
    begin
      Inc(I);
      Continue;
    end;
    Count := 1;
    if not (S[I] in [#$C2..#$F4]) then Exit(I);
    if I < Length(S) then
      case S[I] of
        #$E0: if S[I+1] < #$A0 then Exit(I);
        #$ED: if S[I+1] >= #$A0 then Exit(I);
        #$F0: if S[I+1] < #$90 then Exit(I);
        #$F4: if S[I+1] >= #$90 then Exit(I);
      end;
    N := Utf8CodePointLen(@S[I], Length(S) - I + 1, False);
    if N <= 0 then
    begin
      if N = 0 then Count := Length(S) - I + 1 else Count := -N;
      Exit(I);
    end;
    Inc(I, N);
  end;
  Result := 0;
end;

function JSONEncoding(const Body: string): string;
begin
  // JSON starts with an ASCII token or whitespace. Its zero bytes reveal
  // the width and byte order when a sender omitted both charset and BOM.
  if Length(Body) >= 4 then
  begin
    if Copy(Body, 1, 3) = #0#0#0 then Exit('utf-32be');
    if Copy(Body, 2, 3) = #0#0#0 then Exit('utf-32le');
  end;
  if Length(Body) >= 2 then
  begin
    if Body[1] = #0 then Exit('utf-16be');
    if Body[2] = #0 then Exit('utf-16le');
  end;
  Result := 'utf-8';
end;

function AsUTF8(Bytes: RawByteString): string;
begin
  // Tag the bytes without converting through the system code page.
  SetCodePage(Bytes, CP_UTF8, False);
  Result := string(Bytes);
end;

function DetectEncoding(const Body, ContentType: string; out ValidatedText: string): string;
var
  MediaType, Mark: string;
  Size: Integer;
  Count: SizeInt;
begin
  ValidatedText := '';
  MediaType := LowerCase(Trim(ExtractWord(1, ContentType, [';'])));
  Result := HeaderEncoding(ContentType);
  if (Result = '') and (MediaType = 'application/octet-stream') then Exit;
  Mark := ByteOrderMark(Body, Size);
  if Mark <> '' then Exit(Mark);
  if Result <> '' then Exit;
  if (MediaType = 'application/json') or EndsStr('+json', MediaType) then
    Exit(JSONEncoding(Body));
  if FindInvalidUTF8(Body, 1, Count) = 0 then
  begin
    // Reuse this scan when Text is read.
    ValidatedText := AsUTF8(Body);
    Result := 'utf-8';
  end
  else if (MediaType = '') or StartsStr('text/', MediaType) then
    Result := 'windows-1252';
end;

function RepairUTF8(const S: string): string;
const
  Marker: array[0..2] of Byte = ($EF, $BF, $BD);
var
  I, Bad, Count: SizeInt;
  Buffer: TMemoryStream;
begin
  Bad := FindInvalidUTF8(S, 1, Count);
  if Bad = 0 then Exit(S);
  Buffer := TMemoryStream.Create;
  try
    I := 1;
    repeat
      if Bad > I then Buffer.WriteBuffer(S[I], Bad - I);
      Buffer.WriteBuffer(Marker, SizeOf(Marker));
      I := Bad + Count;
      Bad := FindInvalidUTF8(S, I, Count);
    until Bad = 0;
    if I <= Length(S) then Buffer.WriteBuffer(S[I], Length(S) - I + 1);
    SetString(Result, PChar(Buffer.Memory), Buffer.Size);
  finally
    Buffer.Free;
  end;
end;

function DecodeSingleByte(const Body: string; Map: PUnicodeMap): UnicodeString;
var
  I: SizeInt;
  B: Byte;
begin
  SetLength(Result, Length(Body));
  for I := 1 to Length(Body) do
  begin
    B := Ord(Body[I]);
    if (B > Map^.LastChar) or (Map^.Map[B].Flag <> umf_noinfo) then
      Result[I] := WideChar(Replacement)
    else
      Result[I] := WideChar(Map^.Map[B].Unicode);
  end;
end;

function ReadWord(const Body: string; I: SizeInt; LittleEndian: Boolean): Word;
begin
  Move(Body[I], Result, 2);
  if LittleEndian then Result := LEtoN(Result) else Result := BEtoN(Result);
end;

function DecodeUTF16(const Body: string; I: SizeInt; LittleEndian: Boolean): UnicodeString;
var
  Code, Next: Word;
  N: SizeInt;
begin
  SetLength(Result, (Length(Body) - I + 1) div 2 + 1);
  N := 0;
  while I < Length(Body) do
  begin
    Code := ReadWord(Body, I, LittleEndian);
    Inc(I, 2);
    if (Code >= $D800) and (Code <= $DBFF) then
    begin
      // A high surrogate and a truncated second unit form one error.
      if I = Length(Body) then Break;
      Next := 0;
      if I < Length(Body) then Next := ReadWord(Body, I, LittleEndian);
      if (Next >= $DC00) and (Next <= $DFFF) then
      begin
        Inc(N);
        Result[N] := WideChar(Code);
        Code := Next;
        Inc(I, 2);
      end
      else
        Code := Replacement;
    end
    else if (Code >= $DC00) and (Code <= $DFFF) then
      Code := Replacement;
    Inc(N);
    Result[N] := WideChar(Code);
  end;
  if I <= Length(Body) then
  begin
    Inc(N);
    Result[N] := WideChar(Replacement);
  end;
  SetLength(Result, N);
end;

function DecodeUTF32(const Body: string; I: SizeInt; LittleEndian: Boolean): UnicodeString;
var
  Code: Cardinal;
  N: SizeInt;
begin
  // At most two UTF-16 code units per scalar plus a partial tail.
  SetLength(Result, (Length(Body) - I + 1) div 2 + 1);
  N := 0;
  while I <= Length(Body) do
  begin
    Code := Replacement;
    if Length(Body) - I + 1 >= 4 then
    begin
      Move(Body[I], Code, 4);
      if LittleEndian then Code := LEtoN(Code) else Code := BEtoN(Code);
    end;
    Inc(I, 4);
    if (Code > $10FFFF) or ((Code >= $D800) and (Code <= $DFFF)) then
      Code := Replacement;
    if Code >= $10000 then
    begin
      Dec(Code, $10000);
      Inc(N);
      Result[N] := WideChar($D800 + (Code shr 10));
      Code := $DC00 + (Code and $3FF);
    end;
    Inc(N);
    Result[N] := WideChar(Code);
  end;
  SetLength(Result, N);
end;

function DecodeText(const Body, Encoding: string): string;
var
  Name, Mark: string;
  Size: Integer;
  Raw: RawByteString;
begin
  if Encoding = '' then Exit(Body);
  Name := Encoding;
  Mark := ByteOrderMark(Body, Size);
  if (Name = 'utf-16') or (Name = 'utf-32') then
  begin
    if StartsStr(Name, Mark) then Name := Mark else Name := Name + 'le';
  end;
  if Name <> Mark then Size := 0;
  if Name = 'utf-8' then
  begin
    if Size = 0 then Raw := RepairUTF8(Body)
    else Raw := RepairUTF8(Copy(Body, Size + 1, MaxInt));
  end
  else if StartsStr('utf-16', Name) then
    Raw := UTF8Encode(DecodeUTF16(Body, Size + 1, EndsStr('le', Name)))
  else if StartsStr('utf-32', Name) then
    Raw := UTF8Encode(DecodeUTF32(Body, Size + 1, EndsStr('le', Name)))
  else
    Raw := UTF8Encode(DecodeSingleByte(Body, SingleByteMap(Name)));
  Result := AsUTF8(Raw);
end;

end.
