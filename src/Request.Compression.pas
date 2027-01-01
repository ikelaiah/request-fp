unit Request.Compression;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, PasZLib;

type
  EDecodeError = class(Exception);
  TWriteBody = procedure(const Buffer; Count: LongInt) of object;

  { Each layer consumes one content coding. Output goes directly to the
    next layer or to the response sink, never to a temporary archive. }
  TContentDecoder = class
  private type
    TState = (DeflatePrefix, GzipHeader, ExtraLength, ExtraData, FileName,
      Comment, HeaderCRC, Payload, GzipTrailer, Complete);
  private
    FNext: TContentDecoder;
    FWrite: TWriteBody;
    FGzip: Boolean;
    FState: TState;
    FZ: TZStream;
    FOutput: array[0..32767] of Byte;
    FField: array[0..9] of Byte;
    FUsed, FRemaining: Integer;
    FFlags: Byte;
    FCRC: Cardinal;
    procedure StartInflater(Raw: Boolean);
    function InflateStep(Data: PByte; InputSize, OutputSize: Cardinal): Boolean;
    procedure InflateBytes(var Data: PByte; var Count: LongInt);
    procedure NextGzipField;
    procedure ReadField(B: Byte);
    procedure Fail(const Detail: string);
  public
    { Returns nil for an identity response or an unsupported coding chain. }
    class function ForHeaders(Headers: TStrings; Output: TWriteBody): TContentDecoder; static; overload;
    class function ForHeaders(Headers: TStrings; Output: TWriteBody;
      out Unsupported: Boolean): TContentDecoder; static; overload;
    destructor Destroy; override;
    procedure Write(const Buffer; Count: LongInt);
    procedure Finish;
  end;

implementation

class function TContentDecoder.ForHeaders(Headers: TStrings;
  Output: TWriteBody): TContentDecoder;
var
  Unsupported: Boolean;
begin
  Result := ForHeaders(Headers, Output, Unsupported);
end;

class function TContentDecoder.ForHeaders(Headers: TStrings;
  Output: TWriteBody; out Unsupported: Boolean): TContentDecoder;
const
  MaxLayers = 5;
var
  I, Layers: Integer;
  Token, Coding: string;
  Decoder: TContentDecoder;
begin
  Result := nil;
  Unsupported := False;
  Layers := 0;
  try
    // Prepend in header order so the last encoding is removed first.
    for I := 0 to Headers.Count - 1 do
      if SameText(Headers.Names[I], 'Content-Encoding') then
        for Token in Headers.ValueFromIndex[I].Split([',']) do
        begin
          Coding := LowerCase(Trim(Token));
          if (Coding = 'identity') or (Coding = '') then
            Continue;
          if (Coding <> 'gzip') and (Coding <> 'x-gzip') and (Coding <> 'deflate') then
          begin
            // Preserve the entire original representation for other codecs.
            Unsupported := True;
            FreeAndNil(Result);
            Exit;
          end;
          Inc(Layers);
          if Layers > MaxLayers then
            raise EDecodeError.Create('too many content encodings');
          Decoder := TContentDecoder.Create;
          Decoder.FNext := Result;
          Decoder.FWrite := Output;
          Decoder.FGzip := Coding <> 'deflate';
          if Decoder.FGzip then
            Decoder.FState := GzipHeader
          else
            Decoder.FState := DeflatePrefix;
          Result := Decoder;
        end;
  except
    Result.Free;
    raise;
  end;
end;

destructor TContentDecoder.Destroy;
begin
  if FZ.state <> nil then
    InflateEnd(FZ);
  FNext.Free;
  inherited Destroy;
end;

procedure TContentDecoder.Fail(const Detail: string);
begin
  if FGzip then
    raise EDecodeError.Create('gzip: ' + Detail)
  else
    raise EDecodeError.Create('deflate: ' + Detail);
end;

procedure TContentDecoder.StartInflater(Raw: Boolean);
const
  WindowBits = 15;
var
  Bits: Integer;
begin
  Bits := WindowBits;
  if Raw then
    Bits := -Bits;
  if InflateInit2(FZ, Bits) <> Z_OK then
    Fail('cannot initialize decompression');
  FState := Payload;
  FCRC := 0;
end;

function TContentDecoder.InflateStep(Data: PByte; InputSize, OutputSize: Cardinal): Boolean;
var
  Code: Integer;
begin
  FZ.next_in := Data;
  FZ.avail_in := InputSize;
  FZ.next_out := @FOutput[0];
  FZ.avail_out := OutputSize;
  Code := Inflate(FZ, Z_NO_FLUSH);
  if (Code <> Z_OK) and (Code <> Z_STREAM_END) and (Code <> Z_BUF_ERROR) then
    Fail('invalid compressed data');
  Result := Code = Z_STREAM_END;
end;

procedure TContentDecoder.InflateBytes(var Data: PByte; var Count: LongInt);
var
  Ended: Boolean;
  Produced: Integer;
begin
  // PasZLib 3.2.2 can flush its final 32 KiB window twice if it sees
  // end-of-block exactly at an input boundary. Feed and drain separately
  // so the write position cannot wrap during the end-of-block check.
  Ended := InflateStep(Data, Count, 0);
  Data := FZ.next_in;
  Count := FZ.avail_in;
  while not Ended do
  begin
    Ended := InflateStep(Data, 0, SizeOf(FOutput));
    Produced := SizeOf(FOutput) - FZ.avail_out;
    if Produced > 0 then
    begin
      if FGzip then
        FCRC := CRC32(FCRC, PChar(@FOutput[0]), Produced);
      if Assigned(FNext) then
        FNext.Write(FOutput, Produced)
      else
        FWrite(FOutput, Produced);
    end
    else if (Count > 0) and not Ended then
      Fail('invalid compressed data');
    if (Count > 0) or (FZ.avail_out > 0) then
      Break;
  end;
  if Ended then
  begin
    if FGzip then
      FState := GzipTrailer
    else
      FState := Complete;
  end;
end;

{ PasZLib provides raw DEFLATE and zlib streams. Parse the RFC 1952
  wrapper incrementally so even a long optional filename uses fixed space. }
procedure TContentDecoder.NextGzipField;
const
  ExtraFlag = 4;
  NameFlag = 8;
  CommentFlag = 16;
  CRCFlag = 2;
begin
  FUsed := 0;
  if FFlags and ExtraFlag <> 0 then
  begin
    FFlags := FFlags and not ExtraFlag;
    FState := ExtraLength;
  end
  else if FFlags and NameFlag <> 0 then
  begin
    FFlags := FFlags and not NameFlag;
    FState := FileName;
  end
  else if FFlags and CommentFlag <> 0 then
  begin
    FFlags := FFlags and not CommentFlag;
    FState := Comment;
  end
  else if FFlags and CRCFlag <> 0 then
  begin
    FFlags := FFlags and not CRCFlag;
    FState := HeaderCRC;
  end
  else
    StartInflater(True);
end;

procedure TContentDecoder.ReadField(B: Byte);
var
  Prefix: PByte;
  Count: LongInt;
  Wrapped: Boolean;
begin
  if FState in [GzipHeader, ExtraLength, ExtraData, FileName, Comment] then
    FCRC := CRC32(FCRC, PChar(@B), 1);
  if FState = ExtraData then
  begin
    Dec(FRemaining);
    if FRemaining = 0 then
      NextGzipField;
    Exit;
  end;
  if FState in [FileName, Comment] then
  begin
    if B = 0 then
      NextGzipField;
    Exit;
  end;

  FField[FUsed] := B;
  Inc(FUsed);
  case FState of
    DeflatePrefix:
      if FUsed = 2 then
      begin
        // RFC 1950 CMF and FCHECK distinguish zlib from legacy raw DEFLATE.
        Wrapped := (FField[0] and $0F = Z_DEFLATED) and (FField[0] <= $78)
          and ((FField[0] * 256 + B) mod 31 = 0);
        StartInflater(not Wrapped);
        Prefix := @FField[0];
        Count := FUsed;
        InflateBytes(Prefix, Count);
        FUsed := 0;
      end;
    GzipHeader:
      if FUsed = 10 then
      begin
        if (FField[0] <> $1F) or (FField[1] <> $8B) or
          (FField[2] <> Z_DEFLATED) or (FField[3] and $E0 <> 0) then
          Fail('invalid header');
        FFlags := FField[3];
        NextGzipField;
      end;
    ExtraLength:
      if FUsed = 2 then
      begin
        FRemaining := LEtoN(PWord(@FField[0])^);
        if FRemaining = 0 then
          NextGzipField
        else
          FState := ExtraData;
      end;
    HeaderCRC:
      if FUsed = 2 then
      begin
        if LEtoN(PWord(@FField[0])^) <> (FCRC and $FFFF) then
          Fail('header checksum mismatch');
        NextGzipField;
      end;
    GzipTrailer:
      if FUsed = 8 then
      begin
        if LEtoN(PCardinal(@FField[0])^) <> FCRC then
          Fail('checksum mismatch');
        if LEtoN(PCardinal(@FField[4])^) <> (FZ.total_out and $FFFFFFFF) then
          Fail('size mismatch');
        InflateEnd(FZ);
        FUsed := 0;
        FCRC := 0;
        FState := Complete;
      end;
  end;
end;

procedure TContentDecoder.Write(const Buffer; Count: LongInt);
var
  Data: PByte;
begin
  Data := @Buffer;
  while Count > 0 do
  begin
    if FState = Complete then
    begin
      if not FGzip then
        Fail('unexpected bytes after end of stream');
      FState := GzipHeader; // concatenated gzip member
    end;
    if FState = Payload then
      InflateBytes(Data, Count)
    else
    begin
      ReadField(Data^);
      Inc(Data);
      Dec(Count);
    end;
  end;
end;

procedure TContentDecoder.Finish;
begin
  if FState <> Complete then
    Fail('incomplete compressed data');
  if Assigned(FNext) then
    FNext.Finish;
end;

end.
