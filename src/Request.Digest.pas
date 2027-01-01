unit Request.Digest;

{$mode objfpc}{$H+}{$J-}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils;

type
  { RFC 7616 origin authentication. The caller owns the origin boundary and
    loads OpenSSL before requesting an Authorization value. }
  TDigestChallenge = record
    Realm, Nonce, Opaque, Algorithm, HashName: string;
    SessionAlgorithm, QopAuth, Stale: Boolean;
  end;

  PDigestAuth = ^TDigestAuth;
  TDigestAuth = record
  private
    FUser, FPassword: string;
    FChallenge: TDigestChallenge;
    FCount: Cardinal;
  public
    procedure Init(const UserName, Password: string);
    function Enabled: Boolean;
    procedure ForgetChallenge;
    function HasChallenge: Boolean;
    function AcceptChallenge(Headers: TStrings; StaleOnly: Boolean): Boolean;
    function Authorization(const Method, Target: string): string;
  end;

implementation

uses
  ctypes, openssl;

function IsToken(C: Char): Boolean;
begin
  Result := C in ['a'..'z', 'A'..'Z', '0'..'9', '!', '#', '$', '%', '&',
    '''', '*', '+', '-', '.', '^', '_', #96, '|', '~'];
end;

procedure SkipSpace(const S: string; var P: SizeInt);
begin
  while (P <= Length(S)) and (S[P] in [' ', #9]) do Inc(P);
end;

function ReadToken(const S: string; var P: SizeInt): string;
var
  Start: SizeInt;
begin
  Start := P;
  while (P <= Length(S)) and IsToken(S[P]) do Inc(P);
  Result := Copy(S, Start, P - Start);
end;

function ReadValue(const S: string; var P: SizeInt; out Value: string): Boolean;
var
  N: SizeInt;
begin
  if (P > Length(S)) or (S[P] <> '"') then
  begin
    Value := ReadToken(S, P);
    Exit(Value <> '');
  end;
  Inc(P);
  N := 0;
  while P <= Length(S) do
  begin
    if S[P] = '"' then
    begin
      SetLength(Value, N);
      Inc(P);
      Exit(True);
    end;
    if S[P] = '\' then Inc(P);
    if (P > Length(S)) or (S[P] in [#0..#31, #127]) then Exit(False);
    if N = Length(Value) then SetLength(Value, 2 * N + 16);
    Inc(N);
    Value[N] := S[P];
    Inc(P);
  end;
  Result := False;
end;

function ChallengeRank(Params: TStrings; out C: TDigestChallenge): Integer;
var
  Name, Option: string;
begin
  Result := 0;
  C := Default(TDigestChallenge);
  C.Realm := Params.Values['realm'];
  C.Nonce := Params.Values['nonce'];
  if (Params.IndexOfName('realm') < 0) or (C.Nonce = '') or
     SameText(Params.Values['userhash'], 'true') then Exit;
  C.Opaque := Params.Values['opaque'];
  C.Stale := SameText(Params.Values['stale'], 'true');
  if Params.IndexOfName('qop') >= 0 then
  begin
    for Option in Params.Values['qop'].Split([',']) do
      if SameText(Trim(Option), 'auth') then C.QopAuth := True;
    if not C.QopAuth then Exit;
  end;
  if Params.IndexOfName('algorithm') < 0 then
    C.Algorithm := 'MD5'
  else
    C.Algorithm := Params.Values['algorithm'];
  Name := UpperCase(C.Algorithm);
  C.SessionAlgorithm := Name.EndsWith('-SESS');
  if C.SessionAlgorithm then SetLength(Name, Length(Name) - Length('-SESS'));
  case Name of
    'MD5': begin C.HashName := 'MD5'; Result := 1; end;
    'SHA-256': begin C.HashName := 'SHA256'; Result := 2; end;
    'SHA-512-256': begin C.HashName := 'SHA512-256'; Result := 3; end;
  end;
end;

{ A comma can introduce another parameter or a new scheme. Only a token
  followed by '=' continues the current challenge. }
procedure ScanChallenges(const S: string; var Best: TDigestChallenge;
  var BestRank: Integer);
var
  P: SizeInt;
  Scheme, Name, Value: string;
  Params: TStringList;

  procedure Consider;
  var
    Candidate: TDigestChallenge;
    Rank: Integer;
  begin
    if not SameText(Scheme, 'Digest') then Exit;
    Rank := ChallengeRank(Params, Candidate);
    if Rank > BestRank then
    begin
      BestRank := Rank;
      Best := Candidate;
    end;
  end;

begin
  Params := TStringList.Create;
  try
    P := 1;
    Scheme := '';
    while P <= Length(S) do
    begin
      SkipSpace(S, P);
      Name := ReadToken(S, P);
      if Name = '' then Exit;
      SkipSpace(S, P);
      if (P <= Length(S)) and (S[P] = '=') then
      begin
        Inc(P);
        SkipSpace(S, P);
        if not ReadValue(S, P, Value) then Exit;
        // Bound the parameter map even when a server sends many extensions.
        case LowerCase(Name) of
          'realm', 'nonce', 'opaque', 'algorithm', 'qop', 'stale', 'userhash':
            begin
              if Params.IndexOfName(Name) >= 0 then Exit;
              Params.Add(Name + '=' + Value);
            end;
        end;
        SkipSpace(S, P);
        if (P <= Length(S)) and (S[P] <> ',') then Exit;
      end
      else
      begin
        Consider;
        Scheme := Name;
        Params.Clear;
      end;
      if (P <= Length(S)) and (S[P] = ',') then Inc(P);
    end;
    Consider;
  finally
    Params.Free;
  end;
end;

procedure TDigestAuth.Init(const UserName, Password: string);
begin
  FUser := UserName;
  FPassword := Password;
  ForgetChallenge;
end;

function TDigestAuth.Enabled: Boolean;
begin
  Result := FUser <> '';
end;

procedure TDigestAuth.ForgetChallenge;
begin
  FChallenge := Default(TDigestChallenge);
  FCount := 0;
end;

function TDigestAuth.HasChallenge: Boolean;
begin
  Result := FChallenge.Nonce <> '';
end;

function TDigestAuth.AcceptChallenge(Headers: TStrings; StaleOnly: Boolean): Boolean;
var
  I, Rank: Integer;
  Best: TDigestChallenge;
begin
  Rank := 0;
  Best := Default(TDigestChallenge);
  for I := 0 to Headers.Count - 1 do
    if SameText(Trim(Headers.Names[I]), 'WWW-Authenticate') then
      ScanChallenges(Trim(Headers.ValueFromIndex[I]), Best, Rank);
  Result := (Rank > 0) and
    (not StaleOnly or (Best.Stale and (Best.Nonce <> FChallenge.Nonce))) and
    ((Best.Nonce <> FChallenge.Nonce) or (Best.Realm <> FChallenge.Realm));
  if Result then
  begin
    FChallenge := Best;
    FCount := 0;
  end;
end;

function Hex(const Bytes: array of Byte; Count: Integer): string;
begin
  SetLength(Result, Count * 2);
  BinToHex(PChar(@Bytes[0]), PChar(Result), Count);
  Result := LowerCase(Result);
end;

function Hash(const Algorithm, Data: string): string;
var
  Digest: PEVP_MD;
  Context: PEVP_MD_CTX;
  Bytes: array[0..EVP_MAX_MD_SIZE - 1] of Byte;
  Size: cuint;
begin
  Digest := EVP_get_digestbyname(PChar(Algorithm));
  Context := EVP_MD_CTX_new;
  try
    if (Digest = nil) or (Context = nil) or
       (EVP_DigestInit(Context, Digest) <> 1) or
       (EVP_DigestUpdate(Context, PChar(Data), Length(Data)) <> 1) or
       (EVP_DigestFinal(Context, @Bytes[0], @Size) <> 1) then
      raise Exception.Create('OpenSSL could not compute HTTP Digest');
    Result := Hex(Bytes, Size);
  finally
    EVP_MD_CTX_free(Context);
  end;
end;

function Quoted(const S: string): string;
var
  C: Char;
begin
  for C in S do
    if C in [#0..#31, #127] then
      raise Exception.Create('Invalid control character in HTTP Digest field');
  Result := '"' + StringReplace(StringReplace(S, '\', '\\', [rfReplaceAll]),
    '"', '\"', [rfReplaceAll]) + '"';
end;

function TDigestAuth.Authorization(const Method, Target: string): string;
var
  RandomBytes: array[0..15] of Byte;
  CNonce, NC, HA1, HA2, Response, Middle: string;
begin
  with FChallenge do
  begin
    if SessionAlgorithm or QopAuth then
    begin
      if RAND_bytes(@RandomBytes[0], SizeOf(RandomBytes)) <> 1 then
        raise Exception.Create('OpenSSL could not generate a Digest client nonce');
      CNonce := Hex(RandomBytes, Length(RandomBytes));
    end;
    HA1 := Hash(HashName, FUser + ':' + Realm + ':' + FPassword);
    if SessionAlgorithm then HA1 := Hash(HashName, HA1 + ':' + Nonce + ':' + CNonce);
    HA2 := Hash(HashName, UpperCase(Method) + ':' + Target);
    Middle := Nonce;
    if QopAuth then
    begin
      Inc(FCount);
      NC := LowerCase(IntToHex(FCount, 8));
      Middle := Middle + ':' + NC + ':' + CNonce + ':auth';
    end;
    Response := Hash(HashName, HA1 + ':' + Middle + ':' + HA2);
    Result := 'Digest username=' + Quoted(FUser) + ', realm=' + Quoted(Realm) +
      ', nonce=' + Quoted(Nonce) + ', uri=' + Quoted(Target) +
      ', algorithm=' + Algorithm + ', response=' + Quoted(Response);
    if Opaque <> '' then Result := Result + ', opaque=' + Quoted(Opaque);
    if QopAuth then Result := Result + ', qop=auth, nc=' + NC;
    if SessionAlgorithm or QopAuth then Result := Result + ', cnonce=' + Quoted(CNonce);
  end;
end;

end.
