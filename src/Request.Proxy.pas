unit Request.Proxy;

{$mode objfpc}{$H+}{$J-}

interface

uses
  SysUtils, ssockets;

type
  { Internal protocol failures, mapped to EProxyError by Request. }
  ETunnelError = class(Exception);
  EProxyConfigError = class(Exception);

  TProxySettings = record
    Host, UserName, Password: string;
    Port: Word;
  end;

  TConnectTarget = record
    ProxyHost: string;
    Host: string;
    Port: Word;
    Authorization: string;
  end;

{ Resolve one destination without doing DNS lookups. An empty proxy host
  means a direct connection. Port is the destination's effective port. }
function EnvironmentProxy(const Protocol, Host: string; Port: Word): TProxySettings;
function MatchesNoProxy(const Host: string; Port: Word; const Rules: string): Boolean;

{ Negotiate on the connected proxy socket. Returns the origin's TLS name
  without the brackets used for an IPv6 address in a CONNECT authority. }
function OpenTunnel(Socket: TSocketStream; const Target: TConnectTarget): string;

implementation

uses
  Sockets, fphttpclient;

const
  CRLF = #13#10;
  MaxResponseBytes = 32768;

type
  { Borrow the existing socket for plaintext I/O before TLS takes over.
    The socket's read and write timeouts apply to this exchange too. }
  TConnectHandshake = class(TSocketHandler)
  private
    FBuffer: string;
    FNext, FUsed: Integer;
    function ReadLine: string;
    procedure ReadResponse;
  public
    procedure Execute(Stream: TSocketStream; const Request: string);
  end;

{$IFDEF UNIX}
{ FPC's syscall-based Unix RTL reads the startup environment. Use the
  process environment so changes made by setenv are visible too. }
function ProcessEnv(Name: PChar): PChar; cdecl; external 'c' name 'getenv';
{$ENDIF}

function ProxyVariable(const Name: string): string;
{$IFDEF UNIX}
var
  Value: PChar;
{$ENDIF}
begin
  // CGI may turn an incoming Proxy header into HTTP_PROXY. Windows cannot
  // distinguish that variable from a trusted lowercase http_proxy.
  {$IFDEF UNIX}
  Value := ProcessEnv(PChar(LowerCase(Name)));
  if Assigned(Value) then Exit(StrPas(Value));
  if (Name = 'HTTP_PROXY') and Assigned(ProcessEnv('REQUEST_METHOD')) then Exit('');
  Result := ProcessEnv(PChar(Name));
  {$ELSE}
  if (Name = 'HTTP_PROXY') and (GetEnvironmentVariable('REQUEST_METHOD') <> '') then
    Exit('');
  Result := GetEnvironmentVariable(Name);
  {$ENDIF}
end;

function TryDecimal(const S: string; Max: Integer; out Number: Integer): Boolean;
var
  C: Char;
begin
  if S = '' then Exit(False);
  for C in S do
    if not (C in ['0'..'9']) then Exit(False);
  Result := TryStrToInt(S, Number) and (Number >= 0) and (Number <= Max);
end;

function InIPv4Network(const Host, Rule: string; Slash: SizeInt): Boolean;
var
  Address, Network: in_addr;
  Bits: Integer;
begin
  if not TryDecimal(Copy(Rule, Slash + 1, MaxInt), 32, Bits) or
     not TryStrToHostAddr(Host, Address) or
     not TryStrToHostAddr(Copy(Rule, 1, Slash - 1), Network) then Exit(False);
  // TryStrToHostAddr returns host byte order. Compare just the prefix.
  Result := (Bits = 0) or
    ((Address.s_addr shr (32 - Bits)) = (Network.s_addr shr (32 - Bits)));
end;

function NormalizeHost(const Host: string): string;
begin
  Result := LowerCase(Host);
  if Result.EndsWith('.') then SetLength(Result, Length(Result) - 1);
  if Result.StartsWith('[') and Result.EndsWith(']') then
    Result := Copy(Result, 2, Length(Result) - 2);
end;

function MatchesNoProxy(const Host: string; Port: Word; const Rules: string): Boolean;
var
  Name, Entry, Rule: string;
  P: SizeInt;
  RulePort: Integer;
  IP: in_addr;
  Literal: Boolean;
begin
  Name := NormalizeHost(Host);
  Literal := (Pos(':', Name) > 0) or TryStrToHostAddr(Name, IP);
  for Entry in Rules.Split([',']) do
  begin
    Rule := Trim(Entry);
    if Rule = '*' then Exit(True);
    P := Pos('/', Rule);
    if P > 0 then
    begin
      if InIPv4Network(Name, Rule, P) then Exit(True);
      Continue;
    end;
    // An IPv6 literal needs brackets only when a port is present.
    P := LastDelimiter(':', Rule);
    if (P > 1) and ((Pos(':', Rule) = P) or (Rule[P - 1] = ']')) then
    begin
      if not TryDecimal(Copy(Rule, P + 1, MaxInt), High(Word), RulePort) or
         (RulePort <> Port) then Continue;
      SetLength(Rule, P - 1);
    end;
    Rule := NormalizeHost(Rule);
    if Rule.StartsWith('*.') then Delete(Rule, 1, 2)
    else if Rule.StartsWith('.') then Delete(Rule, 1, 1);
    if Rule = '' then Continue;
    if Name = Rule then Exit(True);
    // Only domain names can match a suffix. IP literals match exactly.
    if not Literal and Name.EndsWith('.' + Rule) and
       not TryStrToHostAddr(Rule, IP) then Exit(True);
  end;
  Result := False;
end;

function DecodeCredential(const Value: string; out Decoded: string): Boolean;
const
  HexDigits = ['0'..'9', 'a'..'f', 'A'..'F'];
var
  I: SizeInt;
  C: Char;
begin
  for I := 1 to Length(Value) do
    if (Value[I] = '%') and ((I + 2 > Length(Value)) or
       not (Value[I + 1] in HexDigits) or not (Value[I + 2] in HexDigits)) then
      Exit(False);
  Decoded := DecodeURLElement(Value);
  for C in Decoded do
    if C in [#0..#31, #127] then Exit(False);
  Result := True;
end;

function ValidHostName(const Host: string): Boolean;
var
  C: Char;
begin
  if (Host = '') or (Host[1] = '.') then Exit(False);
  for C in Host do
    if not (C in ['a'..'z', 'A'..'Z', '0'..'9', '-', '.', '_']) then Exit(False);
  Result := True;
end;

function ParseProxy(Value: string; out Settings: TProxySettings): Boolean;
var
  Auth: string;
  P: SizeInt;
  Port: Integer;
  C: Char;
begin
  Settings := Default(TProxySettings);
  if SameText(Copy(Value, 1, 7), 'http://') then Delete(Value, 1, 7);
  if Value.EndsWith('/') then SetLength(Value, Length(Value) - 1);
  for C in Value do
    if C in [#0..' ', #127, '/', '\', '?', '#'] then Exit(False);

  P := Pos('@', Value);
  if P > 0 then
  begin
    Auth := Copy(Value, 1, P - 1);
    Delete(Value, 1, P);
    P := Pos(':', Auth);
    if P > 0 then
    begin
      if not DecodeCredential(Copy(Auth, P + 1, MaxInt), Settings.Password) then Exit(False);
      SetLength(Auth, P - 1);
    end;
    if (Auth = '') or not DecodeCredential(Auth, Settings.UserName) or
       (Pos(':', Settings.UserName) > 0) then Exit(False);
  end;

  Port := 80;
  P := Pos(':', Value);
  if P > 0 then
  begin
    if not TryDecimal(Copy(Value, P + 1, MaxInt), High(Word), Port) or
       (Port = 0) then Exit(False);
    SetLength(Value, P - 1);
  end;
  if not ValidHostName(Value) then Exit(False);
  Settings.Host := Value;
  Settings.Port := Port;
  Result := True;
end;

function EnvironmentProxy(const Protocol, Host: string; Port: Word): TProxySettings;
var
  Name, Value, Rules: string;
begin
  Result := Default(TProxySettings);
  if SameText(Protocol, 'https') then Name := 'HTTPS_PROXY'
  else if SameText(Protocol, 'http') then Name := 'HTTP_PROXY'
  else Exit;
  Value := Trim(ProxyVariable(Name));
  if Value = '' then Exit;
  Rules := ProxyVariable('NO_PROXY');
  if (Rules <> '') and MatchesNoProxy(Host, Port, Rules) then Exit;
  if not ParseProxy(Value, Result) then
    raise EProxyConfigError.Create('Invalid ' + Name +
      ' setting. Expected an HTTP proxy such as http://proxy.example.com:3128');
end;

function OriginName(const Host: string): string;
var
  C: Char;
  Address: in6_addr;
begin
  // The authority is written verbatim into both the request line and Host.
  if (Length(Host) > 2) and (Host[1] = '[') and (Host[Length(Host)] = ']') then
  begin
    Result := Copy(Host, 2, Length(Host) - 2);
    for C in Result do
      if not (C in ['0'..'9', 'a'..'f', 'A'..'F', ':', '.']) then
        raise ETunnelError.Create('Invalid IPv6 address for proxy CONNECT');
    if not TryStrToHostAddr6(Result, Address) then
      raise ETunnelError.Create('Invalid IPv6 address for proxy CONNECT');
    Exit;
  end;
  if not ValidHostName(Host) then
    raise ETunnelError.Create('Invalid host for proxy CONNECT');
  Result := Host;
end;

function StatusCode(const Line: string): Integer;
begin
  if (Length(Line) < 12) or
     ((Copy(Line, 1, 9) <> 'HTTP/1.1 ') and (Copy(Line, 1, 9) <> 'HTTP/1.0 ')) or
     not (Line[10] in ['1'..'5']) or not (Line[11] in ['0'..'9']) or
     not (Line[12] in ['0'..'9']) or ((Length(Line) > 12) and (Line[13] <> ' ')) then
    raise ETunnelError.Create('Invalid proxy CONNECT status line');
  Result := StrToInt(Copy(Line, 10, 3));
end;

procedure CheckHeader(const Line: string);
var
  I: Integer;
begin
  // Validate field names but never forward the proxy's headers to the origin.
  for I := 1 to Length(Line) do
  begin
    if (I > 1) and (Line[I] = ':') then Exit;
    if not (Line[I] in ['A'..'Z', 'a'..'z', '0'..'9', '!', '#', '$', '%',
        '&', '''', '*', '+', '-', '.', '^', '_', #96, '|', '~']) then
      Break;
  end;
  raise ETunnelError.Create('Invalid proxy CONNECT header');
end;

function TConnectHandshake.ReadLine: string;
var
  Start, N: Integer;
  C: Char;
begin
  Start := FNext;
  repeat
    if FNext > FUsed then
    begin
      if FUsed = MaxResponseBytes then
        raise ETunnelError.Create('Proxy CONNECT headers exceed 32 KiB');
      N := Recv(FBuffer[FNext], MaxResponseBytes - FUsed);
      if N < 0 then
        raise EInOutError.Create('Socket read failed during proxy CONNECT');
      if N = 0 then
        raise ETunnelError.Create('Incomplete proxy CONNECT response');
      Inc(FUsed, N);
    end;
    C := FBuffer[FNext];
    Inc(FNext);
    if C = #10 then
    begin
      if (FNext - Start < 2) or (FBuffer[FNext - 2] <> #13) then
        raise ETunnelError.Create('Invalid proxy CONNECT line ending');
      Exit(Copy(FBuffer, Start, FNext - Start - 2));
    end;
    if (C in [#0..#8, #11, #12, #14..#31, #127]) or
       ((FNext - Start > 1) and (FBuffer[FNext - 2] = #13)) then
      raise ETunnelError.Create('Invalid proxy CONNECT header');
  until False;
end;

procedure TConnectHandshake.ReadResponse;
var
  Code: Integer;
  Header: string;
begin
  // One bound covers every informational response and the final headers.
  SetLength(FBuffer, MaxResponseBytes);
  FNext := 1;
  repeat
    Code := StatusCode(ReadLine);
    repeat
      Header := ReadLine;
      if Header <> '' then CheckHeader(Header);
    until Header = '';
  until (Code >= 200) or (Code = 101);

  // Never echo proxy-supplied text, which could contain credentials.
  if Code = 407 then
    raise ETunnelError.Create('Proxy CONNECT failed (407): proxy authentication required');
  if (Code < 200) or (Code > 299) then
    raise ETunnelError.CreateFmt('Proxy CONNECT failed (HTTP %d)', [Code]);
  // The TLS peer must wait for our ClientHello.
  if FNext <= FUsed then
    raise ETunnelError.Create('Unexpected data after proxy CONNECT headers');
end;

procedure TConnectHandshake.Execute(Stream: TSocketStream; const Request: string);
var
  Sent, N: Integer;
begin
  SetSocket(Stream);
  Sent := 0;
  while Sent < Length(Request) do
  begin
    N := Send(Request[Sent + 1], Length(Request) - Sent);
    if N <= 0 then
      raise EInOutError.Create('Socket write failed during proxy CONNECT');
    Inc(Sent, N);
  end;
  ReadResponse;
end;

function OpenTunnel(Socket: TSocketStream; const Target: TConnectTarget): string;
var
  Authority, Request: string;
  Handshake: TConnectHandshake;
begin
  Result := OriginName(Target.Host);
  Authority := Target.Host + ':' + IntToStr(Target.Port);
  Request := 'CONNECT ' + Authority + ' HTTP/1.1' + CRLF +
    'Host: ' + Authority + CRLF;
  if Target.Authorization <> '' then
    Request := Request + 'Proxy-Authorization: ' + Target.Authorization + CRLF;
  Handshake := TConnectHandshake.Create;
  try
    Handshake.Execute(Socket, Request + CRLF);
  finally
    Handshake.Free;
  end;
end;

end.
