unit Request.Proxy;

{$mode objfpc}{$H+}{$J-}

interface

uses
  SysUtils, ssockets;

type
  { Internal protocol failures, mapped to EProxyError by Request. }
  ETunnelError = class(Exception);

  TConnectTarget = record
    ProxyHost: string;
    Host: string;
    Port: Word;
    Authorization: string;
  end;

{ Negotiate on the connected proxy socket. Returns the origin's TLS name
  without the brackets used for an IPv6 address in a CONNECT authority. }
function OpenTunnel(Socket: TSocketStream; const Target: TConnectTarget): string;

implementation

uses
  Sockets;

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
  if (Host = '') or (Host[1] = '.') then
    raise ETunnelError.Create('Invalid host for proxy CONNECT');
  for C in Host do
    if not (C in ['a'..'z', 'A'..'Z', '0'..'9', '-', '.', '_']) then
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
