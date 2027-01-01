program TestRunner;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes
  , consoletestrunner
  , Request.Test
  , Request.Compression.Test
  , Request.Digest.Test
  , Request.Encoding.Test
  , Request.Prepared.Test
  , Request.Proxy.Test
  , Request.Redirect.Test
  , Request.Streaming.Test
  , Request.TLS.Test
  , Request.Session.Test;

type

  { TMyTestRunner }

  TMyTestRunner = class(TTestRunner)
  protected
  // override the protected methods of TTestRunner to customize its behavior
  end;

var
  Application: TMyTestRunner;

begin
  Application := TMyTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'FPCUnit Console test runner';
  Application.Run;
  Application.Free;
end.
