// Start the local server with python tests/http_fixture.py.
program download_with_redirects;

{$mode objfpc}{$H+}

uses Request, SysUtils;

const
  URL = 'http://127.0.0.1:18080/redirect/2';

var
  Response: TResponse;
  Hop: TRedirect;
  FileName: string;
begin
  // Inspect the first response without changing how downloads behave.
  Response := Http.Get(URL, False);
  if Response.IsRedirect then
    WriteLn('First Location = ', Response.HeaderValue('Location'));

  FileName := GetTempFileName(GetTempDir, 'rfp');
  try
    Response := Http.Download(URL, FileName);
    Response.RaiseForStatus;
    for Hop in Response.History do
      WriteLn(Hop.StatusCode, '  ', Hop.Method, ' ', Hop.URL, ' -> ', Hop.NextURL);
    WriteLn(Response.StatusCode, '  ', Response.URL);
    WriteLn('Saved to ', FileName);
  except
    DeleteFile(FileName);
    raise;
  end;
end.

