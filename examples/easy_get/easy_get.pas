program easy_get;

{$mode objfpc}{$H+}

uses
  Request, fpjson;

var
  URL: string;
  Attempt: TRequestResult;
  Body, Query: TJSONData;
begin
  URL := 'https://httpbin.org/get';
  if ParamCount > 0 then
    URL := ParamStr(1);

  Attempt := Http.TryGetWithParams(URL, [KV('q', 'free pascal')]);
  if not Attempt.Success then
  begin
    WriteLn(StdErr, 'Request failed: ', Attempt.Error);
    ExitCode := 1;
    Exit;
  end;

  WriteLn('HTTP ', Attempt.Response.StatusCode);
  if not Attempt.OK then
  begin
    ExitCode := 1;
    Exit;
  end;

  // The echo service puts query parameters under "args".
  if not Attempt.Response.TryJSON(Body) then
  begin
    WriteLn(StdErr, 'Expected a JSON response.');
    ExitCode := 1;
    Exit;
  end;
  Query := Body.FindPath('args.q');
  if Assigned(Query) and (Query.JSONType = jtString) then
    WriteLn('Query   ', Query.AsString)
  else
  begin
    WriteLn(StdErr, 'Expected a string at args.q.');
    ExitCode := 1;
  end;
end.
