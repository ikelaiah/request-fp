# Getting started

Use the local echo server to make a request, read JSON and see how a
404 differs from a connection failure. You need Free Pascal 3.2.2 or later
and Python 3 for the server. The library itself needs no Python.

## 1. Start the local server

From the root of a [Request-FP checkout](https://github.com/ikelaiah/request-fp),
run the following in a terminal. Use `python3` if that is your Python command.

```sh
python tests/http_fixture.py
```

The server listens on `127.0.0.1:18080` and stays quiet. Leave it running.
Open a second terminal in the same directory.

## 2. Make your first request

Save this as `hello_http.pas` in the repository root.

```pascal
program hello_http;

{$mode objfpc}{$H+}

uses Request;

var
  Response: TResponse;
begin
  Response := Http.Get('http://127.0.0.1:18080/health');
  Response.RaiseForStatus;
  WriteLn('HTTP ', Response.StatusCode, '  ', Response.Text);
end.
```

Compile it with `fpc -Fusrc hello_http.pas`. The `-Fu` option tells the compiler
where to find `Request.pas`. In Lazarus, add `src` under **Project Options →
Compiler Options → Paths → Other unit files**.

| Platform | Run |
| --- | --- |
| Windows PowerShell | `.\hello_http.exe` |
| Linux or macOS | `./hello_http` |

```text
HTTP 200  ok
```

`Http.Get` returns a response for any HTTP status. `RaiseForStatus` makes a
non-2xx status raise `ERequestError`. Remove that line if you want to inspect
an error response yourself. The record takes care of cleanup.

## 3. Read what the server received

The [easy_get example](https://github.com/ikelaiah/request-fp/blob/main/examples/easy_get/easy_get.pas)
sends a search term to `/get`. Compile it from the repository root.

```sh
fpc -Fusrc examples/easy_get/easy_get.pas
```

On Windows, run `.\examples\easy_get\easy_get.exe http://127.0.0.1:18080/get`.
On Linux or macOS, run `./examples/easy_get/easy_get http://127.0.0.1:18080/get`.

```text
HTTP 200
Query   free pascal
```

Follow the space in the search term. You pass `KV('q', 'free pascal')`.
The client sends `?q=free%20pascal`. The server decodes it and returns the
original string in the JSON field `args.q`.

## 4. Check the status and the body

Run the same example with each path below. Then stop the server with
**Ctrl+C** and try `/get` once more. The last call may take a few seconds
because GET retries network errors.

![TryGet returns an error for a failed request, a response for a 404, and an OK response for a 200](assets/request-results.svg)

| Path | What you see | What happened |
| --- | --- | --- |
| `/get` | `HTTP 200` and the query | The server echoed the parameter. |
| `/status/404` | `HTTP 404` | The server answered. Inspect `Attempt.Response`. |
| `/health` | `HTTP 200` then `Expected a JSON response.` | The request succeeded. The body is plain text. |
| `/get` with server stopped | `Request failed:` and a network message | No response arrived. Inspect `Attempt.Error`. |

Check the exchange first, the HTTP status second and the body last.
Use `TryJSON` for optional JSON. It returns false for an empty or unparseable
body. A missing field is a separate case, so check `FindPath` before using it.

## 5. Reuse a base URL

Restart the server. Add `Request.Session` to `uses` and declare
`Session: THttpSession` alongside `Response`. Replace the main block with this one.

```pascal
begin
  Session.SetBaseURL('http://127.0.0.1:18080');
  Session.SetHeader('Accept', 'application/json');

  Response := Session.PostJSON('/post', '{"name":"Ada"}');
  Response.RaiseForStatus;
  WriteLn(Response.JSON.GetPath('json.name').AsString);

  Response := Session.Get('/get', [KV('X-View', 'compact')],
    [KV('page', '2')]);
  Response.RaiseForStatus;
  WriteLn(Response.JSON.GetPath('args.page').AsString);
end.
```

```text
Ada
2
```

Both calls use the same base URL and `Accept` header. The local server
lets them [share a connection](Request.Session.md#see-reuse-locally).
Only the GET sends `X-View`. The second assignment releases the first
response's JSON tree. Copy any values you need before reassigning `Response`.

## Using your own service

Add `src` to your project or copy `Request.pas`, `Request.TLS.pas`,
`Request.Proxy.pas`, `Request.Digest.pas`, `Request.Compression.pas` and `Request.Encoding.pas`.
Include `Request.Session.pas` for sessions.
Switch to the service's HTTPS URL.
Request-FP verifies the certificate and hostname automatically. See
[HTTPS setup](SSL-HTTPS-GUIDE.md) for platform requirements and private CAs.

## Next steps

- Browse the [cheat sheet](cheat-sheet.md).
- Try [gzip and deflate with the local server](Request.md#response-compression).
- Download large files: [Downloads and streaming](Request.md#downloads-and-streaming).
- Run the examples: `bash ./build-examples.sh`, then look in `example-bin/`.
