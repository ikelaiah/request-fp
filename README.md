# Request-FP

<p align="center">
  <img src="docs/assets/request-fp-logo.svg" alt="Request-FP — easy HTTP for Free Pascal" width="720">
</p>

[![License: MIT](https://img.shields.io/badge/License-MIT-1E3A8A.svg)](https://opensource.org/licenses/MIT)
[![Free Pascal](https://img.shields.io/badge/Free%20Pascal-3.2.2+-3B82F6.svg)](https://www.freepascal.org/)
[![Lazarus](https://img.shields.io/badge/Lazarus-4.8+-60A5FA.svg)](https://www.lazarus-ide.org/)
![Supports Windows](https://img.shields.io/badge/support-Windows-F59E0B?logo=Windows)
![Supports Linux](https://img.shields.io/badge/support-Linux-F59E0B?logo=Linux)
![Supports macOS](https://img.shields.io/badge/support-macOS-F59E0B?logo=Apple)
[![Version](https://img.shields.io/badge/version-1.5.0-8B5CF6.svg)](CHANGELOG.md)
[![Docs](https://img.shields.io/badge/docs-online-4338CA.svg)](https://ikelaiah.github.io/request-fp/)
[![Part of FP Toolkit](https://img.shields.io/badge/part%20of-FP%20Toolkit-1D3EC2.svg)](https://ikelaiah.github.io/fp-toolkit/)

An easy, memory-safe HTTP client for Free Pascal. Request-FP wraps FPC's HTTP
stack with a small API, automatic cleanup, and no application-level
dependencies.

## Start here

Add `src` to your unit search path and make a request:

```pascal
uses Request;

var
  Response: TResponse;
begin
  Response := Http.Get('https://api.example.com/users');
  Response.RaiseForStatus;
  WriteLn(Response.Text);
end.
```

There is no client to create or free. `TResponse` cleans itself up.

Use the stateless `Http` API for one-off requests. Use `THttpSession` when
requests need to share a base URL, headers, or cookies.

## Common requests

### Query parameters

`KV` is the short syntax for a header, query parameter, form field, or
multipart field:

```pascal
Response := Http.GetWithParams('https://api.example.com/search', [
  KV('q', 'free pascal'),
  KV('page', '2')
]);
```

Request-FP percent-encodes names and values as UTF-8.

### Headers and query parameters together

```pascal
Response := Http.Get('https://api.example.com/search',
  [KV('Authorization', 'Bearer ' + Token)],
  [KV('q', 'free pascal')]);
```

The second array is headers and the third is query parameters.
`TKeyValue.Create(...)` remains available for existing code.

### Form data

```pascal
Response := Http.PostForm('https://api.example.com/login', [
  KV('email', 'ada@example.com'),
  KV('password', Password)
]);
```

`PostForm` performs the form encoding and sets
`application/x-www-form-urlencoded`. Use `Http.Post` when the body is already
encoded or is another content type.

### JSON

Post a JSON string:

```pascal
Response := Http.PostJSON(
  'https://api.example.com/users',
  '{"name":"Ada"}'
);
```

Or pass an existing `TJSONData` value directly:

```pascal
uses Request, fpjson;

var
  Body: TJSONObject;
begin
  Body := TJSONObject.Create;
  try
    Body.Add('name', 'Ada');
    Response := Http.PostJSON('https://api.example.com/users', Body);
  finally
    Body.Free;
  end;
end;
```

Request-FP reads JSON responses lazily:

```pascal
WriteLn(Response.JSON.FindPath('user.name').AsString);
```

`Response` owns the parsed value returned by `Response.JSON`. Do not free that
value yourself. Invalid JSON raises `ERequestError` with a `JSON Parse Error`
message.

### Multipart file upload

```pascal
Response := Http.PostMultipart('https://api.example.com/upload',
  [KV('description', 'avatar')],
  [KV('file', 'avatar.png')]);
```

The key in the files array is the form field name; the value is the local file
path.

### Download a large file

```pascal
Response := Http.Download('https://example.com/big.zip', 'big.zip');
```

The body is streamed to disk, not held in memory. The file is replaced only
when a 2xx download completes. Pass a progress procedure as a third argument
to track it.

## Handling success and errors

Choose the style that fits your program.

### Exceptions for transport errors

Normal methods raise `ERequestError` for network, TLS, and request failures.
Inspect the response or opt in to raising for a non-2xx status:

```pascal
try
  Response := Http.Get('https://api.example.com/users/42');
  Response.RaiseForStatus;
  WriteLn(Response.Text);
except
  on E: ERequestError do
    WriteLn(E.Message);
end;
```

You can also branch without raising:

```pascal
if Response.OK then
  WriteLn(Response.Text)
else
  WriteLn('HTTP status: ', Response.StatusCode);
```

`Response.OK` and `Response.IsSuccessStatus` are true for status codes 200
through 299.

Catch a narrower class when you need to react differently:

- `ETimeoutError`: connect or I/O timeout.
- `ENetworkError`: other connection, DNS, socket, or TLS failures (parent of
  `ETimeoutError`).
- `ERequestError`: base class for everything Request-FP raises.

`Http.SetTimeout(Milliseconds)` sets the I/O timeout for stateless requests
(default 30000; 0 waits forever).

### No exceptions

Every `Try*` method catches request exceptions:

```pascal
Result := Http.TryGet('https://api.example.com/users/42');
if Result.OK then
  WriteLn(Result.Response.Text)
else if not Result.Success then
  WriteLn('Request failed: ', Result.Error)
else
  WriteLn('HTTP status: ', Result.Response.StatusCode);
```

- `Result.Success` means the HTTP exchange completed, even if the server
  returned 404 or 500.
- `Result.OK` means the exchange completed and the status is 2xx.
- `TryGet`, `TryGetWithParams`, `TryPost`, `TryPostForm`, `TryPostJSON`,
  `TryPut`, `TryPatch`, `TryDelete`, `TryHead`, and `TryPostMultipart` do not
  raise request exceptions.

## Sessions

Add `Request.Session` when calls should share configuration or cookies:

```pascal
uses Request, Request.Session;

var
  Session: THttpSession;
  Response: TResponse;
begin
  Session.SetBaseURL('https://api.example.com');
  Session.SetHeader('Authorization', 'Bearer ' + Token);

  Response := Session.Get('/profile');
  if Response.OK then
    WriteLn(Response.Text);
end.
```

Sessions initialize and clean themselves up automatically. You do not need to
call `Session.Init`; call it only when you want to reset an existing session to
its defaults.

The base URL works with or without a trailing slash, and paths work with or
without a leading slash.

Post JSON with the same convenience as the stateless API:

```pascal
Response := Session.PostJSON('/profile', '{"displayName":"Ada"}');
```

See the [session guide](docs/Request.Session.md) for cookies, timeouts, and the
complete API.

## Installation

1. Copy `src/Request.pas` and, if needed, `src/Request.Session.pas` into your
   project, or clone this repository.
2. Add the `src` directory to the project's unit search path.
3. Add `Request` to your `uses` clause.

Requirements:

- Free Pascal 3.2.2+ or Lazarus 4.8+
- Windows, Linux, or macOS
- OpenSSL libraries for HTTPS

On Linux, the OpenSSL 3 runtime (`libssl3`) is enough. On macOS, install
OpenSSL 3 with Homebrew (`brew install openssl@3`) or MacPorts. On Windows,
the OpenSSL DLL architecture must match the executable architecture.
Request-FP automatically handles FPC 3.2.2's OpenSSL 3 DLL-name issue
and retains its OpenSSL 1.1 fallback; applications do not need to patch FPC.
OpenSSL loads on the first HTTPS request, so HTTP-only programs do not need it.
If HTTPS setup fails, run `examples/ssl_debug` and follow the
[SSL/HTTPS guide](docs/SSL-HTTPS-GUIDE.md).

## API at a glance

```pascal
// Requests
Http.Get(URL)
Http.GetWithParams(URL, Params)
Http.Post(URL, Body)
Http.PostForm(URL, Fields)
Http.PostJSON(URL, JSON)
Http.PutJSON(URL, JSON)
Http.PatchJSON(URL, JSON)
Http.Get(URL, [KVBearer(Token)])
Http.Put(URL, Body)
Http.Patch(URL, Body)
Http.Delete(URL)
Http.Head(URL)
Http.PostMultipart(URL, Fields, Files)
Http.Download(URL, FilePath)
Http.GetToStream(URL, Stream)
Http.SetTimeout(10000)
Http.SetRetry(2, 250)   // default; SetRetry(0, 0) disables

// Response
Response.StatusCode
Response.Text
Response.Bytes
Response.JSON
Response.OK
Response.HeaderValue('Content-Type')
Response.RaiseForStatus
Response.SaveToFile('output.dat')
Response.SaveToStream(Stream)
```

Most methods also have header/query-parameter overloads and exception-free
`Try*` counterparts. See the [API reference](docs/Request.md) for exact
signatures.

## Documentation and examples

- [Documentation site](https://ikelaiah.github.io/request-fp/): guides,
  reference, and diagrams in one place
- [Getting started](docs/getting-started.md)
- [How it works](docs/how-it-works.md)
- [Cheat sheet](docs/cheat-sheet.md)
- [Stateless API reference](docs/Request.md)
- [Session guide](docs/Request.Session.md)
- [SSL/HTTPS guide](docs/SSL-HTTPS-GUIDE.md)
- [Windows OpenSSL version selection](docs/OPENSSL-VERSION-SELECTION.md)
- [Technical details](docs/TECHNICAL-DETAILS.md)
- [Examples](examples/)

## Build all examples

The repository includes scripts that compile every Lazarus example in Release
mode and collect the executables in `example-bin/`.

Windows PowerShell:

```powershell
.\build-examples.ps1
```

If script execution is disabled by local policy:

```powershell
powershell -ExecutionPolicy Bypass -File .\build-examples.ps1
```

Linux or Git Bash:

```bash
bash ./build-examples.sh
```

The scripts use `lazbuild` when it is on `PATH`. Without Lazarus,
`build-examples.sh` compiles each example with `fpc` directly (force this with
`--fpc`). They discover all `.lpi` projects under `examples/`, skip Lazarus
backup directories, and clean `example-bin/` before compiling. The generated
directory is ignored by Git.

Run an example after building:

```powershell
.\example-bin\easy_get.exe
```

```bash
./example-bin/easy_get
```

## Testing

The run scripts build the suite, start the local test server
(`tests/http_fixture.py`, needs Python 3), and run every test:

```bash
./run-tests.sh                # Linux, macOS, Git Bash
./run-tests.sh --leak-check   # Debug build; fails on unfreed memory
```

```powershell
.\run-tests.ps1
.\run-tests.ps1 -LeakCheck
```

They use `lazbuild` when available and `fpc` otherwise. No network access is
needed. CI runs both modes on Linux, Windows, and macOS.

## Contributing

See [CONTRIBUTING.md](CONTRIBUTING.md).

## License

Request-FP is available under the [MIT License](LICENSE.md).
