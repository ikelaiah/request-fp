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
[![Version](https://img.shields.io/badge/version-1.5.3-8B5CF6.svg)](CHANGELOG.md)
[![Docs](https://img.shields.io/badge/docs-online-4338CA.svg)](https://ikelaiah.github.io/request-fp/)
[![Part of FP Toolkit](https://img.shields.io/badge/part%20of-FP%20Toolkit-1D3EC2.svg)](https://ikelaiah.github.io/fp-toolkit/)

Request-FP is a synchronous HTTP client for Free Pascal. Use `Http` for a
single call or `THttpSession` to reuse connections, headers and cookies.
Both [decompress responses](docs/Request.md#response-compression) and
[detect text encodings](docs/Request.md#response-text) automatically.
The returned `TResponse` record cleans up after itself.

[First request](docs/getting-started.md) · [Cheat sheet](docs/cheat-sheet.md) · [Sessions](docs/Request.Session.md) · [API reference](docs/Request.md)

## Start here

Run `python tests/http_fixture.py` from the repository root. In another
terminal, compile the program below with `fpc -Fusrc hello_http.pas`. The
[walkthrough](docs/getting-started.md) also covers Lazarus and error handling.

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

```text
HTTP 200  ok
```

**HTTPS verification is automatic.** Request-FP checks the server's
certificate chain and hostname using the platform trust store. For internal
services, see [private certificate authorities](docs/SSL-HTTPS-GUIDE.md#private-certificate-authorities).

## Coming from Python Requests?

| Task | Python Requests | Request-FP |
| --- | --- | --- |
| Search | `requests.get(url, params={'q': term})` | `Http.GetWithParams(URL, [KV('q', Term)])` |
| Send JSON | `requests.post(url, json=data)` | `Http.PostJSON(URL, Data)` |
| Inspect an answer | `r.status_code`, `r.text`, `r.json()` | `R.StatusCode`, `R.Text`, `R.JSON` |
| Trace redirects | `r.history`, `r.url` | `R.History`, `R.URL` |
| Stop at the first redirect | `requests.get(url, allow_redirects=False)` | `Http.Get(URL, False)` |
| Check or override the charset | `r.encoding = 'windows-1252'` | `R.Encoding := 'windows-1252'` |
| Require success | [`r.raise_for_status()`](https://requests.readthedocs.io/en/latest/api/#requests.Response.raise_for_status) for 4xx/5xx | `R.RaiseForStatus` for any non-2xx |
| Verify HTTPS | Enabled by default | Enabled by default |
| [Mutual TLS](docs/SSL-HTTPS-GUIDE.md#mutual-tls) | [`session.cert = (cert, key)`](https://requests.readthedocs.io/en/latest/user/advanced/#client-side-certificates) | `Session.SetClientCertificate(Cert, Key)` |
| [Digest authentication](docs/Request.md#digest-authentication) | [`auth=requests.auth.HTTPDigestAuth(user, password)`](https://requests.readthedocs.io/en/latest/user/authentication/#digest-authentication) | `Http.Get(URL, [KVDigest(User, Password)])` |
| Read gzip or deflate | [Automatic](https://requests.readthedocs.io/en/latest/user/quickstart/#binary-response-content) | Automatic, including downloads |
| Pool connections and keep cookies | `requests.Session()` | Declare `Session: THttpSession` |
| [Prepare a request](docs/Request.md#prepared-requests) | [`s.prepare_request(req)` then `s.send(p)`](https://requests.readthedocs.io/en/latest/user/advanced/#prepared-requests) | `P := Session.Prepare('GET', URL)` then `Session.Send(P)` |
| Route HTTPS through an HTTP proxy | `proxies={'https': 'http://proxy.local:3128'}` | `Session.SetProxy('proxy.local', 3128)` |
| Ignore [proxy environment variables](docs/Request.md#proxy) | `session.trust_env = False` | `Session.SetTrustEnv(False)` |
| Process binary chunks | `r.iter_content(8192)` | `Http.IterContent(URL, @ReadChunk, 8192)` |
| Read a live feed | `r.iter_lines()` | `Http.IterLines(URL, @ReadLine)` |
| Stream to disk | `stream=True` and `iter_content()` | `Http.Download(URL, FilePath)` |

Two defaults matter when porting code. [Python Requests](https://requests.readthedocs.io/en/latest/user/advanced/)
uses seconds and leaves timeouts and connection retries opt-in. Request-FP
uses milliseconds, with a 3 s connect timeout, 30 s I/O timeout and up to
[two retries](docs/Request.md#retries) for GET, HEAD, PUT and DELETE.
These timeouts apply to individual operations, not the whole retry sequence.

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

### Inspect a request before sending it

Declare `P: TPreparedRequest`. You can check the encoded URL, change a
header or edit the body before opening a connection.

```pascal
P := Http.Prepare('GET', 'https://api.example.com/search',
  [], [KV('q', 'free pascal')]);
WriteLn(P.URL);  // https://api.example.com/search?q=free%20pascal
P.SetHeader('Accept', 'application/json');
Response := Http.Send(P);
```

Use [`Session.Prepare`](docs/Request.Session.md#prepared-requests) to
include the session's base URL, headers and matching cookies.

### Authenticate with a client certificate

For mutual TLS, give a dedicated session the client certificate chain
and its matching unencrypted PEM key.

```pascal
Session.SetBaseURL('https://api.internal.example');
Session.SetClientCertificate('client-chain.pem', 'client.key');
Response := Session.Get('/profile');
Response.RaiseForStatus;
```

If both are in one PEM file, use `Session.SetClientCertificate('client.pem')`.
The session keeps the identity on that origin. Server verification stays
enabled. [Try mutual TLS locally](docs/SSL-HTTPS-GUIDE.md#try-mutual-tls-locally).

### Digest authentication

For a single call, pass `KVDigest` in the headers. For several calls to
one service, a session can reuse the server's challenge.

```pascal
Response := Http.Get(URL, [KVDigest(UserName, Password)]);

Session.SetBaseURL('https://api.example.com');
Session.SetDigestAuth(UserName, Password);
Response := Session.Get('/profile');
Response.RaiseForStatus;
```

Use HTTPS. Digest leaves request and response bodies unencrypted on plain
HTTP. [Try Digest locally](docs/Request.md#digest-authentication) or read
about [session credentials](docs/Request.Session.md#digest-authentication).

### Redirects

Both APIs follow up to 16 redirects by default. `Response.URL` is the final
URL. `Response.History` lists the redirects in the order they happened.

```pascal
Response := Http.Get(URL);
WriteLn(Length(Response.History), ' redirects to ', Response.URL);

Response := Http.Get(URL, False);  // inspect the first response
if Response.IsRedirect then
  WriteLn(Response.HeaderValue('Location'));
```

Use `Session.SetRedirects(True, 5)` to limit a session to five hops.
See [redirects](docs/Request.md#redirects) for a runnable example, method
changes and how to handle a redirect loop.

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
  Response: TResponse;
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

For optional JSON, declare `Data: TJSONData` from `fpjson`.

```pascal
if Response.TryJSON(Data) then
  WriteLn(Data.FormatJSON);
```

`TryJSON` returns false for empty or unparseable bodies. Use `Response.JSON`
when a parse failure should raise `ERequestError`. Both access the same
lazy value. The response owns it, so do not free it or keep it after
reassigning the response or changing its encoding.

### Reading text

`Response.Text` gives you UTF-8 text. For example, the word `café` takes
four bytes in Latin-1 and five in UTF-8.

```pascal
WriteLn(Response.Encoding);  // iso-8859-1
WriteLn(Response.Text);      // café
```

If a server gives the wrong charset, [override it](docs/Request.md#response-text)
before reading text or JSON. `Response.Bytes` and file downloads preserve the
body bytes after decompression.

### Multipart file upload

```pascal
Response := Http.PostMultipart('https://api.example.com/upload',
  [KV('description', 'avatar')],
  [KV('file', 'avatar.png')]);
```

The key in the files array is the form field name; the value is the local file
path.

### Use an HTTP proxy

`Http` and `THttpSession` read `HTTP_PROXY`, `HTTPS_PROXY` and `NO_PROXY`
automatically. For example, these settings route HTTPS through a proxy
while keeping local calls direct.

```sh
export HTTPS_PROXY=http://proxy.local:3128
export NO_PROXY=localhost,127.0.0.1,.internal.example
```

Use `Session.SetTrustEnv(False)` to ignore those variables for one session
or `Http.SetTrustEnv(False)` for stateless calls. An explicit proxy takes
priority over all three variables.

```pascal
Session.SetProxy('proxy.local', 3128);
Response := Session.Get('https://api.example.com/health');
Response.RaiseForStatus;
```

The same setting forwards HTTP requests and opens a CONNECT tunnel for
HTTPS. Request-FP verifies the destination certificate and hostname inside
the tunnel. Use `Http.SetProxy` for stateless calls or `SetProxy('', 0)`
to clear the override. See [proxy setup](docs/Request.md#proxy) for
PowerShell examples, bypass rules and authentication.

### Read a feed as it arrives

```pascal
function ReadLine(const Line: string): Boolean;
begin
  WriteLn(Line);
  Result := Line <> 'done';  // False stops the transfer
end;

Response := Http.IterLines(URL, @ReadLine);
Response.RaiseForStatus;
```

`Http` and `THttpSession` call your function on the current thread. Use
`IterContent` for binary data or `IterLines` for logs and line-delimited JSON.
The [runnable streaming example](docs/Request.md#streaming-chunks-and-lines)
shows both, including a line split across network reads.

### Download a large file

```pascal
Response := Http.Download('https://example.com/big.zip', 'big.zip');
```

`Download` writes the body to disk as it arrives and replaces the file
only after a complete 2xx response. A progress callback reports bytes
written. For compressed responses the decoded total is unknown.

Use `Download` or `GetToStream` for large files. Buffered compressed responses
have a [64 MiB decoded limit](docs/Request.md#response-compression).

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

- `ECertificateError` for an untrusted chain, name mismatch or invalid CA bundle.
- `ETimeoutError` for a connect or I/O timeout.
- `ENetworkError` for connection, DNS, socket or TLS failures. It is the
  parent of both errors above.
- `EContentDecodingError` for invalid compressed data or a decoding limit.
- `ERequestError` is the base class for all Request-FP errors.

`Http.SetTimeout(Milliseconds)` sets the I/O timeout for stateless requests
(default 30000; 0 waits forever).

### Handle failures as values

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

![How TryGet distinguishes request failures, HTTP errors and 2xx responses](docs/assets/request-results.svg)

## Sessions

Use one `THttpSession` for a sequence of calls to a service. HTTP/1.1
keep-alive is automatic. A second call can use the same TCP connection and
skip a new TLS handshake.

```pascal
uses SysUtils, Request, Request.Session;

var
  Session: THttpSession;
  Response: TResponse;
begin
  Session.SetBaseURL('https://api.example.com');
  Session.SetBearerToken(GetEnvironmentVariable('API_TOKEN'));

  Response := Session.Get('/profile');
  Response.RaiseForStatus;
  Response := Session.Get('/messages');
  Response.RaiseForStatus;
  WriteLn(Response.Text);
end.
```

The [connection pool](docs/Request.Session.md#connection-pooling) keeps one
idle connection per origin, up to ten by default. Sessions clean themselves
up automatically. Use `Session.Close` to release sockets early while keeping
cookies and settings, or `Session.Init` to reset everything.

The base URL works with or without a trailing slash, and paths work with or
without a leading slash.

Post JSON with the same convenience as the stateless API:

```pascal
Response := Session.PostJSON('/profile', '{"displayName":"Ada"}');
```

See the [session guide](docs/Request.Session.md) for cookies, timeouts, and the
complete API.

## Installation

1. Clone this repository or copy `Request.pas`, `Request.TLS.pas`,
   `Request.Proxy.pas`, `Request.Digest.pas`, `Request.Compression.pas` and
   `Request.Encoding.pas` from `src`.
   Add `Request.Session.pas` for sessions.
2. Add the `src` directory to the project's unit search path.
3. Add `Request` to your `uses` clause.

Requirements:

- Free Pascal 3.2.2+ or Lazarus 4.8+ with the FPC PasZLib units
- Windows, Linux, or macOS
- OpenSSL libraries for HTTPS or Digest authentication

On Linux, install the OpenSSL 3 runtime and `ca-certificates`. On macOS, install
OpenSSL 3 with Homebrew (`brew install openssl@3`) or MacPorts. On Windows,
the OpenSSL DLL architecture must match the executable architecture.
Request-FP automatically handles FPC 3.2.2's OpenSSL 3 DLL-name issue
and retains its OpenSSL 1.1 fallback; applications do not need to patch FPC.
OpenSSL loads on the first HTTPS request or Digest challenge that needs a response.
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
Http.Get(URL, [KVDigest(User, Password)])
Http.Put(URL, Body)
Http.Patch(URL, Body)
Http.Delete(URL)
Http.Head(URL)
Http.PostMultipart(URL, Fields, Files)
Http.Download(URL, FilePath)
Http.GetToStream(URL, Stream)
Http.IterContent(URL, @ReadChunk)
Http.IterLines(URL, @ReadLine)
Http.SetTimeout(10000)
Http.SetProxy('proxy.local', 3128)
Http.SetRedirects(True, 5)
Http.SetRetry(2, 250)   // default; SetRetry(0, 0) disables

// Response
Response.StatusCode
Response.URL
Response.History
Response.IsRedirect
Response.Stopped
Response.Encoding
Response.Text
Response.Bytes
Response.JSON
Response.TryJSON(Body)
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

The scripts use Python 3 and the OpenSSL 3 command line to run local HTTP
and HTTPS fixtures. The test CA is temporary and never enters the system
trust store.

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
