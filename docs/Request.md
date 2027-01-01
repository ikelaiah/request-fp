# Request API reference

This unit provides the stateless Request-FP API. Add `Request` to the `uses`
clause and call methods on the global `Http` value.

For a task-oriented overview, start with [Getting started](getting-started.md). For shared
cookies and configuration, see the [session guide](Request.Session.md).

## First request

```pascal
uses Request;

var
  Response: TResponse;
begin
  Response := Http.Get('https://api.example.com/data');
  Response.RaiseForStatus;
  WriteLn(Response.Text);
end.
```

No request or response objects need to be freed.

## Key/value pairs

Headers, query parameters, forms, and multipart requests use `TKeyValue`.
`KV` is the concise constructor:

```pascal
KV('Authorization', 'Bearer ' + Token)
```

It is equivalent to:

```pascal
TKeyValue.Create('Authorization', 'Bearer ' + Token)
```

## THttp

### Prepared requests

Use `Http.Prepare` to inspect or change a request before it leaves your
program. Only `Send` or `TrySend` opens a connection. A `TPreparedRequest`
owns its data and needs no `Free`. Assign it to another variable to make
an independent copy.

#### Try it locally

Start `python tests/http_fixture.py` in the repository root. Save this
program there as `prepared_demo.pas`.

```pascal
program prepared_demo;

{$mode objfpc}{$H+}

uses Request;

var
  Original, Draft: TPreparedRequest;
  R: TResponse;
begin
  Original := Http.Prepare('post', 'http://127.0.0.1:18080/post',
    '{"name":"Ada"}', 'application/json', [], [KV('team', 'red fox')]);
  Draft := Original;
  Draft.SetHeader('X-Trace', 'preview');
  Draft.Body := '{"name":"Grace"}';
  WriteLn(Draft.Method, ' ', Draft.URL);
  WriteLn('Body bytes: ', Draft.HeaderValue('Content-Length'));
  R := Http.Send(Draft);
  R.RaiseForStatus;
  WriteLn('Received: ', R.JSON.GetPath('json.name').AsString);
  WriteLn('Original: ', Original.Body);
end.
```

Compile with `fpc -Fusrc prepared_demo.pas`. Run `.\prepared_demo.exe`
on Windows or `./prepared_demo` on Linux and macOS.

```text
POST http://127.0.0.1:18080/post?team=red%20fox
Body bytes: 16
Received: Grace
Original: {"name":"Ada"}
```

#### Build and edit

Both `Http` and [`Session`](Request.Session.md#prepared-requests) accept
these forms. As with `Get`, headers come before query parameters.

```pascal
P := Http.Prepare('GET', URL);
P := Http.Prepare('GET', URL, [KVBearer(Token)]);
P := Http.Prepare('GET', URL, Headers, Params);
P := Http.Prepare('POST', URL, EncodeFormFields([KV('q', 'red fox')]));
P := Http.Prepare('POST', URL, Data, 'application/json');
P := Http.Prepare('PATCH', URL, Data, 'application/json', Headers, Params);
```

| Edit | Effect |
| --- | --- |
| `P.Method := 'put'` | Stores `PUT`. The body stays unchanged. |
| `P.URL := NewURL` | Replaces the entire URL, including its query. Use an absolute HTTP or HTTPS URL. |
| `P.HeaderNames` and `P.HeaderValue(Name)` | Inspect the headers. A missing value reads as `''`. |
| `P.SetHeader(Name, Value)` | Replaces a header case-insensitively. The last value wins. |
| `P.RemoveHeader(Name)` | Removes a header, including a default. Removing `Authorization` also clears Digest credentials. |
| `P.Body := Data` | Keeps the content type and updates the byte count. Assigning `''` sets an explicit zero-byte body. |
| `P.SetBody(Data, ContentType)` | Replaces both. An empty content type removes that header. |
| `P.ClearBody` | Removes the body and its content type. `P.HasBody` becomes `False`. |

An omitted or empty body in `Prepare` starts with `HasBody = False`.
A nonempty body defaults to `application/x-www-form-urlencoded`.
Use `PostMultipart` for file uploads. Prepared bodies are held in memory.

The transport supplies `Host` and handles framing. `Content-Length` reflects
the current body size. Setting `Host`, `Content-Length` or `Transfer-Encoding`
raises `ERequestError`, as do invalid method or header tokens, line breaks in
headers and URL credentials. Prepare a new request when changing origin
(scheme, host or port), or when changing paths with a `Cookie` header.
This keeps captured credentials and cookies within their intended scope.

#### Send and reuse

```pascal
R := Http.Send(P);             // Current redirect policy
R := Http.Send(P, False);      // Stop at the first redirect
Attempt := Http.TrySend(P);    // TRequestResult
```

Each call sends the initial request again. A redirect or Digest challenge
can change the next exchange without changing `P`. Sending a POST twice
can create two records. `TrySend` catches send failures, including an
uninitialized request. Any HTTP status counts as a received response.
Validation errors from `Prepare` and edits occur before `TrySend`.

Treat a prepared request as sensitive. Its URL, body, cookies and
authorization header may contain secrets. Digest credentials stay private
and the client computes the Digest header during the exchange.

### GET

Parameters are inserted before a URL fragment and appended to any existing
query. For instance, `GetWithParams('/items?page=1#top', [KV('q', 'a b')])`
on a session sends `/items?page=1&q=a%20b`. The fragment stays local.

```pascal
Http.Get(URL)
Http.Get(URL, AllowRedirects)
Http.Get(URL, Headers)
Http.Get(URL, Headers, Params)
Http.Get(URL, Headers, Params, AllowRedirects)
Http.GetWithParams(URL, Params)
```

Examples:

```pascal
Response := Http.Get('https://api.example.com/users');

Response := Http.GetWithParams('https://api.example.com/search', [
  KV('q', 'free pascal'),
  KV('page', '2')
]);

Response := Http.Get('https://api.example.com/search',
  [KV('Authorization', 'Bearer ' + Token)],
  [KV('q', 'free pascal')]);
```

### POST

Use `Post` for a body that is already encoded:

```pascal
Http.Post(URL, Body)
Http.Post(URL, Body, Headers)
Http.Post(URL, Body, Headers, Params)
```

When `Body` is not empty and no content type was supplied, `Post` uses
`application/x-www-form-urlencoded`.

### Form POST

Use `PostForm` to let Request-FP encode form fields:

```pascal
Http.PostForm(URL, Fields)
Http.PostForm(URL, Fields, Headers)
Http.PostForm(URL, Fields, Headers, Params)
```

```pascal
Response := Http.PostForm('https://api.example.com/login', [
  KV('email', 'ada@example.com'),
  KV('password', Password)
]);
```

Names and values are percent-encoded as UTF-8.

### JSON POST

`PostJSON` accepts either a JSON string or `TJSONData` and sets
`Content-Type: application/json`.

```pascal
Http.PostJSON(URL, JSON)
Http.PostJSON(URL, JSON, Headers)
Http.PostJSON(URL, JSON, Headers, Params)
```

```pascal
Response := Http.PostJSON(
  'https://api.example.com/users',
  '{"name":"Ada"}'
);
```

Passing a JSON object does not transfer ownership. The caller remains
responsible for freeing it:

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

Passing `nil` in place of `TJSONData` raises `ERequestError`.

### PUT, PATCH, DELETE, and HEAD

```pascal
Http.Put(URL, Body)
Http.Put(URL, Body, Headers)
Http.Put(URL, Body, Headers, Params)

Http.Patch(URL, Body)
Http.Patch(URL, Body, Headers)
Http.Patch(URL, Body, Headers, Params)

Http.Delete(URL)
Http.Delete(URL, Headers)
Http.Delete(URL, Headers, Params)

Http.Head(URL)
Http.Head(URL, Headers)
Http.Head(URL, Headers, Params)
```

- `Put` and `Patch` send `application/x-www-form-urlencoded` for a non-empty
  body unless you pass a `Content-Type` header.
- `Head` returns status and headers; `Text` is empty.

For JSON, use `PutJSON` and `PatchJSON` (string or `TJSONData`, optional
`Headers`, plus `TryPutJSON` / `TryPatchJSON`):

```pascal
Http.PutJSON(URL, '{"name":"Ada"}');
Http.PatchJSON(URL, Body);  // TJSONData; you keep ownership
```

### Authentication

```pascal
Http.Get(URL, [KVBearer(Token)]);
Http.Get(URL, [KVBasic('user', 'secret')]);
```

A change of scheme, host or effective port during a redirect drops explicit
`Authorization` and `Cookie` headers. Other custom headers can follow the
redirect. Avoid putting credentials in them. See [server identity](SSL-HTTPS-GUIDE.md#server-identity)
before using authentication over HTTPS.

### Digest authentication

Pass `KVDigest(UserName, Password)` in the **headers** array. The helper
keeps the credentials separate from the header text. The first request
goes out without an `Authorization` header. If the server challenges it,
Request-FP computes a response for the method and exact request target.

```pascal
Response := Http.Get(URL, [KVDigest(UserName, Password)]);
if Response.StatusCode = 401 then
  WriteLn('Check credentials and the server challenge.');
```

Use HTTPS for real credentials. [HTTP Digest](https://www.rfc-editor.org/rfc/rfc7616.html#section-5)
does not encrypt traffic. It needs [OpenSSL](SSL-HTTPS-GUIDE.md) even on
plain HTTP. Keep credentials out of the URL and use one authentication
method per request. User names must be nonempty and cannot contain a colon
or control characters.

| Server challenge | What Request-FP does |
| --- | --- |
| SHA-512-256, SHA-256 or MD5 | Prefers them in that order. Supports each `-sess` variant. An omitted algorithm means legacy MD5. |
| `qop="auth,auth-int"` | Chooses `auth`. Legacy challenges without `qop` also work. |
| `stale=true` with a fresh nonce | Allows one extra attempt with the replacement nonce. |
| Wrong password, malformed challenge, `auth-int` only or `userhash=true` | Returns the final `401` and its body. There is no fallback to Basic. |

`TryGet` reports `Success = True` for a received `401`. Check
`Response.OK` for HTTP success. Answering a challenge can resend the
request body, including a POST. It consumes neither a transport retry nor
a redirect. A redirect to another origin disables Digest for the rest of
the chain. Proxy credentials belong in [`SetProxy`](#proxy).

#### Try Digest locally

Start `python tests/http_fixture.py` from the repository root. Save this
as `digest_demo.pas` there. The credentials below work only with the test
server. A [session](Request.Session.md#digest-authentication) remembers
the challenge for the second call.

```pascal
program digest_demo;

{$mode objfpc}{$H+}

uses Request, Request.Session;

var
  Session: THttpSession;
  R: TResponse;
begin
  Session.SetBaseURL('http://127.0.0.1:18080');
  Session.SetDigestAuth('alice', 'test-password');
  R := Session.Get('/digest-auth');
  R.RaiseForStatus;
  WriteLn(R.StatusCode, '  ', R.Text);
  R := Session.Post('/digest-auth', 'name=Ada');
  R.RaiseForStatus;
  WriteLn(R.StatusCode, '  ', R.Text);
end.
```

Compile with `fpc -Fusrc digest_demo.pas`. Run `.\digest_demo.exe` on
Windows or `./digest_demo` on Linux and macOS. The fixture echoes the
nonce count followed by the request body.

```text
200  00000001:
200  00000002:name=Ada
```

### Proxy

`Http` and [`THttpSession`](Request.Session.md#proxy) read the process
environment by default. Set the variables before launching your program.
Existing calls such as `Http.Get(URL)` need no changes.

| Variable | Applies to | Example |
| --- | --- | --- |
| `HTTP_PROXY` | HTTP destinations | `http://proxy.local:3128` |
| `HTTPS_PROXY` | HTTPS destinations through CONNECT | `http://proxy.local:3128` |
| `NO_PROXY` | Destinations that should connect directly | `localhost,127.0.0.1,.internal.example` |

The variable name describes the **destination**. Both variables take
an HTTP proxy. A missing variable means a direct connection for that
scheme. Request-FP checks each redirect destination separately.

**PowerShell**

```powershell
$env:HTTP_PROXY = 'http://proxy.local:3128'
$env:HTTPS_PROXY = 'http://proxy.local:3128'
$env:NO_PROXY = 'localhost,127.0.0.1,.internal.example'
```

**Linux and macOS**

```sh
export HTTP_PROXY=http://proxy.local:3128
export HTTPS_PROXY=http://proxy.local:3128
export NO_PROXY=localhost,127.0.0.1,.internal.example
```

Lowercase names work too. On Linux and macOS a lowercase value takes
precedence, even when empty. Windows treats variable names as
case-insensitive. As a [CGI precaution](https://docs.python.org/3/library/urllib.request.html#urllib.request.getproxies),
Request-FP ignores uppercase `HTTP_PROXY` when `REQUEST_METHOD` is set.
On Windows this also covers `http_proxy`.

#### Bypass rules

Separate `NO_PROXY` entries with commas. Spaces around entries are fine.
Matching uses the URL host without resolving DNS.

| Entry | Connects directly to |
| --- | --- |
| `example.org` or `.example.org` | `example.org` and its subdomains, excluding `notexample.org` |
| `example.org:443` | The same hosts on port 443, including the default HTTPS port |
| `127.0.0.1`, `::1` or `[::1]:8080` | A matching IP literal, optionally restricted by port |
| `10.0.0.0/8` | IPv4 addresses in that network |
| `*` | Every destination |

#### Choose a proxy in code

An explicit `SetProxy` applies to both schemes and overrides `NO_PROXY`
as well as the proxy variables. Clearing it restores automatic lookup
unless you disabled it.

```pascal
Http.SetProxy('proxy.local', 3128);
try
  Response := Http.Get('https://api.example.com/health');
  Response.RaiseForStatus;
finally
  Http.SetProxy('', 0);
end;
```

For a direct connection, clear any explicit proxy and disable environment
lookup. Use this when the process inherits settings you do not trust.

```pascal
Http.SetProxy('', 0);
Http.SetTrustEnv(False);
try
  Response := Http.Get(URL);
finally
  Http.SetTrustEnv(True);
end;
```

`Http.GetTrustEnv` returns the current setting. Sessions have their own
[`TrustEnv` setting](Request.Session.md#proxy).

Use a bare hostname or IPv4 address and a port from 1 to 65535 with
`SetProxy`. Environment values accept `http://host:port` or `host:port`
and default to port 80. For Basic authentication use
`http://user:password@host:port` and percent-encode reserved characters
in credentials. Keep secrets out of source control and shell history.

The connection to the proxy uses plain HTTP. TLS connections to the proxy
itself and SOCKS proxies are unsupported. An invalid selected environment
value raises `EProxyError` without echoing the value or silently connecting
directly. A bypassed destination ignores the proxy value. An invalid
`SetProxy` call leaves the previous configuration in place.

| Destination | What happens |
| --- | --- |
| `http://` | The proxy receives the full HTTP request, including the URL and body. |
| `https://` | The proxy receives a [CONNECT](https://www.rfc-editor.org/rfc/rfc9110.html#section-9.3.6) request with the destination host and port. Request-FP then verifies the [destination's certificate and name](SSL-HTTPS-GUIDE.md#https-through-an-http-proxy) before sending the application request. |

**Proxy authentication.** Supply the optional username and password to
`SetProxy`. For HTTPS these credentials go only on CONNECT. Request-FP
removes any manually supplied `Proxy-Authorization` header from requests
to the destination. Keep API credentials in the usual request headers.

```pascal
Http.SetProxy('proxy.local', 3128, ProxyUser, ProxyPassword);
Response := Http.Get(URL, [KVBearer(ApiToken)]);
```

Use a trusted network for [Basic proxy authentication](https://www.rfc-editor.org/rfc/rfc7617.html#section-4).
The proxy receives these credentials before TLS starts. Basic encoding
provides no encryption.

**If the tunnel fails**, Request-FP never falls back to a direct connection.
A proxy refusal or malformed reply raises `EProxyError`. A `Try*` call
returns `Success = False`, status zero and an error message. A CONNECT
status of 407 means the proxy needs valid credentials. A 403 typically
means the proxy policy blocked the destination or port. An HTTP 403 from
the destination after CONNECT succeeds is a normal `TResponse`.

#### Try environment settings locally

Start `python tests/http_fixture.py` at the repository root. In a fresh
terminal with no other proxy variables, save this as `env_demo.pas` and
compile it with `fpc -Fusrc env_demo.pas`.

```pascal
program env_demo;

{$mode objfpc}{$H+}

uses Request;

procedure ShowTarget(const URL: string);
var
  R: TResponse;
begin
  R := Http.Get(URL);
  R.RaiseForStatus;
  WriteLn(R.JSON.GetPath('target').AsString);
end;

begin
  ShowTarget('http://example.invalid/proxy-echo');
  ShowTarget('http://127.0.0.1:18080/proxy-echo');
end.
```

Run in PowerShell or a Unix shell.

```powershell
$env:HTTP_PROXY = 'http://127.0.0.1:18080'
$env:NO_PROXY = '127.0.0.1'
.\env_demo.exe
```

```sh
HTTP_PROXY=http://127.0.0.1:18080 NO_PROXY=127.0.0.1 ./env_demo
```

The fixture acts as both proxy and origin. It receives the full URL
when forwarding the first request and only the path for the direct call.

```text
http://example.invalid/proxy-echo
/proxy-echo
```

#### Try a tunnel locally

The test harness starts a loopback proxy and HTTPS server and gives the
program a temporary CA file. Only this proxy can resolve `origin.invalid`.
Save the following as `proxy_demo.pas` at the repository root.

```pascal
program proxy_demo;

{$mode objfpc}{$H+}

uses SysUtils, Request, Request.Session;

var
  Session: THttpSession;
  R: TResponse;
begin
  Session.SetProxy('127.0.0.1', StrToInt(GetEnvironmentVariable('REQUEST_FP_TEST_PROXY')));
  Session.SetCABundle(GetEnvironmentVariable('REQUEST_FP_TEST_CA'));
  Session.SetBaseURL('https://origin.invalid:' + GetEnvironmentVariable('REQUEST_FP_TEST_TLS_DNS'));
  R := Session.Get('/health');
  R.RaiseForStatus;
  WriteLn(R.StatusCode, '  ', R.Text);
end.
```

Compile with `fpc -Fusrc proxy_demo.pas`. With Python and OpenSSL 3 on
your PATH, run `python tests/with_tls.py .\proxy_demo.exe` on Windows or
`python3 tests/with_tls.py ./proxy_demo` on Linux and macOS.

```text
200  ok
```

### Timeout

```pascal
Http.SetTimeout(10000); // milliseconds, all stateless requests
WriteLn(Http.GetTimeout);
```

The default is 30000. `0` waits forever. It is the I/O timeout.

The connect timeout is separate (default 3000 ms; `0` uses the system
default). Both raise `ETimeoutError`:

```pascal
Http.SetConnectTimeout(5000);
WriteLn(Http.GetConnectTimeout);
```

### Multipart POST

```pascal
Http.PostMultipart(URL, Fields, Files)
Http.PostMultipart(URL, Fields, Files, Headers)
Http.PostMultipart(URL, Fields, Files, Headers, Params)
```

Each item in `Files` maps a multipart field name to a local file path:

```pascal
Response := Http.PostMultipart('https://api.example.com/upload',
  [KV('description', 'profile photo')],
  [KV('file', 'avatar.png')]);
```

- Each file's `Content-Type` comes from its extension (for example
  `image/png`, `application/pdf`); unknown extensions use
  `application/octet-stream`.
- Quotes and line breaks in field names and filenames are percent-encoded.
- A file that cannot be opened raises `ERequestError`.
- Files are streamed from disk while sending, so large uploads use little
  memory. They are opened before the request starts and closed when it ends.

### Redirects

`Http` and `THttpSession` follow up to 16 redirects by default, including
for HEAD and downloads. Read `Response.URL` for the final address. To see
how you got there, walk `Response.History` from oldest to newest.

Try this with the [local server](getting-started.md#1-start-the-local-server).
Save it as `redirects.pas` and compile it with `fpc -Fusrc redirects.pas`.

```pascal
program redirects;

{$mode objfpc}{$H+}

uses Request;

var
  R: TResponse;
  Hop: TRedirect;
begin
  R := Http.Get('http://127.0.0.1:18080/redirect/2');
  for Hop in R.History do
    WriteLn(Hop.StatusCode, '  ', Hop.Method, ' ', Hop.URL);
  WriteLn(R.StatusCode, '  ', R.URL, '  ', R.Text);
end.
```

```text
302  GET http://127.0.0.1:18080/redirect/2
302  GET http://127.0.0.1:18080/redirect/1
200  http://127.0.0.1:18080/health  ok
```

Each `TRedirect` stores the request's `Method` and `URL`, the response's
`StatusCode`, the original `Location` header and the resolved `NextURL`.
For example, the first hop above has `Location = '1'` and
`NextURL = 'http://127.0.0.1:18080/redirect/1'`. History excludes the final
response and intermediate bodies. A direct response has an empty history.
URLs can contain sensitive query parameters. Redact them before logging.

**Inspect a redirect.** Pass `False` to `Get` or `TryGet` to stop at the
first response. Its headers and body are available as usual.

```pascal
R := Http.Get(URL, False);
if R.IsRedirect then
  WriteLn(R.HeaderValue('Location'));

// Headers and query parameters work with the same per-call override.
R := Http.Get(URL, [KV('Accept', 'text/plain')], [KV('page', '1')], False);
```

For a stopped 302, `TryGet` returns `Success = True` and `OK = False`.
`IsRedirect` requires a status in the table below and a non-empty
`Location`. A missing or empty location ends the chain.

**Set a policy for all methods.** `Http.SetRedirects` affects subsequent
stateless requests. [Sessions](Request.Session.md#redirects) have their own
settings. Passing a Boolean to `Get` or `TryGet` overrides only the follow
setting for that call.

```pascal
Http.SetRedirects(True, 5);  // allow at most five hops
Http.SetRedirects(False);    // return the first response
Http.SetRedirects(True);     // restore the default of 16
```

`Http.GetAllowRedirects` and `Http.GetMaxRedirects` report the settings.
Limits range from 0 to 255. With following enabled, a limit of zero raises
`ETooManyRedirects` on the first redirect. Exceeding the limit never
triggers a retry. A `Try*` call returns `Success = False`, status zero and
the error message. If a network or status retry occurs, history describes
only the final attempt.

| Status | Next request |
| --- | --- |
| 301 | POST becomes GET. Other methods keep their body and method. |
| 302, 303 | HEAD stays HEAD. Other methods use GET without a body. |
| 307, 308 | Keep the method and replay the body, including uploads. |

Switching to GET removes `Content-Type`, `Content-Length` and `Transfer-Encoding`.
A change of scheme, host or effective port drops explicit `Authorization`
and `Cookie` headers. HTTPS downgrades are refused. A 307 or 308 can send
your upload to another origin. Disable redirects before sending sensitive
data if you need to inspect the target.

### Response compression

`Http` and `THttpSession` send `Accept-Encoding: gzip, deflate` by default.
Read the response as usual. Request-FP decompresses the body before you
read `Text`, `JSON` or `Bytes`, including on HTTP error responses.

Try this with the [local server](getting-started.md#1-start-the-local-server).
Save it as `compression.pas` and compile with `fpc -Fusrc compression.pas`.

```pascal
program compression;

{$mode objfpc}{$H+}

uses Request;

var
  R: TResponse;
begin
  R := Http.Get('http://127.0.0.1:18080/gzip');
  R.RaiseForStatus;
  WriteLn('Encoding   ', R.HeaderValue('Content-Encoding'));
  WriteLn('Body       ', R.Text);
  WriteLn('Message    ', R.JSON.GetPath('message').AsString);
end.
```

```text
Encoding   gzip
Body       {"message":"hello"}
Message    hello
```

Try `/deflate` in place of `/gzip`. The encoding changes and the message stays
the same. Headers always describe what the server sent. For a compressed
response, `Content-Length` is the compressed size and `Length(R.Bytes)` is
the size after decoding.

**Requesting an uncompressed response.** A header you supply takes precedence.

```pascal
R := Http.Get(URL, [KV('Accept-Encoding', 'identity')]);
```

The server chooses the representation. Even if it ignores the preference,
Request-FP follows the response's `Content-Encoding`. It recognizes `gzip`,
`x-gzip`, zlib-wrapped `deflate` and legacy raw DEFLATE. A `.gz` file served
as `application/gzip` without content encoding remains a gzip file. If any
coding is unknown, the entire encoded body passes through unchanged.

**Limits and failures.** Request-FP decodes up to five layers in reverse
order. Buffered decoded bodies, including error bodies, are limited to
64 MiB. Use `Download` or `GetToStream` for larger successful responses.
A corrupt or incomplete compressed stream or a decoding limit raises
`EContentDecodingError`. This failure is never retried. A `Try*` call instead
returns `Success = False`, status zero and the message in `Error`.

### Response text

Read `R.Text` for UTF-8 text and `R.Encoding` for the source charset.
`R.JSON` and `R.TryJSON` use the same text, including for HTTP error bodies.

Try the [local server](getting-started.md#1-start-the-local-server) with
this program. Save it as `response_text.pas` and compile it with
`fpc -Fusrc response_text.pas`.

```pascal
program response_text;

{$mode objfpc}{$H+}

uses Request;

var
  R: TResponse;
begin
  R := Http.Get('http://127.0.0.1:18080/latin1');
  R.RaiseForStatus;
  WriteLn(R.Encoding, ' -> UTF-8');
  WriteLn(R.Text);
  WriteLn(Length(R.Bytes), ' body bytes, ', Length(R.Text), ' UTF-8 bytes');
end.
```

```text
iso-8859-1 -> UTF-8
café
4 body bytes, 5 UTF-8 bytes
```

The letter `é` takes one byte in Latin-1 and two in UTF-8. Use `Bytes`,
`SaveToFile`, `SaveToStream` or a [streaming download](#downloads-and-streaming)
to keep the original bytes after HTTP decompression.

**Correcting a server's charset.** Set the encoding on the individual
response. The headers and bytes stay intact, so no second request is needed.

```pascal
R.Encoding := 'windows-1252';
WriteLn(R.Text);
R.Encoding := '';  // return to automatic detection
```

Set the encoding **before** borrowing a JSON value. Assigning `Encoding`
releases the previous JSON tree. An unsupported override raises
`ERequestError` and leaves the response unchanged.

**Automatic detection** uses the first matching rule below.

| Signal | Interpretation |
| --- | --- |
| Unsupported HTTP content coding or unlabelled `application/octet-stream` | `Encoding` is empty and `Text` passes the bytes through |
| Unicode byte-order mark | UTF-8, UTF-16 or UTF-32. The mark is removed from text |
| Recognized `charset` in `Content-Type` | The declared charset, including quoted names |
| `application/json` or a `+json` type | UTF-8, or UTF-16/32 when the opening bytes indicate it |
| Valid UTF-8, including ASCII | UTF-8 |
| Other `text/*` or missing media type | Windows-1252 |
| Other binary data | Bytes pass through unchanged |

An unknown charset in a response header is ignored. The Windows-1252
fallback is a guess. If you know the source charset, you can override it.
Invalid sequences in the selected encoding become `�` (U+FFFD).

Supported names include UTF-8, UTF-16, UTF-32, US-ASCII, ISO-8859-1 through
11 and 13 through 16, Windows-1250 through 1258, KOI8-R and KOI8-U.
For UTF-16 and UTF-32 you can specify `LE` or `BE` explicitly. Without
a byte-order mark or suffix, these two names select little-endian.
Common aliases such as `utf8`, `latin1` and `cp1252` work too.

### Streaming chunks and lines

Use `IterContent` for binary data and `IterLines` for logs, event streams or
line-delimited JSON. Both start a GET and call your function as data arrives.
The call waits for each callback to return before reading more data. There
is no worker thread or response handle to close.

Start the [local server](getting-started.md#1-start-the-local-server).
Save this as `stream_feed.pas` in the repository root and compile it with
`fpc -Fusrc stream_feed.pas`. Run `.\stream_feed.exe` on Windows or
`./stream_feed` on Linux and macOS.

```pascal
program stream_feed;

{$mode objfpc}{$H+}

uses SysUtils, Request;

const
  Base = 'http://127.0.0.1:18080';

var
  Received: Int64;
  R: TResponse;

function CountBytes(const Chunk: TBytes): Boolean;
begin
  Inc(Received, Length(Chunk));
  Result := True;
end;

function ShowLine(const Line: string): Boolean;
begin
  WriteLn('[', Line, ']');
  Result := Line <> 'gamma';
end;

begin
  Received := 0;
  R := Http.IterContent(Base + '/stream-bytes/10003', @CountBytes, 4096);
  R.RaiseForStatus;
  WriteLn(Received, ' bytes');

  R := Http.IterLines(Base + '/stream-lines', @ShowLine);
  R.RaiseForStatus;
  if R.Stopped then WriteLn('Stopped at gamma');
end.
```

The brackets make the blank line visible. The server splits both a CRLF
and the two UTF-8 bytes of `é` across HTTP chunks. See [how the reader
joins the pieces](how-it-works.md#streaming-responses).

```text
10003 bytes
[alpha]
[]
[café]
[gamma]
Stopped at gamma
```

| Method | Callback receives | Optional third argument |
| --- | --- | --- |
| `IterContent` | A nonempty `TBytes` array you can keep | `ChunkSize` caps each delivery at 8192 bytes by default. Smaller chunks can arrive at any time. |
| `IterLines` | A byte string without its LF, CRLF or CR terminator | `MaxLineBytes` limits one line to 1 MiB by default, excluding the terminator. |

Both limits must be positive. Exceeding the line limit raises `ERequestError`.
Use a function or an object method with the signature shown above. Return
`True` to continue or `False` to stop. `R.Stopped` records that choice, while
`R.OK` describes the HTTP status.

- **Body bytes.** Gzip and deflate are decompressed as usual. Neither method
  converts character encodings. Use `IterLines` for UTF-8 or other encodings
  with single-byte CR and LF. Use `IterContent` for UTF-16 or binary formats.
- **Line endings.** Blank lines are preserved. A final line without a
  terminator arrives after a successful transfer. An empty body produces no
  callbacks, and a trailing newline adds no extra line.
- **Response.** Only the final 2xx body reaches the callback. Its `R.Text`
  and `R.Bytes` are empty. Headers, status, URL and redirect history remain
  available. Other statuses keep the body in `R.Text` as usual.
- **Partial results.** A late network or checksum failure can occur after
  delivery. Request-FP never replays delivered data. Stopping early skips
  validation of the remaining body. Use [Download](#downloads-and-streaming)
  if a file must appear only after the whole transfer succeeds.

### Downloads and streaming

`Download` and `GetToStream` write the body as it arrives, so large files
never sit in memory:

```pascal
Http.Download(URL, FilePath)
Http.Download(URL, FilePath, OnProgress)
Http.Download(URL, FilePath, Headers, Params)
Http.Download(URL, FilePath, Headers, Params, OnProgress)

Http.GetToStream(URL, Stream)                 // same four forms
```

```pascal
procedure ShowProgress(Received, Total: Int64);
begin
  if Total > 0 then
    Write(#13, Received * 100 div Total, '%');
end;

Response := Http.Download('https://example.com/big.zip', 'big.zip',
  @ShowProgress);
if not Response.OK then
  WriteLn('Failed: ', Response.StatusCode, ' ', Response.Text);
```

- Only a 2xx body is saved. Each download uses a unique sibling named
  `FilePath.<id>.part` and replaces the destination in one rename after
  completion. A failed replacement leaves the original file in place.
- Any other status leaves `FilePath` (or `Stream`) untouched and puts the
  error body in `Response.Text`. On a 2xx, `Response.Text` is empty.
- A progress callback can be a procedure or method with the signature
  `procedure(Received, Total: Int64)`. `Received` counts decoded bytes written.
  `Total` is `-1` during decompression or when no `Content-Length` is available.
- Raise an exception in `OnProgress` to cancel; the partial file is deleted.
- A short fixed-length 2xx transfer raises `ENetworkError`. Request-FP
  compares the wire length before decompression. A decoding failure also
  discards the partial file and preserves any existing destination.
- `GetToStream` writes at the stream's current position. If a transfer fails,
  bytes already written stay in the stream.
- `TryDownload` and `TryGetToStream` take the same arguments and return
  `TRequestResult`.

## Exception-free methods

The `Try*` methods return `TRequestResult` rather than allowing request
exceptions to escape:

```pascal
Http.TryGet(URL)
Http.TryGet(URL, Headers)
Http.TryGet(URL, Headers, Params)
Http.TryGetWithParams(URL, Params)

Http.TryPost(URL, Body)
Http.TryPost(URL, Body, Headers)
Http.TryPost(URL, Body, Headers, Params)

Http.TryPostForm(URL, Fields)
Http.TryPostForm(URL, Fields, Headers)
Http.TryPostForm(URL, Fields, Headers, Params)

Http.TryPostJSON(URL, JSON)
Http.TryPostJSON(URL, JSON, Headers)
Http.TryPostJSON(URL, JSON, Headers, Params)

Http.TryPut(URL, Body)
Http.TryPut(URL, Body, Headers)
Http.TryPut(URL, Body, Headers, Params)

Http.TryPatch(URL, Body)
Http.TryPatch(URL, Body, Headers)
Http.TryPatch(URL, Body, Headers, Params)

Http.TryDelete(URL)
Http.TryDelete(URL, Headers)
Http.TryDelete(URL, Headers, Params)

Http.TryHead(URL)
Http.TryHead(URL, Headers)
Http.TryHead(URL, Headers, Params)

Http.TryPostMultipart(URL, Fields, Files)
Http.TryPostMultipart(URL, Fields, Files, Headers)
Http.TryPostMultipart(URL, Fields, Files, Headers, Params)
```

`TryPostJSON` accepts both JSON strings and `TJSONData`.

Example:

```pascal
Result := Http.TryGet('https://api.example.com/users/42');
if Result.OK then
  WriteLn(Result.Response.Text)
else if not Result.Success then
  WriteLn(Result.Error)
else
  WriteLn('HTTP status: ', Result.Response.StatusCode);
```

`Success` and `OK` answer different questions:

- `Result.Success` is true when the HTTP exchange completed. A 404 response is
  still a completed exchange.
- `Result.OK` is true when the exchange completed and the response status is
  in the 200..299 range.

## TResponse

### Members

```pascal
StatusCode: Integer
URL: string
History: TRedirectHistory
Stopped: Boolean
Encoding: string
Text: string
JSON: TJSONData
OK: Boolean

function TryJSON(out Value: TJSONData): Boolean;
function HeaderValue(const Name: string): string;
function HeaderValues(const Name: string): TStringArray;
function HeaderNames: TStringArray;
function IsSuccessStatus: Boolean;
function IsRedirect: Boolean;
procedure RaiseForStatus;
procedure SaveToFile(const FilePath: string);
procedure SaveToStream(Stream: TStream);
function Bytes: TBytes;
```

- [`URL`, `History` and `IsRedirect`](#redirects) describe the final URL,
  the hops followed and whether this response points to a new location.
- [`Stopped`](#streaming-chunks-and-lines) is true when a streaming callback
  returned `False`.
- [`Encoding` and `Text`](#response-text) expose the source charset and
  the decoded UTF-8 string. Assign `Encoding := ''` to restore detection.
- `JSON` lazily parses `Text`. An empty body returns `nil`; a non-empty invalid
  body raises `ERequestError` with a `JSON Parse Error` prefix.
- `TryJSON` returns the same parsed object through `Value`. For an empty body
  or a parse error it returns `False` and sets `Value` to `nil`. A JSON literal
  `null` parses successfully with type `jtNull`.
- `OK` and `IsSuccessStatus` are true for HTTP status 200 through 299.
- `HeaderValue` performs a case-insensitive response-header lookup and returns
  an empty string when the header is absent (first value if repeated).
- `HeaderValues` returns every value of a repeated header such as
  `Set-Cookie`; `HeaderNames` lists header names once each, in order.
- `RaiseForStatus` raises `ERequestError` for a status outside 200..299.
- `SaveToFile`, `SaveToStream` and `Bytes` preserve the body bytes after
  [content decoding](#response-compression), without text conversion.

The response owns the value returned by `JSON`. Do not free that value or a
child obtained with `FindPath`. Both become invalid when you assign
`Encoding`, replace the response or let it leave scope.

```pascal
// Add fpjson to uses and declare Data, Name: TJSONData.
if Response.TryJSON(Data) then
begin
  Name := Data.FindPath('user.name');
  if Assigned(Name) and (Name.JSONType = jtString) then
    WriteLn(Name.AsString);
end;
```

## TRequestResult

```pascal
Success: Boolean
Response: TResponse
Error: string
OK: Boolean
```

When `Success` is false, `Error` contains the caught exception message and
`Response.StatusCode` is zero.

## Error policy

Stateless methods separate transport success from HTTP status:

- Network, TLS, timeout, and request failures raise `ERequestError`:
  - `ETimeoutError` for a connect timeout or an I/O timeout;
  - `ECertificateError` for a failed certificate, name or CA bundle check;
  - `ENetworkError` (parent of both) for other connection, DNS,
    socket, or TLS failures;
  - `EContentDecodingError` for invalid compressed data or a decoding limit
  - `ETooManyRedirects` when following another redirect would exceed the limit
  - `EProxyError` for invalid [proxy settings](#proxy) or a rejected or malformed CONNECT response
  - plain `ERequestError` for other request errors.
- A server response such as 404 or 500 is returned as `TResponse`.
- Call `Response.RaiseForStatus` if your application wants non-2xx responses
  to raise.
- Use a `Try*` method when request exceptions should be captured in a result.
- A connection closed without any response or a short fixed-length 2xx
  body raises `ENetworkError` after any applicable retries.

## Retries

Requests are retried automatically, so short outages and rate limits often
go unnoticed:

- **Methods** include GET, HEAD, PUT and DELETE. POST and PATCH skip
  transport retries because repeating them can duplicate an action.
  [Digest authentication](#digest-authentication) and [redirects](#redirects)
  can still resend a request body.
- **When:** network errors excluding timeouts and certificate failures, `429 Too Many Requests`, and
  `503 Service Unavailable`.
- **How often:** 2 retries; waits 250 ms, then 500 ms.
- **Retry-After:** honoured, in seconds or as a date. If it is longer than
  the timeout, the 429/503 response is returned without waiting.
- **Streaming:** retries stop when delivery to a stream or callback begins.
- After the last retry, the final response is returned (or the error raised).

```pascal
Http.SetRetry(5, 100);  // 5 retries: 100, 200, 400, 800, 1600 ms
Http.SetRetry(0, 0);    // disable
WriteLn(Http.GetRetryCount, ' retries, first delay ', Http.GetRetryDelay, ' ms');
```

Each retry starts at the original URL with the original request headers.
It does not forward headers or cookies from the last redirect target back
to the first server. Sessions have their own `Session.SetRetry` with the
same defaults.

## HTTPS

Certificate and hostname verification are enabled automatically. HTTPS
redirects must stay on HTTPS. A verification failure raises
`ECertificateError` or returns a failed `TRequestResult` for `Try*` calls.

To use a private CA for all stateless calls, configure it during startup.

```pascal
Http.SetCABundle('company-roots.pem');
WriteLn(Http.GetCABundle);
Http.SetCABundle('');  // restore platform trust
```

A non-empty path replaces the default roots. For a single internal service,
use a [dedicated session](Request.Session.md#https-trust) instead.

### Client certificates

For [mutual TLS](SSL-HTTPS-GUIDE.md#mutual-tls), prefer a
[session scoped to one service](Request.Session.md#client-certificates).
`Http.SetClientCertificate` configures **all stateless HTTPS calls**.
Configure it before starting worker threads. A redirect to another
origin drops the identity for the rest of the redirect chain.

```pascal
Http.SetClientCertificate('client-chain.pem', 'client.key');
try
  Response := Http.Get(URL);
  Response.RaiseForStatus;
finally
  Http.SetClientCertificate('');
end;
```

Pass a single path for a combined PEM file. The private key must be
unencrypted. The files load on connection. Missing or invalid files
raise `ECertificateError`. `TryGet` returns `Success = False` with status
zero. Server trust and hostname checks still apply.

### OpenSSL setup

Request-FP uses FPC's OpenSSL support. On Windows, it automatically works
around FPC 3.2.2's DLL-name issue by selecting the standard OpenSSL 3 names
first while retaining FPC's OpenSSL 1.1 fallback. The installed DLL
architecture must still match the executable.

OpenSSL loads on the first HTTPS request or when answering a Digest
challenge. Call `EnsureSSL` at startup to check availability. It raises
`ERequestError` with setup hints if OpenSSL cannot be loaded.

If HTTPS setup fails, run `examples/ssl_debug` and follow the
[SSL/HTTPS guide](SSL-HTTPS-GUIDE.md). For the exact Windows loading order,
see [OpenSSL version selection](OPENSSL-VERSION-SELECTION.md).
