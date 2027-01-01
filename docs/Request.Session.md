# Session API guide

Use `THttpSession` for a sequence of requests that share connections, a
base URL, headers or cookies. For a single request, use [Http](Request.md).

## Quick start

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
  WriteLn(Response.Text);
end.
```

`THttpSession` is an advanced record. It initializes and cleans itself up
automatically, so there is no required constructor, `Init`, `Free`, or
`try..finally` block.

`Session.Init` is retained for compatibility and now means “reset this session
to its defaults.” It is optional for a newly declared session.

## Connection pooling

Keep the same session for a series of calls. After a complete response the
session can reuse the HTTP/1.1 connection, including its verified TLS channel.
You can still read the previous `TResponse` while making the next call.
By the time a call returns, Request-FP has finished delivering the body
or closed the connection if the transfer stopped early.

An **origin** is the scheme, host and effective port. For example,
`https://api.example.com/users` and `https://api.example.com:443/orders`
share an origin. Changing the port to `8443` requires a separate connection.

| Operation | Effect |
| --- | --- |
| Default | Keep one idle connection per origin, up to 10 origins. Evict the least recently used first. |
| `Session.SetPoolSize(2)` | Keep up to two idle connections. A smaller limit takes effect immediately. |
| `Session.SetPoolSize(0)` | Close the pool and use a fresh connection per request. Pass a positive limit to enable reuse again. |
| `Session.Close` | Release sockets now. Keep the base URL, headers, cookies, pool limit and other settings. The next call reconnects. |
| `Session.Init` | Close connections, clear session state and restore defaults. |

Negative limits raise `ERequestError`. You can call `Close` more than once.
If you call it from a progress callback, the active transfer finishes and
its connection is discarded.

Use **one session per thread**. The pool serves sequential requests.
Assigning a session to another variable copies the settings and cookies
into an independent session with an empty pool. Pass the record by `var`
to helpers that should keep using the same pool.

### See reuse locally

Start the [local server](getting-started.md#1-start-the-local-server) with
`python tests/http_fixture.py`. Save this as `pool_demo.pas` and compile
with `fpc -Fusrc pool_demo.pas`.

```pascal
program pool_demo;

{$mode objfpc}{$H+}

uses Request, Request.Session;

var
  Session: THttpSession;

procedure ShowConnection(const Path: string);
var
  R: TResponse;
begin
  R := Session.Get(Path);
  R.RaiseForStatus;
  WriteLn(Path:10, '   HTTP ', R.StatusCode, '   ', R.HeaderValue('X-Fixture-Connection'));
end;

begin
  Session.SetBaseURL('http://127.0.0.1:18080');
  ShowConnection('/health');
  ShowConnection('/get');
  Session.Close;
  ShowConnection('/health');
end.
```

```text
   /health   HTTP 200   18080-1
      /get   HTTP 200   18080-1
   /health   HTTP 200   18080-2
```

The fixture assigns an ID to each accepted socket. The first two IDs match.
After `Close`, the next request gets a new ID. The numbers depend on earlier
connections to the fixture. Ordinary servers need no special headers.

### When a new connection is needed

- Request-FP checks idle sockets before sending. A server can still close a
  connection at any time. The usual [retry policy](#retries) applies.
- A `Connection: close` request or response, a failed transfer or an
  incomplete body retires the socket. HTTP/1.0, close-delimited and chunked
  responses also use a fresh connection on the next call. FPC can leave
  chunk trailers unread.
- Redirects check the destination at every hop. Only the final connection
  can return to the pool, under its own origin.
- Calling `SetCABundle`, `SetClientCertificate` or `SetProxy` closes idle
  connections. If you replace a PEM file in place, call `Close` to force
  a new handshake.

See [session connection lifetime](TECHNICAL-DETAILS.md#session-connection-lifetime)
for the implementation and retry rules.

## Base URLs

Set a base URL once and pass relative paths:

```pascal
Session.SetBaseURL('https://api.example.com/v1');
Response := Session.Get('/users');
```

Slash handling is automatic. These combinations all produce the same URL:

```pascal
Session.SetBaseURL('https://api.example.com/v1');
Session.Get('users');

Session.SetBaseURL('https://api.example.com/v1/');
Session.Get('/users');
```

An absolute URL bypasses the base URL. Session headers and manual cookies
still apply to direct calls, so use a separate session for each service and
keep untrusted URLs out of authenticated sessions.

## Headers

Headers set on a session are sent on every request:

```pascal
Session.SetBearerToken(Token);           // Authorization: Bearer ...
Session.SetBasicAuth('user', 'secret');  // or Authorization: Basic ...
Session.SetHeader('Accept-Language', 'en-AU');
Response := Session.Get('/profile');
```

Redirects drop explicit `Authorization` and `Cookie` headers when the scheme,
host or effective port changes. Other custom headers remain in the request.
Avoid putting credentials in custom headers that could follow redirects.

`ClearHeaders` removes custom headers and restores the default
`Accept: application/json` header.

The session uses `Request-FP/<version>` as its default user agent. Override it
with:

```pascal
Session.SetUserAgent('MyApp/1.0');
```

## Digest authentication

Set the base URL and credentials once. Request-FP answers the first
`401` challenge and reuses it for later requests to that origin. It
computes a fresh `Authorization` header for each method and URL.

```pascal
Session.SetBaseURL('https://api.example.com');
Session.SetDigestAuth(UserName, Password);
Response := Session.Get('/profile');
Response.RaiseForStatus;
Response := Session.Get('/messages');
```

The origin includes scheme, host and effective port. Without a base URL,
the first request selects the origin. Changing the base URL later cannot
move existing credentials to another origin. Use a separate session for
each service. A copy starts with the same credentials and an empty
challenge cache.

Use `Session.Get(URL, [KVDigest(UserName, Password)])` for a one-call
override. An explicit `Authorization` header also takes precedence for
that call. `SetBasicAuth`, `SetBearerToken` or `SetHeader('Authorization', ...)`
replace session Digest credentials. `SetDigestAuth('', '')` clears
authentication. `ClearHeaders` and `Init` clear it too.

See [supported challenges and the runnable example](Request.md#digest-authentication).

## JSON

Post a JSON string:

```pascal
Response := Session.PostJSON('/users', '{"name":"Ada"}');
```

Or pass a `TJSONData` value:

```pascal
uses Request, Request.Session, fpjson;

var
  Body: TJSONObject;
begin
  Body := TJSONObject.Create;
  try
    Body.Add('name', 'Ada');
    Response := Session.PostJSON('/users', Body);
  finally
    Body.Free;
  end;
end;
```

The caller retains ownership of a JSON value passed to `PostJSON`.
`PutJSON` and `PatchJSON` (and `TryPutJSON` / `TryPatchJSON`) work the same
way.

For other content types, use `Post` or `Put` directly:

```pascal
Response := Session.Post('/submit', 'name=Ada',
  'application/x-www-form-urlencoded');
```

## Per-request headers and parameters

Session headers apply to every call. Add or override headers for one call
with `Get(URL, Headers)` or the general `Send`:

```pascal
Response := Session.Get('/report', [KV('Accept', 'text/csv')]);
Response := Session.GetWithParams('/search', [KV('q', 'pascal')]);
Response := Session.Get('/search', [KV('Accept', 'application/json')],
  [KV('q', 'free pascal')]);

// The Try variants accept the same arguments and return TRequestResult.
Attempt := Session.TryGetWithParams('/search', [KV('q', 'pascal')]);
Attempt := Session.TryGet('/search', [KV('X-View', 'short')], [KV('page', '2')]);

// Method, URL, Body, ContentType, Headers, Params
Response := Session.Send('PATCH', '/users/42', '{"active":false}',
  'application/json', [KV('If-Match', ETag)], []);
```

## Prepared requests

Use `Session.Prepare` when you want to see the request with the session's
defaults applied. Declare `P: TPreparedRequest` alongside your session.

```pascal
Session.SetBaseURL('https://api.example.com');
Session.SetHeader('Accept', 'application/json');
P := Session.Prepare('GET', '/items', [], [KV('page', '2')]);
P.SetHeader('If-None-Match', ETag);
Response := Session.Send(P);
```

| When | What happens |
| --- | --- |
| `Session.Prepare` | Resolves the URL, selects matching cookies and captures headers, user agent and authentication. Per-request headers win. No connection opens. |
| `Session.Send` | Sends the captured request with the session's current pool, timeouts, proxy, TLS, retries and redirect policy. Response cookies update the session. |
| Another `Session.Send(P)` | Starts from the same snapshot. Prepare again to pick up changed headers, credentials or cookies. |

`Session.Send(Http.Prepare(...))` also works. The initial request keeps
the stateless headers and cookies. The session uses its cookie jar for
redirects and Digest challenges. A prepared Digest request starts with
fresh challenge state. Without a base URL, the first request prepared
or sent selects the session's Digest origin.

`Session.Send(P, False)` stops at the first redirect. `Session.TrySend(P)`
and `Session.TrySend(P, False)` return `TRequestResult`. The existing
`Session.Send(Method, URL, Body, ContentType, Headers, Params)` still
sends immediately. See [editing and replaying requests](Request.md#prepared-requests)
for a runnable example.

## Forms and uploads

```pascal
Response := Session.PostForm('/login', [
  KV('email', 'ada@example.com'),
  KV('password', Password)
]);

Response := Session.PostMultipart('/upload',
  [KV('description', 'avatar')],
  [KV('file', 'avatar.png')]);
```

## Redirects

Each session starts with redirects enabled and a 16-hop limit, independent
of `Http.SetRedirects`. The policy applies to all methods and downloads.

```pascal
Session.SetRedirects(True, 5);
Response := Session.Get('/login', False);  // inspect this response only
if Response.IsRedirect then
  WriteLn(Response.HeaderValue('Location'));

Response := Session.Get('/report');       // follows up to five hops
WriteLn(Response.URL);
```

Read `Session.AllowRedirects` and `Session.MaxRedirects` to inspect the
current policy. `Session.SetRedirects(False)` stops following. Cookies
from the returned response still enter the session jar. `Close` keeps the
settings and `Init` restores the defaults. See [redirect history and method
changes](Request.md#redirects) for the rules shared by both APIs.

## Response compression

Sessions [decode gzip and deflate](Request.md#response-compression) automatically.
The pool checks the number of bytes transferred before decompression so a
compressed response can reuse the same connection on the next call.

```pascal
Session.SetHeader('Accept-Encoding', 'identity');  // ask for uncompressed data
Response := Session.Get('/report', [KV('Accept-Encoding', 'gzip')]); // this call only
```

## Response text

Each response [detects its own charset](Request.md#response-text). For a
mislabelled page, set `Response.Encoding := 'windows-1252'` before reading
`Response.Text` or `Response.JSON`. The next request on the same connection
detects its charset independently.

## Streaming responses

Use the same [chunk and line callbacks](Request.md#streaming-chunks-and-lines)
with your session's base URL, headers, cookies and redirect policy.

```pascal
Session.SetBaseURL('http://127.0.0.1:18080');
Response := Session.IterContent('/stream-bytes/10003', @CountBytes, 4096);
Response.RaiseForStatus;
Response := Session.IterLines('/stream-lines', @ShowLine);
Response.RaiseForStatus;
if Response.Stopped then WriteLn('Stopped at gamma');
```

A callback can return `False` without closing the session. Request-FP
discards a connection with unread data. A complete response follows the
usual [connection reuse rules](#connection-pooling).

## Downloads

`Download` and `GetToStream` stream the body to a file or stream, with session
headers and cookies applied:

```pascal
Response := Session.Download('/reports/2026.pdf', 'report.pdf');
Response := Session.Download('/backup.zip', 'backup.zip', @ShowProgress);
Response := Session.GetToStream('/export.csv', MyStream);
```

The rules match [Http.Download](Request.md#downloads-and-streaming): only a
2xx body is saved, the file is replaced only when complete, and the error
body is in `Response.Text`. `TryDownload` and `TryGetToStream` return
`TRequestResult`.

## Cookies

Cookies received in `Set-Cookie` headers are stored and sent by later calls:

- Cookies set on redirect responses (common after a login POST) are kept.
- `Domain` and `Path` are honoured (RFC 6265): a cookie is only sent to
  matching hosts and paths. Without `Domain`, only the exact host gets it;
  without `Path`, the request's directory is used.
- A `Domain` the server is not part of (or a bare top-level name such as
  `com`) is ignored. There is no public-suffix list.
- `Secure` cookies are only sent over `https://`.
- `Max-Age` and `Expires` are tracked; expired cookies are removed.

You can also manage them directly:

```pascal
Session.SetCookie('session_id', 'abc123');
WriteLn(Session.GetCookie('session_id'));
Session.ClearCookies;
```

- `SetCookie` applies to every direct request. During redirects these cookies
  go only to URLs matching the original scheme, host and effective port.
  A server cookie with the same name replaces the manual one.
- `GetCookie` returns the first stored cookie with that name, from any host.

## Timeouts

The default timeout is 30 seconds. Values are milliseconds:

```pascal
Session.SetTimeout(10000);
```

The new timeout applies on the next call, including a reused connection. A request
that exceeds it raises `ETimeoutError`. The connect timeout is separate:

```pascal
Session.SetConnectTimeout(5000);  // default 3000
```

## HTTPS trust

New sessions use system trust even if you configured `Http.SetCABundle`.
For a private CA, assign its PEM file to the session.

```pascal
Session.SetCABundle('company-roots.pem');
Response := Session.Get('https://api.internal.example/health');
Session.SetCABundle('');  // restore platform trust
```

The file replaces the default roots for this session and its redirects.
Hostname checks remain mandatory. Copies inherit the path, and `Init`
resets it. See [private certificate authorities](SSL-HTTPS-GUIDE.md#private-certificate-authorities).

## Client certificates

Use `SetClientCertificate` when a service requires [mutual TLS](SSL-HTTPS-GUIDE.md#mutual-tls).
The session presents its identity only when the verified server requests it.

```pascal
Session.SetBaseURL('https://api.internal.example');
Session.SetClientCertificate('client-chain.pem', 'client.key');
Response := Session.Get('/profile');
Response.RaiseForStatus;
```

Pass a single path for a combined PEM chain and unencrypted key.
`SetClientCertificate('')` clears the identity. Calling the setter
closes idle connections, including when you reload the same files.

The session binds the identity to its base origin, or to the first HTTPS
call if you omit the base URL. Changing the base URL does not move an
existing identity. Use a separate session for another service. A copy
inherits the paths and origin with an empty connection pool. `Init` clears
the identity. Sessions are independent of `Http.SetClientCertificate`.

## Proxy

Every session starts with `TrustEnv = True` and reads
[`HTTP_PROXY`, `HTTPS_PROXY` and `NO_PROXY`](Request.md#proxy).
You can opt out for one session without changing other sessions or `Http`.

```pascal
Session.SetTrustEnv(False);
Response := Session.Get('https://api.example.com/profile');
```

An explicit proxy takes priority even when `TrustEnv` is false or the
destination matches `NO_PROXY`. It is independent of `Http.SetProxy`.

```pascal
Session.SetProxy('proxy.local', 3128, ProxyUser, ProxyPassword);
Response := Session.Get('https://api.example.com/profile');
Response.RaiseForStatus;
Session.SetProxy('', 0);  // clear the explicit proxy
```

HTTP requests use ordinary forwarding. For HTTPS, the session opens a
CONNECT tunnel and verifies the destination. Later requests to the same
origin can reuse that tunnel. A different host or port needs its own
tunnel, including during a redirect. Changing the proxy or its credentials
closes idle connections. Omitting the credentials selects an anonymous proxy.

Changing `Session.TrustEnv` closes idle connections. If an environment
variable changes, the next request checks the route and discards a pooled
socket when the proxy or credentials differ. A session copy keeps the
setting. `Init` restores automatic lookup and clears the explicit proxy.

## Retries

Sessions skip retries for proxy refusals, decoding errors, certificate
failures and timeouts. They retry
GET, HEAD, PUT and DELETE on other network errors, 429 and 503
(2 retries, 250 ms then 500 ms), like the
[stateless API](Request.md#retries):

```pascal
Session.SetRetry(5, 100);  // more patient
Session.SetRetry(0, 0);    // disable
```

## Reading a response

Session methods return the same `TResponse` as the stateless API:

```pascal
if Response.OK then
begin
  WriteLn(Response.Text);
  WriteLn(Response.HeaderValue('Content-Type'));
end;
```

The response owns its parsed `Response.JSON` value; do not free it manually.
See the [Request API reference](Request.md#tresponse) for all response helpers.

## Error handling

Session methods behave like the stateless API:

- Any HTTP status, including 4xx and 5xx, is returned in the response.
- Network, TLS, and request failures raise `ERequestError`
  (`ENetworkError`/`ETimeoutError` for transport failures).
- Call `Response.RaiseForStatus` to raise for non-2xx.
- `Try*` methods never raise; check `Result.Success` or `Result.OK`.

```pascal
Result := Session.TryGet('/profile');
if Result.OK then
  WriteLn(Result.Response.Text)
else if Result.Success then
  WriteLn('HTTP ', Result.Response.StatusCode)
else
  WriteLn('Failed: ', Result.Error);
```

```pascal
try
  Response := Session.Get('/profile');
  Response.RaiseForStatus;
except
  on E: ERequestError do
    WriteLn('Request failed: ', E.Message);
end;
```

Before v1.3.1, session methods raised for some non-error statuses (for
example `Get` on 201 or 404) and `Post` could raise FPC exception types.

## API reference

```pascal
THttpSession = record
  // Connection management and reset
  procedure Close;
  procedure SetPoolSize(MaxIdle: Integer);
  procedure Init;

  // Requests
  function Get(const URL: string): TResponse;
  function Get(const URL: string; AllowRedirects: Boolean): TResponse;
  function Get(const URL: string; const Headers: array of TKeyValue): TResponse;
  function Get(const URL: string; const Headers, Params: array of TKeyValue): TResponse;
  function Get(const URL: string; const Headers, Params: array of TKeyValue;
    AllowRedirects: Boolean): TResponse;
  function GetWithParams(const URL: string; const Params: array of TKeyValue): TResponse;
  function Post(const URL: string; const Body: string = '';
    const ContentType: string = 'application/x-www-form-urlencoded'): TResponse;
  function PostJSON(const URL: string; const JSON: string): TResponse;
  function PostJSON(const URL: string; const JSON: TJSONData): TResponse;
  function PutJSON(const URL: string; const JSON: string): TResponse;  // also TJSONData
  function PatchJSON(const URL: string; const JSON: string): TResponse; // also TJSONData
  function PostForm(const URL: string; const Fields: array of TKeyValue): TResponse;
  function PostMultipart(const URL: string; const Fields, Files: array of TKeyValue): TResponse;
  function Put(const URL: string; const Body: string = '';
    const ContentType: string = 'application/json'): TResponse;
  function Patch(const URL: string; const Body: string = '';
    const ContentType: string = 'application/json'): TResponse;
  function Delete(const URL: string): TResponse;
  function Head(const URL: string): TResponse;
  function Prepare(const Method, URL: string; const Body: string = '';
    const ContentType: string = 'application/x-www-form-urlencoded'): TPreparedRequest;
  function Prepare(const Method, URL: string; const Headers: array of TKeyValue): TPreparedRequest;
  function Prepare(const Method, URL: string; const Headers, Params: array of TKeyValue): TPreparedRequest;
  function Prepare(const Method, URL, Body, ContentType: string;
    const Headers, Params: array of TKeyValue): TPreparedRequest;
  function Send(const Prepared: TPreparedRequest): TResponse;
  function Send(const Prepared: TPreparedRequest; AllowRedirects: Boolean): TResponse;
  function Send(const Method, URL: string; const Body: string;
    const ContentType: string; const Headers: array of TKeyValue;
    const Params: array of TKeyValue): TResponse;

  // Streaming (OnProgress is optional: TProgressProc or TProgressEvent)
  function Download(const URL, FilePath: string; OnProgress): TResponse;
  function GetToStream(const URL: string; Stream: TStream; OnProgress): TResponse;
  function IterContent(const URL: string; OnChunk: TChunkFunc;
    ChunkSize: Integer = 8192): TResponse;  // also TChunkEvent
  function IterLines(const URL: string; OnLine: TLineFunc;
    MaxLineBytes: Integer = 1048576): TResponse;  // also TLineEvent

  // Exception-free: TryGet, TryGetWithParams, TryPost, TryPostJSON, TryPostForm,
  // TryPostMultipart, TryPut, TryPatch, TryDelete, TryHead, TrySend,
  // TryDownload, TryGetToStream (same parameters, return TRequestResult)

  // Configuration
  procedure SetHeader(const Name, Value: string);
  procedure SetCookie(const Name, Value: string);
  procedure SetBaseURL(const URL: string);
  procedure SetUserAgent(const UserAgent: string);
  procedure SetTimeout(Timeout: Integer);
  procedure SetCABundle(const FilePath: string);
  procedure SetClientCertificate(const CertificateFile: string;
    const KeyFile: string = '');
  procedure SetRetry(MaxRetries, BaseDelayMS: Integer);
  procedure SetRedirects(AllowRedirects: Boolean; MaxRedirects: Integer = 16);
  procedure SetConnectTimeout(Timeout: Integer);
  procedure SetTrustEnv(Enabled: Boolean);
  property TrustEnv: Boolean read FTrustEnv write SetTrustEnv;
  procedure SetProxy(const Host: string; Port: Integer;
    const UserName: string = ''; const Password: string = '');
  procedure SetBasicAuth(const UserName, Password: string);
  procedure SetDigestAuth(const UserName, Password: string);
  procedure SetBearerToken(const Token: string);

  // State
  procedure ClearCookies;
  function GetCookie(const Name: string): string;
  procedure ClearHeaders;
end;
```

`TSimpleMap` is public for compatibility but is an implementation detail for
most users.

## HTTPS

Session requests use the same FPC/OpenSSL stack and automatic Windows
OpenSSL 3 filename selection as the stateless API. No session-specific TLS
configuration is required.

See the [SSL/HTTPS guide](SSL-HTTPS-GUIDE.md) if setup fails, or
[OpenSSL version selection](OPENSSL-VERSION-SELECTION.md) for the FPC 3.2.2
compatibility details.
