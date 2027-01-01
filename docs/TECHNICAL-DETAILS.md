# Technical details

## HTTPS verification

`Request.TLS` supplies an OpenSSL socket handler for HTTPS connections,
including redirects from HTTP. It completes verification inside `Connect`,
before FPC writes the application request. It uses the URL's destination
hostname, independent of custom HTTP headers and any configured proxy.

- **Linux** uses [OpenSSL's default verify paths](https://docs.openssl.org/3.0/man3/SSL_CTX_load_verify_locations/).
  OpenSSL verifies the chain during the handshake.
- **Windows** passes the leaf and untrusted intermediates to
  [CryptoAPI's SSL policy](https://learn.microsoft.com/en-us/windows/win32/api/wincrypt/nf-wincrypt-certverifycertificatechainpolicy)
  with server authentication as the expected use. Both the API result and
  policy status must indicate success.
- **macOS** evaluates the presented certificates with a server SSL policy
  and [SecTrustEvaluateWithError](https://developer.apple.com/documentation/security/sectrustevaluatewitherror(_:_:)).
- **Explicit CA bundle** selects OpenSSL chain verification against that
  file on all three platforms. It leaves other clients' trust stores alone.

The native engines normally evaluate the chain after the TLS handshake and
before the socket is returned to the HTTP client. Servers should supply their
intermediates. Request-FP does not require online revocation checks.

All paths use [OpenSSL identity checks](https://docs.openssl.org/3.3/man3/X509_check_host/)
against the leaf certificate. They distinguish DNS and IP SANs and reject
common-name fallback and partial-label wildcards. Missing OpenSSL functions
fail verification. The functions are resolved from the library handles
already loaded by FPC.

### Mutual TLS

For [client authentication](SSL-HTTPS-GUIDE.md#mutual-tls), the socket
handler loads the [PEM chain and private key](https://docs.openssl.org/3.0/man3/SSL_CTX_use_certificate/)
on the individual OpenSSL connection and checks that they match.
An [OpenSSL certificate callback](https://docs.openssl.org/3.0/man3/SSL_CTX_set_cert_cb/)
runs the hostname and native trust checks before the client can present
its identity. A failed check aborts the handshake. When the server does
not request a client certificate, the usual post-handshake checks run.

A cross-origin redirect disables client authentication for the remaining
hops. If that chain returns to the original origin, the next direct call
discards the anonymous socket before authenticating again.

## HTTP CONNECT

`SendHop` selects the [proxy mode](Request.md#proxy) separately for each
redirect and retry. An explicit proxy wins. Otherwise, when `TrustEnv` is
enabled, `Request.Proxy` checks the variable for the destination scheme
and applies `NO_PROXY` before parsing credentials. A different proxy host,
port or credentials invalidates the pooled connection, even if the origin
is unchanged.

For HTTPS, Request-FP temporarily disables FPC's forward-proxy
formatting and routes the TCP connection to the configured proxy. This
keeps the application's request target in origin form and prevents FPC
from adding proxy credentials inside the tunnel.

`Request.Proxy` borrows the connected socket for the plaintext
[CONNECT exchange](https://www.rfc-editor.org/rfc/rfc9110.html#section-9.3.6).
The socket's I/O timeout applies. Informational responses and final headers
share a 32 KiB limit. Only a successful 2xx reply starts TLS. Protocol
errors raise `EProxyError` without copying untrusted proxy text into logs.

The TCP host is the proxy, so `TVerifiedSocketHandler` supplies the
destination DNS name explicitly for SNI and checks the destination's
identity with the same verification code used for direct TLS. The session
pool still keys connections by the destination origin.

## Redirects

`FollowRedirects` runs one HTTP exchange per hop. Disabling FPC's own
redirect loop lets Request-FP return a 3xx with its body when following
is disabled or `Location` is missing. For a followed redirect, the response
sink counts and drains the wire bytes without buffering them or reporting
download progress. Only the [hop metadata](Request.md#redirects) is retained.

Each retry starts a fresh history at the original URL. The session checks
the destination origin and selects cookies for each hop. Only the final
connection is eligible to return to the idle pool.

## Response decoding

`Request.Compression` uses Free Pascal's PasZLib units. No external zlib
library is needed. `TResponseSink` selects a decoder on the first body write,
when FPC has parsed the headers. Each retry starts with a fresh decoder.

| Counter | Meaning | Used by |
| --- | --- | --- |
| `WireBytes` | Body bytes before content decoding | HTTP length checks and pool reuse |
| `Buffered.Size` | Body held in memory | `TResponse` and the 64 MiB decoded limit |
| `Received` | Decoded bytes already sent to a caller's stream | Progress and prevention of partial retries |

The decoder removes [HTTP content codings](https://www.rfc-editor.org/rfc/rfc9110.html#section-8.4)
in reverse order. It checks the [zlib prefix](https://www.rfc-editor.org/rfc/rfc1950.html#section-2.2)
to handle both wrapped and raw DEFLATE. For [gzip](https://www.rfc-editor.org/rfc/rfc1952.html#section-2.3.1)
it reads optional fields incrementally, checks the trailer CRC and length,
and supports consecutive members. The decoder can write to the target
before the final checksum is available. `Download` commits only after all
checks succeed. For `GetToStream`, the caller owns any partial output.

`IterContent` and `IterLines` use a write-only `TBodyIterator` as the
`GetToStream` target. It splits decoded writes into bounded chunks or
buffers one line at a time. `TResponseSink.Finish` flushes a final line
only after length and decoder checks pass. Returning `False` unwinds the
HTTP reader, so an incomplete connection never enters the session pool.
The response retains its metadata and sets `Stopped`.

## Character decoding

`TResponse` keeps the body bytes after decompression. Only the text and
JSON accessors need a [character encoding](Request.md#response-text).
`Request.Encoding` checks Unicode signatures and the HTTP charset, then
uses the body and media type for unlabelled text. Single-byte conversions
use Free Pascal's bundled character maps so the machine's default code
page does not decide how to interpret a response.

Changing the encoding, headers or body clears the cached text and parsed
JSON. Response copies can share the immutable strings. Each copy owns its
own JSON tree and can change its encoding independently.

## Session connection lifetime

`THttpSession.AcquireClient` removes an idle client from the pool for the
duration of a call. `DoRequest` owns it until the response and cookies have
been processed. On success, `ReturnToPool` clears request state and saves
the connected client under the final origin. On failure, the caller frees it.
Closing a session during a progress callback changes the pool generation so
the active request can finish without putting its socket back.

Two details of FPC's HTTP client matter here.

- Its keep-alive loop can reconnect and repeat a request on an empty
  response. `TSessionHTTPClient.DoKeepConnectionRequest` makes one exchange
  per hop, leaving all retry decisions to `RunWithRetries`. This prevents
  a lost POST response from triggering a second POST.
- [HTTP/1.1 persistence](https://www.rfc-editor.org/rfc/rfc9112.html#section-9.3)
  requires reading the entire response before reuse. FPC can leave chunk
  trailers unread. The pool accepts bodyless responses
  and complete fixed-length bodies. Before reuse, a nonblocking socket check
  also rejects pending data, errors and peer shutdowns.

## Windows OpenSSL 3 loading with FPC 3.2.2

FPC 3.2.2's `openssl` unit contains OpenSSL 3-compatible entry points, but
its Windows dynamic loader predates the standard OpenSSL 3 DLL filenames. A
64-bit process normally tries legacy names and
`libssl-1_1-x64.dll`/`libcrypto-1_1-x64.dll`; it does not try
`libssl-3-x64.dll`/`libcrypto-3-x64.dll`.

Request-FP configures OpenSSL 3 as the primary Windows candidate before the
first initialization:

```pascal
{$IFDEF CPU64}
DLLSSLName := 'libssl-3-x64.dll';
DLLUtilName := 'libcrypto-3-x64.dll';
{$ELSE}
DLLSSLName := 'libssl-3.dll';
DLLUtilName := 'libcrypto-3.dll';
{$ENDIF}

if not InitSSLInterface then
  raise ERequestError.Create('Could not initialize OpenSSL library');
```

FPC's remaining OpenSSL 1.1 candidate variables are left unchanged, providing
a compatibility fallback when OpenSSL 3 is unavailable. Request-FP also
checks the Boolean result from `InitSSLInterface`; a failed load is no longer
recorded internally as a successful initialization.

Since v1.3.1, the unit `initialization` section only sets the DLL names.
OpenSSL loads on the first HTTPS request, Digest response or explicit
`EnsureSSL` call. `Request.Digest` uses OpenSSL's EVP functions for hashes
and `RAND_bytes` for each 16-byte client nonce. The library writes nothing
to the console outside `DEBUG` builds.

This is a filename-selection workaround, not a replacement TLS
implementation. HTTPS still uses FPC's `openssl` and `opensslsockets` units.
The Windows CI job validates this path with Lazarus 4.8, FPC 3.2.2, and the
OpenSSL 3 installation supplied by the GitHub-hosted runner.

See [OpenSSL version selection](OPENSSL-VERSION-SELECTION.md) for deployment
instructions and [the SSL/HTTPS guide](SSL-HTTPS-GUIDE.md) for user-facing
troubleshooting.

## JSON memory management

### The issue: access violations in tests

We were experiencing access violations in several test methods when working with JSON responses. The root cause was related to how JSON objects were being managed in memory.

The examples below use `TJSONObject` from FPC's `fpjson` unit:

```pascal
uses Request, fpjson;
```

### Problematic Pattern

```pascal
// Problematic code - causes access violations
var
  Headers: TJSONObject;
begin
  Headers := TJSONObject(Response.JSON.FindPath('headers'));
  try
    // Use Headers...
  finally
    Headers.Free; // This was the issue!
  end;
end;
```

### The solution

#### Root cause

1. **Ownership Issue**: The `FindPath` method returns a reference to an object that is owned by the parent `Response.JSON` object.
2. **Double Free**: When we called `Headers.Free`, we were trying to free memory that would later be freed by the `TResponse` finalizer.
3. **Use After Free**: This led to access violations when the parent
   `TResponse` record later finalized the already-freed JSON value.

#### Correct pattern

```pascal
// Correct way to handle JSON objects from TResponse
var
  Headers: TJSONObject;
begin
  Headers := TJSONObject(Response.JSON.FindPath('headers'));
  try
    AssertTrue('Headers should exist', Headers <> nil);
    // Use Headers...
  finally
    // Do NOT free Headers - it's owned by Response.JSON
  end;
end;
```

#### Key points

1. **No Manual Freeing**: Never free objects obtained via `FindPath` or similar methods from `TJSONData`.
2. **Ownership**: The `TResponse` record manages the lifetime of the JSON data structure.
3. **Null Safety**: Always check if the returned object is not nil before using it.
4. **Testing**: Added more robust assertions to catch issues earlier.

### Automatic JSON cleanup

The `TResponse` record automatically manages the lifecycle of its JSON data through its `Finalize` method. Here's how it works:

```pascal
// From Request.pas
TResponse = record
private
  FContent: string;
  FHeaders: string;
  FJSON: TJSONData;  // The JSON data is stored here
  
  // ... other methods ...
  
  // This method is automatically called when the record goes out of scope
  class operator Finalize(var Response: TResponse);
end;

class operator TResponse.Finalize(var Response: TResponse);
begin
  // This ensures the JSON data is properly freed
  if Assigned(Response.FJSON) then
    FreeAndNil(Response.FJSON);
end;
```

#### Example of automatic cleanup

```pascal
procedure Example;
var
  Response: TResponse;
  UserData: TJSONObject;
begin
  // Make an API request
  Response := Http.Get('https://api.example.com/user/1');
  
  // Access the JSON data
  UserData := TJSONObject(Response.JSON.FindPath('user'));
  if Assigned(UserData) then
    WriteLn('User: ', UserData.Get('name', 'Unknown'));
    
  // No need to free anything! The Response record will automatically
  // clean up the FJSON object when it goes out of scope
end; // <-- Automatic cleanup happens here
```

### Best practices

1. **For Consumers of TResponse**:
   - Treat all JSON objects obtained from `Response.JSON` as read-only.
   - Never free these objects manually - they are owned by `TResponse`.
   - Always check for nil before accessing properties.
   - The `TResponse` record will automatically free all JSON data when it goes out of scope.

2. **For Future Development**:
   - Document ownership semantics clearly in the code.
   - Consider using interfaces or smart pointers if the ownership model becomes complex.
   - Add more detailed error messages to aid debugging.

## Testing

The FPCUnit suite covers repeated JSON access, response copying, and automatic
cleanup. Build and run the current suite using the commands in
[CONTRIBUTING.md](https://github.com/ikelaiah/request-fp/blob/main/CONTRIBUTING.md#build-and-run-the-tests).
