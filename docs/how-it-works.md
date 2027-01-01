# How it works

What happens between `Http.Get` and the `TResponse` you get back.

## A request, end to end

![Request lifecycle: your code, Request-FP pipeline, server, and the response or typed error](assets/request-lifecycle.svg)

1. **Build.** Headers, query parameters, and the body are prepared. A
   `User-Agent` is added unless you set one. [`Prepare`](Request.md#prepared-requests)
   lets you pause here, inspect the request and edit a copy. `Send` continues
   with the connection step.
2. **Connect.** A session checks its [pool](Request.Session.md#connection-pooling)
   for a usable connection to this origin. Every new HTTPS connection
   [verifies the certificate chain and server name](SSL-HTTPS-GUIDE.md#server-identity)
   before sending the application request. A configured [HTTP proxy](#https-tunnels)
   opens a tunnel first for HTTPS.
3. **Follow redirects.** Each [followed hop](Request.md#redirects) enters
   `Response.History`. HTTPS cannot redirect to HTTP. Cookies are matched
   for each URL, and a change of origin drops explicit `Authorization` and
   `Cookie` headers.
4. **Read the body.** Request-FP [decodes gzip and deflate](Request.md#response-compression)
   as bytes arrive. It checks the wire length separately. A short fixed-length
   2xx transfer is a network failure even when the status is 200.
5. **Return.** Any HTTP status becomes a `TResponse`. A transport failure
   raises `ETimeoutError`, `ENetworkError`, or `ERequestError`, or fills
   `TRequestResult` for `Try*` methods.
6. **Read text or bytes.** `Text` and `JSON` share a
   [UTF-8 view](Request.md#response-text) created on first use. `Bytes` and
   downloads keep the body in its original character encoding.

Records with management operators free everything automatically: there is
no client object to free, and `Response.JSON` is owned by the response.

## HTTPS tunnels

For `https://api.example.com/health`, the proxy needs the destination host
and port. The request path, API credentials and body travel inside TLS.

```text
Request-FP                   HTTP proxy           api.example.com
    │                             │                       │
    │ CONNECT api.example.com:443 │                       │
    │────────────────────────────►│──── open TCP ────────►│
    │◄──────── 200 OK ────────────│                       │
    │                             │                       │
    │◄────────── TLS handshake and verification ─────────►│
    │───── encrypted GET /health ────────────────────────►│
    │◄───────────────────────────── encrypted response ───│
```

The optional proxy credentials go on CONNECT, before the tunnel is
encrypted. A proxy refusal ends the request. A successful CONNECT
is separate from the destination's HTTP response and redirect history.
Try the [loopback example](Request.md#try-a-tunnel-locally).

## Digest authentication

The first [Digest request](Request.md#digest-authentication) learns the
server's challenge. A session can then skip that round trip.

```text
Session                                             Server
   │──── GET /profile ─────────────────────────────────►│
   │◄─── 401  Digest challenge (realm, nonce) ──────────│
   │──── GET /profile   Digest, nc=00000001 ───────────►│
   │◄─── 200  profile ──────────────────────────────────│
   │──── GET /messages  Digest, nc=00000002 ───────────►│
   │◄─── 200  messages ─────────────────────────────────│
```

Only the final response reaches your code. The challenge stays with the
session, so replacing a pooled connection keeps the count. Each request
uses its own method and path, including query parameters. A new nonce
resets the count.

## Retries

![Retry timeline: 503, wait 250 ms, network error, wait 500 ms, then 200 OK](assets/retry-timeline.svg)

- GET, HEAD, PUT and DELETE are idempotent by HTTP convention. Disable
  retries if your service gives a repeated call additional side effects.
  POST and PATCH skip transport retries. Redirects and Digest challenges
  can still require sending the body again.
- Retried: network errors, `429 Too Many Requests`, `503 Service
  Unavailable`. Not retried: timeouts, certificate failures, decoding errors and other statuses.
- Waits double each time: 250 ms, then 500 ms by default.
- `Retry-After` replaces the wait. If it is longer than the timeout, the
  response is returned straight away so your code can decide.
- Each retry starts at the initial URL with the original headers. Delivery
  to a stream or callback ends retries for that request.

Change it with `Http.SetRetry(Count, FirstDelayMS)`; `SetRetry(0, 0)` turns
it off.

## Cookies and redirects in a session

![Login redirect: cookies follow the session on the same host, and are dropped with credentials on a cross-host redirect](assets/cookie-redirect.svg)

- `Set-Cookie` headers on redirect responses are kept, so a login that
  answers with a redirect still logs you in.
- Each cookie remembers its `Domain` and `Path` and is only sent where they
  match. `Secure` cookies go over HTTPS only. Expired cookies are removed.
- A redirect to a different scheme, host or effective port drops explicit
  `Authorization` and `Cookie` headers. Manual cookies stay scoped to the
  original origin during redirects. Server cookies follow their own rules.

## Streaming responses

For a successful GET, [IterContent and IterLines](Request.md#streaming-chunks-and-lines)
deliver data to a callback as it arrives. The same decompressor feeds both.

```text
                                   ┌─ IterContent → bounded chunks
HTTP body → decompress if needed ──┤
                                   └─ IterLines   → complete lines
```

Here is what happens if you keep reading the local `/stream-lines` feed
to the end. The two bytes `C3 A9` spell `é` in UTF-8.

| Input | Bytes received | Lines delivered | Bytes held for later |
| --- | --- | --- | --- |
| Chunk 1 | `alpha\r` | `alpha` | None |
| Chunk 2 | `\n\ncaf\xC3` | One blank line | `caf\xC3` |
| Chunk 3 | `\xA9\rgamma\nlast` | `café`, then `gamma` | `last` |
| Transfer complete | | `last` | None |

A CR ends a line immediately. The first LF in chunk 2 completes that
same line ending. The second LF produces the blank line. Returning
`False` at `gamma` skips `last`, even when those bytes have already arrived.

## Streaming downloads

![Download flow: bytes stream into a temporary file, which replaces the destination only after a complete 2xx response](assets/download-flow.svg)

- The body is written as it arrives, so a 4 GB file needs little memory.
- Each transfer writes a unique `file.<id>.part` beside the destination.
  After a complete 2xx response, a single rename replaces the destination.
  A failed rename leaves the old file intact.
- Error statuses leave the file alone and put the error body in
  `Response.Text`.
- A body shorter than `Content-Length` raises `ENetworkError`; FPC alone
  would accept it silently.
- Raising an exception in the progress callback cancels the download.

Uploads work the same way in reverse: `PostMultipart` reads each file from
disk while sending.

## Errors

![Read Success first, then OK to distinguish a failed request from a non-2xx response](assets/request-results.svg)

The regular methods raise exceptions when a request fails. The `Try*`
methods capture the message in `Error` and set `Success` to false.

```text
Exception
└── ERequestError        any Request-FP failure
    ├── EContentDecodingError  invalid compressed data or decoding limit
    └── ENetworkError    connection, DNS, socket, TLS, server closed early
        ├── ECertificateError  trust or identity check failed
        └── ETimeoutError      connect timeout or I/O timeout
```

Catch the most specific class first. HTTP error statuses are not exceptions
unless you call `Response.RaiseForStatus`.

See [Technical details](TECHNICAL-DETAILS.md) for FPC and OpenSSL internals.
