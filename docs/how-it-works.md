# How it works

What happens between `Http.Get` and the `TResponse` you get back.

## A request, end to end

![Request lifecycle: your code, Request-FP pipeline, server, and the response or typed error](assets/request-lifecycle.svg)

1. **Build.** Headers, query parameters, and the body are prepared. A
   `User-Agent` is added unless you set one.
2. **Connect.** A session checks its [pool](Request.Session.md#connection-pooling)
   for a usable connection to this origin. Every new HTTPS connection
   [verifies the certificate chain and server name](SSL-HTTPS-GUIDE.md#server-identity)
   before sending HTTP data. HTTP can use a configured proxy.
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

## Retries

![Retry timeline: 503, wait 250 ms, network error, wait 500 ms, then 200 OK](assets/retry-timeline.svg)

- GET, HEAD, PUT and DELETE are idempotent by HTTP convention. Disable
  retries if your service gives a repeated call additional side effects.
  POST and PATCH are never retried.
- Retried: network errors, `429 Too Many Requests`, `503 Service
  Unavailable`. Not retried: timeouts, certificate failures, decoding errors and other statuses.
- Waits double each time: 250 ms, then 500 ms by default.
- `Retry-After` replaces the wait. If it is longer than the timeout, the
  response is returned straight away so your code can decide.
- Each retry starts at the initial URL with the original headers. A download
  is not retried once bytes have reached the destination stream.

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
