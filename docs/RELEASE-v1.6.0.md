# Request-FP v1.6.0 release notes

You can now inspect and edit a request before sending it. Sessions reuse
connections, HTTPS verifies server identities by default, and responses
can be read one chunk or line at a time.

## Prepare a request

With `Request` and `Request.Session` in your `uses` clause, declare
`Session: THttpSession`, `P: TPreparedRequest` and `R: TResponse`.

```pascal
Session.SetBaseURL('https://api.example.com');
P := Session.Prepare('GET', '/search', [], [KV('q', 'red fox')]);
WriteLn(P.URL);  // https://api.example.com/search?q=red%20fox
P.SetHeader('Accept', 'application/json');
R := Session.Send(P);
```

`Prepare` captures the initial headers, cookies and authentication.
`Send` uses the current transport settings. You can also use `Http.Prepare`
and `Http.TrySend` without a session. See the [runnable example](Request.md#prepared-requests).

## Before upgrading from v1.5.3

- **HTTPS** verifies certificate chains and hostnames using Windows, macOS
  or Linux trust settings. For internal services, configure a trusted
  [private CA bundle](SSL-HTTPS-GUIDE.md#private-certificate-authorities).
  HTTPS redirects to HTTP are refused.
- **Proxy settings** now follow `HTTP_PROXY`, `HTTPS_PROXY` and `NO_PROXY`
  by default. Check inherited settings in deployment environments.
  Use [`SetTrustEnv(False)`](Request.md#proxy) to ignore them or `SetProxy`
  to choose an explicit proxy.
- **Manual installs** should copy all seven Pascal units from `src/` or
  add that directory to the compiler search path. The default user agent
  is `Request-FP/1.6.0`.

## More changes

- [Session pools](Request.Session.md#connection-pooling) keep up to ten
  idle origins by default. Use `SetPoolSize` to adjust the limit or
  `Close` to release connections while keeping cookies and settings.
- [Streaming callbacks](Request.md#streaming-chunks-and-lines) let you
  process chunks or lines and stop early. Responses automatically decode
  gzip and deflate, and `Response.Encoding` lets you correct mislabeled text.
- [Redirect history](Request.md#redirects) records each hop. You can stop
  at the first redirect or set a limit. Credentials are removed when the
  origin changes.
- [Client certificates](SSL-HTTPS-GUIDE.md#mutual-tls), [HTTP Digest](Request.md#digest-authentication)
  and [HTTPS over an HTTP proxy](Request.md#proxy) support authenticated
  services and proxied networks.
- Downloads use unique temporary files and preserve the destination on
  failure. Buffered responses detect truncated fixed-length bodies.

[Full changelog](https://github.com/ikelaiah/request-fp/blob/v1.6.0/CHANGELOG.md)
· [Compare v1.5.3 with v1.6.0](https://github.com/ikelaiah/request-fp/compare/v1.5.3...v1.6.0)
