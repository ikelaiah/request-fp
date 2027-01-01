# Request-FP

Make an HTTP request, inspect its status and read the body. The response
record owns the body and any JSON you parse. It cleans up when it goes out
of scope.

```pascal
Response := Http.Get('http://127.0.0.1:18080/health');
Response.RaiseForStatus;
WriteLn('HTTP ', Response.StatusCode, '  ', Response.Text);
```

```text
HTTP 200  ok
```

[Run this example locally](getting-started.md) with the included test server.
HTTPS calls automatically check the certificate chain and hostname using
[platform trust stores](SSL-HTTPS-GUIDE.md#server-identity).

## What you get

| Need | Request-FP |
| --- | --- |
| Quick calls | `Http.Get`, `Post`, `PostJSON`, `PutJSON`, `PatchJSON`, `Delete`, `Head` |
| Forms and files | `PostForm`, `PostMultipart` (files streamed from disk) |
| Large downloads | `Http.Download(URL, FilePath, @ShowProgress)` |
| Shared state | `THttpSession`: pooled connections, base URL, headers, cookies, auth |
| Flaky networks | Automatic retries for idempotent methods, `Retry-After`, timeouts |
| Clear failures | `ETimeoutError`, `ENetworkError`, `ERequestError`, or `Try*` results |
| HTTPS | [OpenSSL setup and limitations](SSL-HTTPS-GUIDE.md) |

![A request travels from your code through Request-FP to the server and back as a TResponse or a typed error](assets/request-lifecycle.svg)

## Pick your path

- **New here?** [Getting started](getting-started.md) takes you from install
  to a working session in a few minutes.
- **Need a reminder?** The [cheat sheet](cheat-sheet.md) groups common calls by task.
- **One-off calls:** [Stateless requests](Request.md) covers every `Http`
  method, downloads, retries, and the error policy.
- **Logins and APIs:** [Sessions](Request.Session.md) reuse connections and
  keep cookies, headers and credentials between calls.
- **Curious about the internals?** [How it works](how-it-works.md) explains
  retries, redirects, cookies, and streaming with diagrams.
- **HTTPS trouble?** Start with the [SSL/HTTPS setup](SSL-HTTPS-GUIDE.md).

## Requirements

- Free Pascal 3.2.2+ or Lazarus 4.8+
- Windows, Linux, or macOS
- OpenSSL 3 (or 1.1) for HTTPS or [Digest authentication](Request.md#digest-authentication)
