# SSL/HTTPS configuration guide

## Server identity

Use an `https://` URL. Request-FP checks the certificate chain and the
server name before sending application headers or a body. The same checks apply to
sessions, uploads, downloads, retries and redirect destinations.
A [pooled connection](Request.Session.md#connection-pooling) keeps its
verified TLS channel. Call `Session.Close` after a trust store change to
require fresh handshakes. `Session.SetCABundle` does this automatically.

```pascal
Response := Http.Get('https://example.com/');
Response.RaiseForStatus;
```

| Platform | Default trust source | What to install |
| --- | --- | --- |
| Windows | Windows certificate chain engine and SSL policy | OpenSSL DLLs matching your executable |
| Linux | OpenSSL's default CA file and directory | OpenSSL runtime and `ca-certificates` |
| macOS | Security framework using Keychain trust settings | Homebrew or MacPorts OpenSSL 3 |

The certificate must chain to a trusted root, be valid for server
authentication and identify the URL host in a **subject alternative name**
(SAN). A DNS name needs a DNS SAN. A literal IP address needs an IP SAN.
Request-FP ignores the legacy common name. If the certificate covers only
`api.example.com`, use that name in the URL even when you know its IP address.

Plain `http://` remains available for local tests and services that require
it. Start with HTTPS for sensitive requests. An HTTP redirect to HTTPS
cannot protect the initial request. Request-FP refuses a redirect from
HTTPS back to HTTP.

## HTTPS through an HTTP proxy

With [`HTTPS_PROXY` or `SetProxy`](Request.md#proxy), Request-FP asks the
HTTP proxy to open a TCP tunnel to the destination. The TLS handshake
inside that tunnel uses the hostname from
the requested URL. The usual system trust store or your configured PEM
bundle applies. No extra CA is needed for a pass-through proxy.

If your organization inspects TLS traffic, confirm its CA with your
administrator. Trusting that CA allows the inspector to read HTTPS
traffic. A certificate must still identify the destination host.
For a 407 response, check the proxy credentials before changing any
certificate settings.

## Private certificate authorities

If your organization already distributes its CA through the platform trust
store, use the default settings. Otherwise, obtain a PEM file containing
the trusted CA certificates from your administrator. Keep it in a location
that only trusted administrators can modify.

Prefer a dedicated session for a private service.

```pascal
program private_api;

{$mode objfpc}{$H+}

uses Request, Request.Session;

var
  Session: THttpSession;
  Response: TResponse;
begin
  Session.SetBaseURL('https://api.internal.example');
  Session.SetCABundle('company-roots.pem');
  Response := Session.Get('/health');
  Response.RaiseForStatus;
  WriteLn(Response.Text);
end.
```

`SetCABundle` **replaces** the default trust source with the PEM file for
that client. It keeps certificate and name checks enabled. The same bundle
applies to every HTTPS redirect, so include the roots needed by each
destination. A missing or unreadable file fails the HTTPS request. No
certificates are installed on the computer.

| Operation | Scope |
| --- | --- |
| `Session.SetCABundle(Path)` | This session and copies made afterwards |
| `Session.SetCABundle('')` | Restore system trust for this session |
| `Http.SetCABundle(Path)` | Future stateless calls only |
| `Http.GetCABundle` | Configured stateless path, empty for system trust |
| `Http.SetCABundle('')` | Restore system trust for stateless calls |

For a long-running service, use an absolute path and configure global
settings before starting worker threads. Sessions start with system trust,
independent of `Http`. Calling `Session.Init` also restores system trust.

## Mutual TLS

Some services ask your application to identify itself during the TLS
handshake. With mutual TLS (mTLS), both sides check a certificate.
Request-FP still verifies the server's name and certificate chain.

```text
Your application                                 Service
       │──── start TLS for api.internal.example ─────►│
       │◄─── server chain and client cert request ────│
       │ verify the service                           │
       │──── client chain and proof of key use ──────►│
       │                           verify the client  │
       │──── GET /profile ───────────────────────────►│
       │◄─── 200 OK ──────────────────────────────────│
```

The private key stays on the client. Configure a dedicated session so
only the intended service can request the certificate.

```pascal
Session.SetBaseURL('https://api.internal.example');
Session.SetClientCertificate('client-chain.pem', 'client.key');
Response := Session.Get('/profile');
Response.RaiseForStatus;
```

### Which files do I need?

| File | Contents | Where it goes |
| --- | --- | --- |
| `client-chain.pem` | Client certificate first, followed by any intermediate certificates in order | First argument to `SetClientCertificate` |
| `client.key` | Matching unencrypted PEM private key | Second argument to `SetClientCertificate` |
| `company-roots.pem` | Trusted roots for verifying the server, only if system trust is insufficient | `SetCABundle` |

If the client chain and key are in **one PEM file**, use
`Session.SetClientCertificate('client.pem')`. Request-FP accepts the
[PEM formats used by Requests](https://requests.readthedocs.io/en/latest/user/advanced/#client-side-certificates).
Encrypted private keys and PKCS#12 files are unsupported. Request-FP
never prompts for a passphrase. Use absolute paths in services, restrict
key access to the service account and keep private keys out of source control.

### Scope and rotation

- A session binds its certificate to the base URL's scheme, host and
  effective port. Without a base URL, the first direct HTTPS call selects
  the origin. Set the HTTPS base URL first when possible.
- A redirect to another origin disables the client identity for the rest
  of that chain. This also applies to HTTP redirects to HTTPS. Direct
  HTTP calls do not load certificate files.
- `Session.SetClientCertificate('')` clears the identity. Changing or
  clearing it closes idle connections. If files change in place, call
  `Session.Close` so the next handshake reads the replacement.
- `Http.SetClientCertificate` applies to **all stateless HTTPS calls**
  until cleared. Use it only when you control all their destinations.
  New sessions start without a client certificate.

### Try mutual TLS locally

Save this as `mtls_demo.pas` in the repository root. The test harness
creates a temporary CA, an HTTPS server that requires a client certificate
and a client named `device`. It removes the files when the program exits.

```pascal
program mtls_demo;

{$mode objfpc}{$H+}

uses SysUtils, Request, Request.Session;

var
  Session: THttpSession;
  R: TResponse;
begin
  Session.SetBaseURL('https://localhost:' +
    GetEnvironmentVariable('REQUEST_FP_TEST_TLS_MTLS'));
  Session.SetCABundle(GetEnvironmentVariable('REQUEST_FP_TEST_CA'));
  Session.SetClientCertificate(
    GetEnvironmentVariable('REQUEST_FP_TEST_CLIENT_CERT'),
    GetEnvironmentVariable('REQUEST_FP_TEST_CLIENT_KEY'));
  R := Session.Get('/health');
  R.RaiseForStatus;
  WriteLn(R.StatusCode, '  ', R.Text, '  client=', R.HeaderValue('X-Fixture-Client'));
end.
```

Compile with `fpc -Fusrc mtls_demo.pas`. With Python and OpenSSL 3 on
your PATH, run `python tests/with_tls.py .\mtls_demo.exe` on Windows or
`python3 tests/with_tls.py ./mtls_demo` on Linux and macOS.

```text
200  ok  client=device
```

The fixture reports the identity it read from the TLS connection in
`X-Fixture-Client`. This header is specific to the example server.

## Handling a failed check

`ECertificateError` inherits from `ENetworkError`. Catch it first to separate
trust problems from a temporary outage. Request-FP never retries a failed
certificate check.

```pascal
try
  Response := Http.Get(URL);
except
  on E: ECertificateError do WriteLn('Check TLS certificates: ', E.Message);
  on E: ENetworkError do WriteLn('Connection failed: ', E.Message);
end;
```

With `Http.TryGet` or `Session.TryGet`, inspect `Attempt.Error` when
`Attempt.Success` is false. A certificate failure has status zero because
no HTTP response was accepted.

| Symptom | What to check |
| --- | --- |
| Hostname or IP mismatch | Compare the URL host with the certificate SANs. Correct the URL or reissue the certificate. |
| Untrusted chain or unknown issuer | Check that the server sends its intermediates and that the issuing root is trusted. Windows error `0x800B0109` indicates an untrusted root. |
| Expired or not yet valid | Check the system clock and validity dates throughout the chain. |
| Cannot load the PEM CA bundle | Check the path, read permissions and PEM format. |
| Cannot load the PEM client chain | Check that the first file contains the client certificate and the process can read it. |
| Matching unencrypted private key required | Check the key path, file format and whether the key belongs to the client certificate. |
| Server closes the connection during authentication | Check that the server trusts the client issuer, the client chain includes intermediates and the certificate is valid for client authentication. A server rejection can surface as a network error before any HTTP response. |
| Works locally but fails in a Linux container | Install CA certificates in the runtime image. Check `SSL_CERT_FILE` and `SSL_CERT_DIR` overrides. |

`EnsureSSL` checks library loading. A successful HTTPS request also checks
the identity of that particular server. See [how the trust checks work](TECHNICAL-DETAILS.md#https-verification).

## Windows setup

HTTPS requires OpenSSL DLLs whose architecture matches the executable.

| Executable | OpenSSL 3 DLLs |
| --- | --- |
| 64-bit | `libssl-3-x64.dll`, `libcrypto-3-x64.dll` |
| 32-bit | `libssl-3.dll`, `libcrypto-3.dll` |

Put both DLLs beside the executable or add their installation directory to
`PATH`.

FPC 3.2.2 has an unusual Windows compatibility issue: its bindings support
OpenSSL 3, but its loader does not try the OpenSSL 3 filenames. Request-FP
v1.3.0 handles this automatically by selecting the OpenSSL 3 names first and
retaining FPC's OpenSSL 1.1 fallback. You do not need to modify FPC, rename
system DLLs, or add special code to your application.

See [OpenSSL version selection](OPENSSL-VERSION-SELECTION.md) for the exact
loading behavior and troubleshooting steps.

## Linux setup

Install the distribution's OpenSSL 3 runtime. For example:

```bash
sudo apt-get install libssl3 ca-certificates       # Debian/Ubuntu
sudo dnf install openssl-libs ca-certificates      # Fedora/RHEL
```

FPC 3.2.2 only finds OpenSSL 3 through the unversioned `libssl.so` link that
the `-dev` package installs. Since v1.5.0, Request-FP also adds `.3` to FPC's
version search, so the development package is optional.

## macOS setup

```bash
brew install openssl@3
```

macOS does not let applications load its own `libcrypto`, and FPC does not
search Homebrew's directory. Request-FP looks for OpenSSL 3 in
`/opt/homebrew/opt/openssl@3/lib` (Apple silicon),
`/usr/local/opt/openssl@3/lib` (Intel), and `/opt/local/lib` (MacPorts).

## Enforcing HTTPS in an application

If your application must reject plain HTTP, validate URLs at its boundary:

```pascal
function SecureGet(const URL: string): TResponse;
begin
  if Pos('https://', LowerCase(URL)) <> 1 then
    raise ERequestError.Create('Only HTTPS URLs are allowed');
  Result := Http.Get(URL);
end;
```

This is an application policy; Request-FP does not silently rewrite URLs.

## Diagnostics

Build the included diagnostic example:

```powershell
cd examples\ssl_debug
lazbuild --build-mode=Debug ssl_debug.lpi
.\ssl_debug.exe
```

On Windows, debug output includes the executable architecture, OpenSSL
version, and actual DLL paths:

```text
[DEBUG] Initializing OpenSSL...
[DEBUG] OpenSSL initialized successfully (Windows)
[DEBUG] libssl loaded from: C:\Program Files\OpenSSL\bin\libssl-3-x64.dll
[DEBUG] libcrypto loaded from: C:\Program Files\OpenSSL\bin\libcrypto-3-x64.dll
[DEBUG] OpenSSL version: OpenSSL 3.6.3 ...
```

You can also check what is visible through `PATH`:

```powershell
where.exe libssl-3-x64.dll
where.exe libcrypto-3-x64.dll
```

## Common failures

### Could not initialize OpenSSL library

Check that:

- both DLLs are present;
- their architecture matches the executable;
- they came from the same OpenSSL build; and
- their directory is beside the executable or on `PATH`.

### OpenSSL works in a terminal but Request-FP cannot initialize it

`openssl.exe version` only proves that the command-line program can find its
own libraries. Run `examples/ssl_debug` to verify what the FPC application
loads.

### The wrong version is loaded

Windows searches the executable directory before most `PATH` locations.
Place the intended pair beside the executable, then use the debug example to
confirm the loaded paths. Do not rename or remove DLLs from `System32`.

## See also

- [OpenSSL version selection](OPENSSL-VERSION-SELECTION.md)
- [Technical details](TECHNICAL-DETAILS.md#windows-openssl-3-loading-with-fpc-322)
- [SSL debug example](https://github.com/ikelaiah/request-fp/tree/main/examples/ssl_debug)
- [API reference](Request.md)
