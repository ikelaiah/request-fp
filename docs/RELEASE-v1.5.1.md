# Request-FP v1.5.1 release notes

**Release date:** December 10, 2026

Bug-fix release. No API changes.

## Fixes

- **FPC 3.3.1 (main):** builds again, e.g. with Unleashed Pascal. FPC main's
  `openssl` unit removed `DLLSSLName` / `DLLUtilName`, which caused
  `Identifier not found "DLLSSLName"`. The OpenSSL 3 name overrides now only
  apply to FPC 3.2.x; FPC 3.3.1 already looks for OpenSSL 3 first.
- **macOS on FPC 3.3.1:** Homebrew and MacPorts OpenSSL 3 are passed to the
  new loader as full library paths.
- **FPC 3.2.2:** `Request.pas` compiles without warnings. Debug output is
  behind `{$IFDEF DEBUG}`, and uses `OpenSSLGetVersion` instead of the
  deprecated `SSLeay_version`.
