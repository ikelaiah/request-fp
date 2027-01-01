# Contributing to Request-FP

Thank you for helping make Request-FP easier and more reliable.

## Prerequisites

- Free Pascal 3.2.2+
- Lazarus 4.8+
- `lazbuild` available on `PATH`
- Python 3.8+ and the OpenSSL 3 libraries and CLI for the local HTTPS tests
- Git

CI runs on Windows, Linux and macOS.

## Get started

1. Fork and clone the repository:

   ```bash
   git clone https://github.com/YOUR-USERNAME/request-fp.git
   cd request-fp
   ```

2. Create a branch:

   ```bash
   git switch -c feature/short-description
   ```

3. Make the change, add tests where appropriate, and update the relevant
   documentation.

## Build every example

The bulk-build scripts discover all Lazarus projects below `examples/`, skip
backup directories, clean `example-bin/`, and build everything in Release
mode.

Windows PowerShell:

```powershell
.\build-examples.ps1
```

If required by the local execution policy:

```powershell
powershell -ExecutionPolicy Bypass -File .\build-examples.ps1
```

Linux or Git Bash:

```bash
bash ./build-examples.sh
```

Successful builds are placed in `example-bin/`, which is intentionally ignored
by Git.

## Build and run the tests

The run scripts start `tests/http_fixture.py` and use `tests/with_tls.py`
to generate temporary CA, intermediate and server certificates. The TLS
suite runs against loopback servers without modifying system trust. Use
OpenSSL 3 on `PATH` (on macOS, prepend `$(brew --prefix openssl@3)/bin`).
Running the test executable directly skips the TLS suite.

```bash
./run-tests.sh                # Linux, macOS, Git Bash
./run-tests.sh --leak-check   # must report 0 unfreed memory blocks
```

```powershell
.\run-tests.ps1
.\run-tests.ps1 -LeakCheck
```

- Both scripts use `lazbuild` when available and `fpc` otherwise (`--fpc` /
  `-Fpc` forces `fpc`).
- Pass runner options after `--` (bash) or with `-RunnerArgs` (PowerShell),
  for example `./run-tests.sh -- --suite=Test29_PatchAndHead --format=plain`.
- To test against another server, set `REQUEST_FP_TEST_BASE_URL` (for example
  `https://httpbin.org`); the local server is then not started. Some tests
  use routes that only the local server provides.
- New tests that need a server route should add it to `tests/http_fixture.py`.

## Code guidelines

- Use two spaces for indentation and no tabs.
- Follow existing Object Pascal naming and layout.
- Keep public APIs small, explicit, and backward compatible where practical.
- Use `try..finally` for owned resources.
- Raise `ERequestError` with actionable messages for request failures.
- Document new public APIs and add a short usage example.
- Prefer focused changes over unrelated cleanup.

## Documentation checklist

For user-facing changes, review:

- `README.md`
- `docs/Request.md`
- `docs/Request.Session.md`
- `docs/cheat-sheet.md`
- relevant programs under `examples/`
- `CHANGELOG.md`
- `docs/RELEASE-vX.Y.Z.md` (and add it to `docs/layout.md`)
- `docs/PR-vX.Y.Z.md`

### Documentation site

The site is built with [DocSprout](https://github.com/ikelaiah/docsprout)
from `docs/`. `docs/layout.md` decides which pages are published and in what
order; `docs/docsprout.json` holds the name, colours, banner, and home-page
cards. Pages deploy to GitHub Pages from `main`.

```bash
python -m pip install "https://github.com/ikelaiah/docsprout/archive/refs/tags/v1.22.0.zip"
docsprout serve          # preview at http://127.0.0.1:8000
docsprout check          # what CI runs
docsprout audit --strict
```

- Link only to pages under `docs/`; use full GitHub URLs for other files.
- Diagrams are SVGs in `docs/assets/` with a light and a dark colour scheme.

## Commit messages

Use a concise Conventional Commit subject:

```text
feat: add request timeout options
fix: preserve response headers across redirects
docs: clarify OpenSSL setup on Windows
```

Add a body when several user-visible changes need explanation.

## Pull request checklist

Before opening a pull request:

- [ ] The test project compiles.
- [ ] The relevant tests pass.
- [ ] Both platform scripts remain syntactically valid.
- [ ] All examples compile with the bulk-build script.
- [ ] Public API changes are documented.
- [ ] `CHANGELOG.md` is updated.
- [ ] No generated files from `example-bin/` are committed.
- [ ] `git diff --check` passes.

## Reporting bugs

Include:

- operating system;
- FPC and Lazarus versions;
- Request-FP version;
- a minimal reproducible example;
- the full exception message; and
- OpenSSL version/architecture when HTTPS is involved.

Please follow the repository issue template when one is available.

## Code of conduct and license

Contributors must follow [CODE_OF_CONDUCT.md](CODE_OF_CONDUCT.md). By
contributing, you agree that your work is licensed under the
[MIT License](LICENSE.md).
