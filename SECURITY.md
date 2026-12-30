# Security Policy

## Reporting a Vulnerability

If you discover a security issue in `buildr` (such as terminal escape-sequence injection, IPC hijacking, symlink attacks, or unintended file modification), please **do not** open a public issue.

Instead, report it privately via GitHub Security Advisories for `Bombay-Boyz/buildr` with reproduction steps, affected version/commit, and expected impact.

## Trust Model & Security Boundaries

### 1. Untrusted Build Output (Terminal Injection)
- Compiler diagnostics, warnings, file paths, module names, package names, and Cabal store logs are treated as **untrusted input**.
- Console-printing paths pass through `Buildr.Terminal.Sanitize` (`SafeText` allow-list):
  - `SgrOnly` permits printable text, `\t`, `\n`, and validated SGR sequences (`ESC [ <0-9;:>{0..64} m`).
  - `StripAll` removes SGR as well (used when colour is disabled or output is not a TTY).
  - OSC 52 (clipboard), OSC 0 (title), cursor movement, C1 controls (e.g. `U+009B`), bare `\r`, and NUL are neutralised.
- GitHub Actions workflow-command output (`--view plain` CI annotations) strips escape sequences and embedded newlines.

### 2. Local IPC Channel
- **POSIX:** Each session creates a private directory under `$XDG_RUNTIME_DIR/buildr` (or `<tmp>/buildr-<uid>`) verified with `lstat` (rejecting symlinks and wrong ownership) and mode `0700`. Session directories are created exclusively (`mkdir(0700)`, retrying on `EEXIST`) with 128-bit `/dev/urandom` nonces and checked against the 100-byte Unix `sun_path` limit (short `/tmp/b-<uid>` fallback).
- **Windows:** Uses per-session Named Pipes (`PIPE_REJECT_REMOTE_CLIENTS`, `SECURITY_SQOS_PRESENT | SECURITY_ANONYMOUS`, owner-only SDDL DACL, fail-closed). Verified in Windows CI; manual second-user ACL verification remains pending.
- IPC framing is bounded to 1 MiB per frame with per-connection monotonic sequence validation.

### 3. Source & Config Rewriting
- Rewrite paths (`applyHoleFitToFileChecked` and `buildr theme use`) use strict UTF-8 decoding and refuse to modify non-UTF-8 files.
- Writes use same-directory temp files, `fsync` (checking return codes on POSIX), permission preservation, atomic rename, and parent-directory `fsync`.
- Advisory file locks (`filelock`) assume a local filesystem.

## Supported Versions

`buildr` is currently pre-`1.0` (`0.2.0.0`). Fixes are shipped on `main`.
