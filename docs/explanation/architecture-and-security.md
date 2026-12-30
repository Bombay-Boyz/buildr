# Explanation: Architecture, Security & Design Rationale

## 1. Internal Library Topology

`buildr.cabal` splits the codebase into five private internal libraries plus one narrow public facade (`lib:buildr` exposing `Buildr.Core` and its 11 pure re-exported modules):

```mermaid
flowchart BT
    proto["buildr-protocol (pure + Exception)"]
    core["buildr-core (pure)"]
    render["buildr-render (pure)"]
    ipc["buildr-ipc (src-posix/ or src-windows/)"]
    cli["buildr-cli"]
    pub["lib:buildr (Buildr.Core facade)"]
    core --> proto
    render --> proto
    render --> core
    ipc --> proto
    ipc --> core
    ipc --> render
    cli --> proto
    cli --> core
    cli --> render
    cli --> ipc
    pub --> proto
    pub --> core
    pub --> render
```

An executable architecture test (`runArchitectureTest` in `test/Audit/Core.hs`) enforces a 6-layer DAG (`foundation < protocol < core < render < adapter < cli`), forbids `IO` signatures in pure modules, and verifies `consolePrintAbove` accepts only `SafeText`.

All non-test Haskell sources are **CPP-free**; platform implementations live in `src-posix/Buildr/Platform/` and `src-windows/Buildr/Platform/`, selected by `if os(windows)` in `buildr.cabal`.

## 2. IPC Security & Trust Model

See also [`SECURITY.md`](../../SECURITY.md). Key defenses:

- **Terminal escape-sequence sanitization (`Buildr.Terminal.Sanitize`):** Untrusted text from GHC, Cabal, diagnostics, filenames, and store-log tails is converted to opaque `SafeText`. Only printable text, `\t`, `\n`, and `SGR` (`ESC[..m`) survive in `SgrOnly` mode; `StripAll` strips even `SGR` when non-TTY or `NO_COLOR` is set.
- **POSIX private session directories:** `lstat` verifies the parent is not a symlink and is owned by the real UID; each session dir is created exclusively (`mkdir(0700)`) with a 128-bit `/dev/urandom` nonce and checked against the 100-byte Unix `sun_path` limit (short `/tmp/b-<uid>` fallback).
- **Windows Named Pipes:** Created with `PIPE_REJECT_REMOTE_CLIENTS`, `SECURITY_SQOS_PRESENT | SECURITY_ANONYMOUS`, a PID + monotonic clock + 128-bit random nonce, and an owner-only SDDL DACL (`D:P(A;;GA;;;OW)(A;;GA;;;SY)(A;;GA;;;BA)`). Pipe creation fails closed if constructing `SECURITY_ATTRIBUTES` fails; Win32 calls are paired atomically with `GetLastError()` in `cbits/win32_ipc.c`. *(178/178 tests verified green in Windows CI run [`52695491978`](https://github.com/Bombay-Boyz/buildr/actions/runs/52695491978); manual second-user ACL verification remains pending.)*
- **IPC worker shutdown safety:** `Buildr.Ipc` bounds concurrency via `WorkerSem` (uninterruptible fast path while slots are available) and registers/cleans up workers under `uninterruptibleMask_` so `cancel (ishAccept h)` cannot silently drop an already-accepted connection during shutdown.
- **Bounded framing:** `feedIpcBuffer` caps frames at 1 MiB, discards oversized frames without buffering, and tracks malformed / out-of-order counts.
- **OS advisory locking (`Buildr.Lock`):** `filelock` (`flock` / `LockFileEx`) replaces directory-based locks so the kernel releases locks automatically on `SIGKILL`.
- **Durable atomic writes (`Buildr.Utf8`):** `writeFileAtomic` preserves file mode, flushes, closes, `fsync`s the temp file and parent directory (POSIX), and renames atomically. Rewrite paths (`Hinsight`, `theme use`) decode strictly (`readUtf8Strict`) so invalid bytes are never rewritten as `U+FFFD`.

## 3. Visual & Honesty Principles (Tufte)

- **Graphical integrity (lie factor = 1):** Every displayed number traces to GHC, Cabal, the monotonic clock, or the build history cache (checked by QuickCheck property `prop_everyDisplayedNumberTracesToEvents`).
- **No invented ETAs:** Overall remaining-time estimates are withheld unless *every* remaining module has history.
- **Distinction without colour:** Every state is uniquely identifiable by glyph, position, and label across 3 glyph tiers (Rich Unicode, Basic UTF-8, strict 7-bit ASCII). Colour is WCAG 2.1 AA checked across 21 text roles plus Viénot 1999 CVD checks.
- **Time and position over count:** `buildr timeline` renders slot-by-time lanes directly from trace timestamps; `renderWeightedOverallBar` labels `(by time)` vs `(by count)`; `renderSparkline` shows history trends inline.
- **Unified interactive rendering (`brick`/`vty`):** See [Terminal Backend Decision](../terminal-backend-decision.md) for why `buildr` uses `brick`/`vty` (alternate screen, line diffing, stay-open inspector) with `Buildr.Text` for non-interactive and `--no-wait` output.
