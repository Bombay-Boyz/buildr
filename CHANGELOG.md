# Changelog

All notable changes to `buildr` are documented here. Format loosely follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/) and [PVP](https://pvp.haskell.org/).

## Unreleased

### Security & Robustness
- **Terminal escape-sequence sanitization:** Added `Buildr.Terminal.Sanitize` (`SafeText` allow-list) and routed forwarded GHC/Cabal stderr and stdout, diagnostic formatters, GitHub Actions CI annotations, store-log tails, typed-hole output, and dashboard labels through it. Uses `StripAll` when colour is disabled or output is not a TTY, and `SgrOnly` otherwise.
- **Cross-process advisory locking:** Replaced the directory-based lock with OS advisory locking (`filelock`) in a dedicated `Buildr.Lock` module with bounded exponential backoff and typed `PersistLockTimeout` / `PersistIoFailure` errors.
- **Atomic, durable persistence:** `writeFileAtomic` now checks `fsync` return codes on POSIX (ignoring only unsupported-dir errors like `EINVAL`/`EROFS`/`EOPNOTSUPP`/`EBADF`), preserves destination file modes, flushes before rename, and `fsync`s the parent directory.
- **Strict UTF-8 on rewrite paths:** `buildr theme use` and typed-hole editing decode strictly and refuse to modify non-UTF-8 files.
- **POSIX IPC directory hardening:** Runtime directories are pre-checked with `lstat` to reject symlinks and wrong ownership; session directories are created exclusively (`mkdir(0700)`, retrying on `EEXIST`) with 128-bit `/dev/urandom` nonces and verified against the 100-byte Unix `sun_path` limit (short `/tmp/b-<uid>` fallback).
- **Async-exception safety:** Added `Buildr.Exception` (`trySync`, `tryIO`, `handleIO`, `ignoreIO`, `ignoreSync`, `renderException`) and migrated synchronous exception handling across the codebase so async exceptions always propagate.
- **Total critical-path ordering:** Introduced `Buildr.Dashboard.Topo` / `mkTopo` to validate and deduplicate edges explicitly, surface dropped dangling/self/duplicate edges in `cpPartialGraph`, and eliminate partial `Map.!` / `minimum` / `maximum` calls.

### Packaging, CI & Governance
- Removed `flags: +dev` (`-Werror`) from `cabal.project` so end-user installs stay resilient across GHC versions; moved strict `-Werror`, tests, benchmarks, and pinned `index-state` into `cabal.project.ci`.
- Added `extra-source-files` for fixtures/examples and `test/TestPaths.hs` (`BUILDR_TEST_ROOT`, fail-loud missing fixtures) so tests run from unpacked `sdist` tarballs.
- Expanded CI with `sdist-check` (Linux/macOS/Windows, asserting no `-Werror`), offline Markdown link checking (`lychee.toml`), `permissions: contents: read`, and concurrency cancellation.
- Tightened `base >=4.20 && <4.23`, added `tested-with` (`GHC 9.10.1 / 9.10.3 / 9.12.2`), enabled `DerivingStrategies` / `-Wmissing-deriving-strategies` / `-Wunused-packages`, removed unused executable/test dependencies, and added `.hlint.yaml`.
- Added `CONTRIBUTING.md`, `SECURITY.md`, `CODE_OF_CONDUCT.md`, `.github/PULL_REQUEST_TEMPLATE.md`, and `.github/CODEOWNERS`.
- Removed dead links to unpublished internal documents from `README.md` and examples; replaced remaining `show ex` error messages with `displayException` / `describeIpcError`.

---

## 0.1.0.0 -- YYYY-mm-dd (draft)

First release of `buildr`: a compilation renderer and build front-end for Haskell (GHC 9.10+ and cabal-install 3.12–3.16).

### Added
- **Default `Dashboard` view** (`--view dashboard|graph|zen|mosaic|plain|linear`, plus `compact` alias for `zen`): responsive breakpoints, height budgeting, fixed `Stage`/`Time` columns, `Package -> Component -> Module` grouping and folding, deduplicated diagnostics, largest-remainder top-4 + `Other` phase distribution, deterministic Kahn critical path (excluding `{-# SOURCE #-}` edges), 6 finality labels, and automatic `ViewPlain` fallback when output is not a TTY.
- **Event Protocol v1 & Visual Grammar v1:** Structured JSONL streaming with strict stream validation, `--json -` stdout isolation, per-run `--record` trace sinks, interactive `buildr replay` controls, and 4-tier colour / 3-tier glyph fallback (`LC_ALL > LC_CTYPE > LANG`, pure-ASCII safety).
- **Transparent `buildr-ghc` wrapper & `cabal-buildr` command:** Parses `[k of n] Compiling M` and `-ddump-timings` (preserving `0 ms` sub-millisecond phases), passes through queries and unmodified invocations when `BUILDR_SOCKET` is unset, and leaves build artifacts byte-identical.
- **Honest summaries, history & comparison:** Out-of-sample rolling-origin MAE/MAPE in `buildr stats`, 3-state rebuild causes in `buildr why`, history & summary format v2 keyed by real toolchain and job slots, capped 50,000-entry history cache, single-line no-op builds, and grouped diagnostics with store-log tails.
- **Interactive TUI, editor & theme tooling:** `LiveConsole` inline frame painting (DEC 2026 synchronized output, cell-accurate Unicode width/truncation, 15 fps cap), safe OSC 8 hyperlinks and SGR 59 undercurl resets, stateful LSP 3.17 adapter with UTF-16 columns, stale-safe atomic typed-hole edits (with matching `hinsight`), WCAG 2.1 AA contrast checking across 21 text-bearing roles, and strict theme TOML parsing/escaping.
- **Multi-package & locale support:** Reads `plan.json` package directories and multiline/quoted `hs-source-dirs`; supports nested comments, `.lhs`, post-`qualified`, and `.hs-boot` graph discovery; transliterates output under `LANG=C` and reads project files as UTF-8.
- **Diagnostics & environment checks:** `buildr doctor` reports `Pass | Warning | Blocker` checks (Cabal `3.12`–`3.16`, GHC `>= 9.10`, `buildr-ghc` presence) and exits non-zero on blockers.
- **Watch mode & cancellation:** Content-aware polling watcher (`buildr watch`, `.hs-boot`/`cabal.project.freeze`, race-free generation hand-off) and single-layer cancellation settlement with clean terminal restoration.
- **Windows portability code:** Named Pipe IPC (`PIPE_REJECT_REMOTE_CLIENTS`), `.exe` copy shim, kill-on-close Job Object, and `ENABLE_VIRTUAL_TERMINAL_PROCESSING` console init.
- **Examples & scripts:** Recorded demo traces under `examples/`, non-Haskell `examples/clang-producer` example, portable `scripts/bench-overhead.sh`, `scripts/test-resize.py`, `scripts/record-demo-traces.sh`, and `scripts/typecheck-windows.sh`.

### Known Limitations Before Final Tag
- Windows runtime verification on `windows-latest` CI (plus owner-only pipe ACL hardening) is pending confirmation.
- Interactive terminal matrix (`iTerm2`, `Terminal.app`, `Ghostty`, `tmux`) and usability study remain to be completed.
- Replace `YYYY-mm-dd` when cutting the `0.1.0.0` tag.
