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

### Architecture, Packaging & Tooling
- **Internal library split (`M-04`):** Split `buildr.cabal` into 5 private internal libraries (`buildr-protocol`, `buildr-core`, `buildr-render`, `buildr-ipc`, `buildr-cli`) with dedicated `src-*` source directories; narrowed the public `buildr` library to `Buildr.Core` (+ re-exports of the 9 stable API modules) with zero IO/OS dependencies; moved benchmarks into `benchmark buildr-bench` (`bench/`).
- **Platform separation (`M-05`):** Moved all POSIX/Windows code behind `src-posix/Buildr/Platform/` and `src-windows/Buildr/Platform/` (`Fs`, `Ipc`, `Shim`, `Signal`, `Terminal`) selected via `if os(windows)` in `buildr.cabal`; removed `CPP` from `default-extensions` (zero CPP directives remain in non-test sources).
- **Maintained TOML & CLI parsers (`M-06`):** Replaced the hand-rolled TOML parser in `Buildr.Config` with `toml-reader` (strict value types; rejects unknown keys in top-level and active sections while ignoring unrelated sections like `[custom]`). Replaced manual CLI parsing in `Buildr.Cli.Args` with `optparse-applicative` while preserving `--` and unrecognized Cabal flag passthrough.
- **Windows FFI consolidation & hardening (`M-07`):** Consolidated remaining Windows FFI into `Buildr.Platform.Win32` using `CApiFFI`, reused `System.Win32.File.closeHandle`, added owner-only `SECURITY_ATTRIBUTES` DACL (`D:P(A;;GA;;;OW)(A;;GA;;;SY)(A;;GA;;;BA)`) for Named Pipes, switched Windows session dirs to PID + clock + 128-bit random nonce, and added a 64-client concurrent IPC + platform runtime test (`runWindowsRuntimeTests`). *Windows CI runtime confirmation remains pending.*
- **Event-driven watch mode (`M-10`):** Added `WatchBackend` (`fsnotifyBackend` via `System.FSNotify` + `pollingBackend` fallback + `selectWatchBackend` probe) in `Buildr.Cli.Watch`; `fsnotifyBackend` now performs incremental single-path re-fingerprinting (`applyPathUpdate`, canonicalizing parent directories for deleted/symlinked paths) with full-scan recovery on incomplete updates, and `runWatchRaceTests` verifies `WatchBackendFsNotify` runs with a single baseline scan when available. *Windows pipe-accept spike remains open.*
- **IPC worker leak fix:** Held the `workers` map lock across `asyncWithUnmask` and `Map.insert` in `spawnWorker` and forced map updates strictly (`$!`) inside `modifyMVar_`, eliminating a race and lazy thunk chain that retained finished `Async`/`ThreadId`/TSO stacks (`B2` peak memory dropped from `1.6–3.2 GB` to `12 MB` over 100k connections).
- **RTS tuning (`L-02`):** Changed `buildr` / `cabal-buildr` RTS options from `-N` to `-N2 -qn2 -A16m` (46% less CPU time, 34% lower elapsed time, and 43.5% → 56.8% elapsed productivity on a 1.5 MB trace on macOS arm64 / GHC 9.10.3).
- **Canonical Event Protocol v1 dialect (`L-08`):** Dropped legacy fallback field aliases from `Buildr.Event.Protocol` and migrated `fixtures/sample-success.jsonl` and `fixtures/sample-failure.jsonl` to canonical keys (1,305 events across 13 files validated with 0 errors).
- **Test & benchmark harness (`M-11`, `M-14`, `M-13`):** Migrated `buildr-test` to `tasty` / `tasty-hunit` / `tasty-quickcheck` (preserving `B4` transparency as a hard test), moved `B1`/`B2`/`B8` to `tasty-bench` with CI CSV artifact uploads, and added `test/Audit/Stress.hs` (8 fast fuzz, chunk-invariance, extreme-dims, Unicode-adversary, clock-anomaly, 1 MB TOML, back-pressure, and 32-worker stress checks). Total suite: 143 passing tests.
- **CI supply-chain hardening (`M-15`):** Pinned all GitHub Actions in `.github/workflows/ci.yml` to 40-char commit SHAs, added `bench` CSV artifact upload, updated `hlint` paths for `src-*`/`bench`, and added a `fourmolu --mode check` job (`continue-on-error: true` until first format pass).
- **GHC capability detection, typed output boundary & contract fixtures (`§10`):**
  - Added `Buildr.Ghc.Output` (`buildr-protocol`) as the single pure classifier for GHC stdout/stderr/JSON lines; unrecognised JSON diagnostics and malformed timing lines emit `PayloadOpaque` (`unrecognised-json` / `unrecognised-timing`), recorded in `bmAnomalies` and surfaced in summaries instead of silently dropped.
  - Added `parseGhcInfo` / `probeGhcCapabilities` (`Buildr.Cli.Toolchain`) probing `ghc --info`; older or unrecognised compilers emit an explicit notice and set `BUILDR_GHC_PASSTHROUGH=1` so `buildr-ghc` runs `ghc` unmodified.
  - Recorded real **GHC 9.10.3 / cabal 3.16.1.0** contract fixtures under `fixtures/ghc/9.10.3/` (`ghc-info.txt`, `compiling.txt`, `timings.txt`, `diagnostics.jsonl`, `hi-diff.txt`, `plan.json`), added `test/Audit/GhcContract.hs` (suite now 152 passing tests), expanded `scripts/test-differential.py` to **7 cases** (clean DAG `-j2`, warning, error cascade, `.hs-boot` cycle, seeded random 10-module DAG `-j4`, TemplateHaskell + CPP, and multi-package `lib`/`exe`/`test`/`bench`, with full JSON Schema validation, `.hi` byte/ABI parity (`B4`), and executable stdout comparison against plain `cabal build`), published `docs/ghc-support-policy.md`, added `stackage-lts` and experimental GHC 9.14.1/9.14.2 / `--prefer-oldest` / `allow-newer` CI jobs, and added `scripts/hpc-coverage.py` enforcing an **85%** pure-core expression coverage gate (measured **88.2%**, 13,931/15,795 across `buildr-protocol`, `buildr-core`, and `buildr-render`).
- **Distribution, exporters & shell completions (`M-16`):**
  - Added pure `Buildr.Export` (`buildr-core`) implementing **SARIF 2.1.0** (`--sarif`), **Chrome Trace / Perfetto** JSON (`--chrome-trace`), **`$GITHUB_STEP_SUMMARY`** Markdown output (auto-appended when env var is set), and **shell completions** (`buildr completions bash|zsh|fish`).
  - Added `test/Audit/Export.hs` (suite now 156 passing tests), tag-triggered `.github/workflows/release.yml` (all actions SHA-pinned; builds Linux/macOS/Windows binaries, completions, `sdist`, SHA-256 checksums), and `flake.nix`.
- **Tufte visualisation improvements (`§7`, complete):**
  - Added `buildr timeline FILE.jsonl [--width COLS] [--theme NAME]` and `buildr replay FILE.jsonl --view lanes` backed by pure `Buildr.View.Timeline` (slot-by-time lanes, full dependency-chain critical-path highlighting via `mkTopo` with single-longest-span fallback, ASCII fallback, shell completions updated).
  - Added `renderSparkline` (`▁▂▃▄▅▆▇█` / `._-=+*#%`, wired into `buildr stats` slowest-module rows with run counts), `renderWeightedOverallBar` (weights by expected duration when all modules have history, honestly labelling `(by time)` vs `(by count)`, wired into live `Graph` via `renderGraphViewWithHistory` and `Dashboard` `renderMetricsLine`), and `renderMosaicViewWithDuration` (block-height duration channel relative to median).
  - Replaced diagonal crosshatch `╳` with quiet stipple `░` in both `renderOverallBarThemed` and `Buildr.Grammar.renderSegmentedBarWithSet` (`.` in ASCII mode), and added left-margin critical-path markers (`▎` / `│` / `>`) in `Buildr.Dashboard.Layout`.
  - De-duplicated failure/blocked summaries in `Buildr.View.Summary.renderSummaryBlockWithCaps` (segmented bar + single trailing count label, freeing the line immediately underneath for `First error:` without repeating `Errors:` headers).
  - Expanded `test/Audit/Tufte.hs` to 9 tests (suite now **165 passing tests**).
- **Hardening, fault injection & nightly CI (`M-13` / `§6`):**
  - Expanded `H-02` lock contention test in `test/Audit/Runtime.hs` from 24 to **32 concurrent OS processes** while a separate lock holder is `SIGKILL`ed mid-flight, and added read-only cache directory fault-injection proving `writeFileAtomic` preserves existing valid files intact.
  - Added live end-to-end `scripts/test-escape-injection.py` (`H-01`: OSC 52 / OSC 0 / CSI 2J / CSI 1A / `U+009B` inside a real GHC `{-# WARNING #-}`, wired into CI), added `--chaos N` randomized resize mode to `scripts/test-resize.py`, and added scheduled `.github/workflows/nightly.yml` (high-count `QC_MAX_SUCCESS=10000`, escape E2E + fault injection + 1,000-resize PTY chaos, `clang-producer`, and non-blocking GHC HEAD canary; all actions SHA-pinned).
  - Expanded `test/Audit/Stress.hs` with a **64-client abrupt-disconnect storm** (32 valid × 50 events + 32 immediate disconnects, zero valid loss) and **55k-entry history pruning** cap verification (suite now **167 passing tests**).
  - Added `scripts/test-fault-injection.py` testing `EMFILE` (`ulimit -n 32`) on `replay`, **10 MB corrupt history cache** warning/recovery on `stats`, and read-only `--record` sink rejection; wired into `.github/workflows/nightly.yml`.
- **Diataxis documentation & README restructure (`M-18` / `§8`):**
  - Added `docs/index.md`, `docs/book.toml`, `docs/SUMMARY.md` (`mdBook`-ready), 4 tutorials (`docs/tutorials/`), 3 how-to guides (`docs/how-to/`), CLI/config/env reference (`docs/reference/configuration-and-env.md`), and architecture/security/Tufte explanation (`docs/explanation/architecture-and-security.md`).
  - Added `scripts/render-terminal-svg.py` and generated real SVG screenshots (`docs/assets/dashboard-demo.svg`, `docs/assets/timeline-demo.svg`) embedded in `README.md` and `docs/tutorials/reading-the-dashboard.md`, added `scripts/update-readme-benchmarks.py` for CI `bench-results.csv` updates, and added an `mdbook` build job to `.github/workflows/ci.yml`.
  - Restructured `README.md` into value statement, install, 60-second quickstart, highlights, compatibility, verified benchmarks, and Diataxis links (relative links verified offline).
  - Fixed `scripts/validate-schema.py` to skip raw GHC JSON fixtures under `fixtures/ghc/`.
- **CI quality gates & supply-chain automation (`M-15`):**
  - Added `.github/dependabot.yml` for weekly grouped `github-actions` SHA updates.
  - Added `scripts/haddock-coverage.sh` (verified **97.0%**, 424/437 across 30 core/protocol/render modules with zero modules below 70%, wired as a **95%** blocking threshold in CI).
  - Added `scripts/check-api-surface.sh` + checked-in baseline `schema/public-api-v0.1.txt` guarding public `lib:buildr` and `buildr-protocol` module exports in CI.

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
- Windows runtime verification on `windows-latest` CI remains pending confirmation (owner-only pipe ACL, random nonce, `CApiFFI` consolidation, and 64-client test are implemented in `Buildr.Platform.Win32` / `runWindowsRuntimeTests`).
- Windows Named Pipe accept still uses `PIPE_NOWAIT` polling (`M-10` spike pending on Windows).
- Interactive terminal matrix (`iTerm2`, `Terminal.app`, `Ghostty`, `tmux`) and usability study remain to be completed.
- Replace `YYYY-mm-dd` when cutting the `0.1.0.0` tag.
