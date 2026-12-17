# Revision history for buildr

## Unreleased — hardening (technical audit, 30 Nov 2026)

* R-01: live view repaints in place (rewind to frame origin, clear to end of screen, clip to rows-1, DEC 2026 synchronized output). Tested against a VT emulator over 10,000 frames.
* R-02: benchmarks force the work they time; B2 no longer divides by hard-coded build durations; B8 no longer asserts a constant. README figures replaced with reproducible ones; `scripts/bench-overhead.sh` added for real cabal overhead.
* R-04: Cabal child spawned with `use_process_jobs` (Win32 Job Object). Windows claims in README reduced to what is implemented.
* R-05: removed `throwTo undefined` from the Windows cancellation path.
* R-06: cell-accurate Unicode width and truncation (CJK, emoji, combining marks, ZWJ).
* R-07: `foldl'` throughout the model (was `foldl`; 72 MiB residency at -O0 on 300k events, now ~0).
* R-08: `BuildLifecycle` sum type replaces the `bmCompleted` + `bmOutcome` field pair.
* R-09: exact, tiered unit resolution; ambiguous references are counted in `bmUnresolved`, never resolved by map order.
* R-11: IPC frames bounded at 1 MiB without buffering; malformed / wrong-version frames counted and reported; socket moved to a private per-user, per-session directory.
* Fix: `plan.json` parsing failed on cabal-install 3.12 units that nest `depends` under `components`.
* Wrapper reported one fake module (`Unknown`) per GHC invocation and never parsed phase timings (they are on stdout, it read stderr). It now reads GHC's `[k of n] Compiling M` and per-module `-ddump-timings` lines, hides only its own dump (incl. multi-line Simplifier entries), and numbers events per connection; the server drops replayed/reordered frames (R-11).
* History recorded every module as 100 ms / 1024 B with a hard-coded toolchain; it now records measured values and the real ghc/cabal versions.
* Modules with compile errors are now `failed` (nothing set that state before); interrupted ones `not reached`. Live builds record a real `BuildDone`.
* R-08: `UnitId` / `PackageName` / `ModuleName` newtypes (wire format unchanged). Found a store-log keyed by package name instead of unit id.
* R-10: `Buildr.Cli` split into `Cli.Args`, `Cli.Toolchain`, `Cli.Tui`, `Cli.Watch`, `Cli.Build`, `Cli.Replay`.
* Critical path was exponential (12 s on 40 modules, found by the overhead benchmark); now linear and uses only measured times (was a 1000 ms guess per unfinished module).
* Stable per-user ghc shim path (cabal no longer reconfigures every run); dry-run skipped when `plan.json` is current.
* New: time-aware `buildr replay` controls; previous-build comparison; CI for Linux and macOS (Windows non-blocking).
* Live view: fits the window (VIS-3), slim bars (VIS-2), live `Bottleneck:` line, diagnostics printed above the frame and frame erased before the summary (VIS-5), 12.5 fps. Summary printing no longer races the render thread.
* No separate `cabal build --dry-run`: clean-build overhead 25 % → 3–6 %.
* `--errors` style now actually reaches the wrapper (it was parsed but unused). "Next steps" suggests a package name (a unit id is not a valid cabal target).
* Decoder accepts the field names of docs/event-protocol-v1.md as well as the encoder's; the demo traces had lines silently dropped (the failure demo's error never showed). `replay` reports undecodable lines.
* Event protocol: the spec is canonical. buildr now writes the spec's field names for every event kind (old traces still load); `BuildStarted` is emitted; trace `seq` runs 1…N and `t` counts from build start; the module source path (lost to a collision with the envelope's `src`) is kept as `sourcePath`. Every JSON example in the spec is a test.
* Live view: redraws on change, capped at 20 fps (event → screen p95 57 ms → 44–51 ms); last finished phase shown honestly; local vs dependency unit counts; remaining-time estimate from history ("unknown" without it); compact one-line mode (`--view compact`).
* Summary: errors grouped by file with codes and the modules they block, "fix first", warnings grouped by code.
* IPC: one thread per wrapper connection (a second parallel wrapper could stall GHC); Windows Named Pipe transport (type-checked against Win32 stubs only; never run on Windows); the Windows build had never compiled and now type-checks under `-Werror`.
* History pruned and capped. `buildr doctor` no longer prints an unverified "100%" claim.
* Build-overhead target B2 restated as an enforced budget (`scripts/bench-overhead.sh` exits 1 when over: no-op +0.05 s, edit +0.10 s, clean +8%).
* New measurement scripts: `bench-latency.py`, `test-resize.py`, `compare/` (buildr vs Rich vs Cargo format), `typecheck-windows.sh`. Docs: install/uninstall/troubleshooting, compatibility matrix, terminal backend decision, comparison results, issue template.
* Documents brought in line with the code: `ai/` copies of the pending files re-synced (they were the pre-audit versions); `ai/graph.md` regenerated from real imports; `ai/vision-document.md` status and benchmark tables corrected (B3 and B5 are not met; Windows and the objective itself are not proven); `AI-README.md` rules updated (pending files hold only open work, spec is canonical, no unmeasured claims); Visual Grammar and the cabal RFC updated; README highlights and links (relative) updated.
* Vision B3: a no-op build prints one line (live, compact and redirected); `--summary` gives the full block. Compact view now ends with its status line (since the live frame is erased, it printed nothing).
* Vision B5: a traceability property renders 1000 random builds through every view and the summary and requires every number to come from the events; it found that repeated GHC phases (the Simplifier runs several times per module) overwrote each other, so module times, allocations and the critical path were under-reported (e.g. 76 ms shown for 129 ms), and an invented 1 ms minimum. Both fixed.
* ASCII terminals: under the ASCII glyph set every byte buildr writes is ASCII (one-for-one replacements keep widths); properties cover all views, the summary and diagnostics.
* `Buildr.Width` and `Buildr.Caps` (pure) split out of `Buildr.Terminal`; no pure module imports an IO adapter, enforced by an architecture test.
* Cursor escape sequences and a stray newline were written even when output was not a terminal (every log had them); now only to a terminal.
* Demos: the six traces under `examples/` were hand-written (round timestamps, invented hints and flags) while the READMEs called them recordings; they are now real recordings (`scripts/record-demo-traces.sh`), the failure ones from real injected compile errors. The single-package demo recompiled its library into the executable (GHC-32850 on every build); `Main.hs` moved to `app/`. Demo scripts found binaries only on the author's machine (BSD-only `find -perm +111`, hard-coded GHC 9.10.3 paths; one script also had the wrong repository root) and now use `cabal list-bin`. The clang producer reported invented positions, flags, allocations, versions and a fake success when no compiler was installed; it now reports only what the compiler printed.
* Multi-package projects: buildr found module sources only under the project root, so no module graph existed for any multi-package project; it now uses each package's directory from `plan.json` and the component's `hs-source-dirs` from its `.cabal` file. A failing package now stops the packages that depend on it (their modules "not reached"), and the summary says how many modules in how many packages an error blocks.
* Locale: under `LANG=C` buildr crashed on its first non-ASCII glyph and failed to read UTF-8 config, sources and logs. Output now transliterates when the locale cannot encode a character, input from GHC/cabal round-trips, and files are read as UTF-8 (`Buildr.Utf8`). CI checks it.
* Diagnostics without a location (GHC sends some) were shown at an invented `<unknown>:1:1`; now `(no source location)`, CI annotations omit `file=`, editors skip them.
* F-29: Unified live render FPS cap at `15 fps` (`targetRenderFps`, `renderMinIntervalNs`, `renderMinIntervalMs`, `estimateCpuUsageAtTargetFps` in `Buildr.Caps`, shared by `Buildr.Cli.Tui.liveRenderLoop` and `Buildr.Benchmark`), verified by `test/Audit.hs`.
* B2 policy decision: Approved formal Dashboard Rev 1.2 §19 exception keeping GHC `-ddump-timings` enabled by default under the `<= +8%` clean-build overhead budget (`scripts/bench-overhead.sh`).
* F-19: Removed `1 ms` floor in `Buildr.Event.parseTimingLine` (`max 0`, preserving `0 ms` for sub-0.5 ms GHC `-ddump-timings` phases) and rejected `NaN`, `Infinity`, negative, and overflowing values; locked with real GHC 9.10.3 timing lines and QuickCheck properties in `test/Audit.hs`.
* F-26 (closes Step 0): Enabled `-fdev` (`-Werror`) in `.github/workflows/ci.yml` for `cabal configure`, `cabal build`, `cabal test`, and `cabal list-bin`.
* F-01: Isolated `--json -` strictly onto `stdout` via `OutputPlan` (`Buildr.Cli.Build`) and `Handle`-parameterized `LiveConsole` (`Buildr.Cli.Tui`), disabling live TUI / terminal cursor wrapping and routing diagnostics, summaries, comparisons, plain output, and cancellation messages to `stderr`; verified by QuickCheck property, E2E, and PTY tests.
* F-02: Opened `--record` and `--json FILE` trace sinks once per build in `WriteMode` (`withOptionalTraceSink`) so each run produces a single `seq = 1..N` stream, and rejected duplicate normalised sink paths via `ConfigDuplicateTraceSink` / `validateTraceTargets`; verified by QuickCheck property and E2E tests.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
