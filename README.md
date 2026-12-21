# buildr

**A high-performance compilation renderer, build front-end, and visual interface for Haskell.**

`buildr` provides a modern compilation experience for Haskell projects using **GHC 9.10+** and **cabal-install**. It replaces traditional wall-of-text compiler output with interactive visual dependency frontiers, honest progress metrics, structured diagnostics, and high-fidelity terminal rendering.

---

## Highlights

* **Visual Grammar v1**:
  * Distinction without colour: every state is uniquely identifiable by glyph, label, and layout.
  * Slim progress bars (6–16 cells by terminal width) with eighth-block resolution (` ▏▎▍▌▋▊▉█`).
  * Dynamic terminal resizing (`SIGWINCH`), collapsing into the one-line **Zen / compact view** when window height is under 10 rows.
* **A live view that explains the build** ([details](#live-view)):
  * Always fits the window; compiling, failed and blocked modules stay visible; the rest folds into one line.
  * `Bottleneck:` names the module the most unfinished work is waiting on, and for how long it has been compiling.
  * `Time left:` from your own timing history, labelled with how much history it is based on, or `unknown`.
  * GHC's messages are printed above the live view, never under it; at the end only the diagnostics and the summary stay in your scrollback.
* **A summary that says what to fix**: errors grouped by file with GHC codes and how many modules each one blocks, the first error to fix, warnings grouped by code, and a comparison with your previous build (what rebuilt, new and resolved warnings, time changes).
* **Replay**: `buildr build --record trace.jsonl`, then `buildr replay trace.jsonl` plays the build back at its real timing with pause / step / speed controls.
* **Modern Terminal VT Sequences**:
  * **OSC 8 Clickable Hyperlinks**: Direct `file://` hyperlinks to error source spans and `https://errors.haskell.org` documentation.
  * **SGR 4:3 Undercurl & SGR 58**: Wavy underlines and 24-bit RGB diagnostic highlights.
  * **OSC 9;4 Progress**: Native taskbar and window tab progress streaming to modern terminal emulators (Ghostty, iTerm2, WezTerm, Windows Terminal).
* **Universal Terminal & Automatic Colour/Font Fallbacks**:
  * **4-Tier Colour Depth**: 24-bit TrueColor, automatic Euclidean downgrade to 256 colours (for macOS Terminal.app & tmux), vibrant 16-colour ANSI, and `NO_COLOR` monochrome. Zero silent dropouts.
  * **3-Tier Font Glyphs**: Rich Unicode 15 eighth-blocks, single-width UTF-8 blocks, and strict 7-bit ASCII fallbacks for minimal/non-UTF8 shells.
* **Multiple Pure Views**:
  * `Dashboard` *(default)*: Responsive `Package -> Component -> Module` hierarchy with honest provenance, largest-remainder phase work, deterministic Kahn critical path, folding, and 6 finality labels.
  * `Graph`: Active frontier modules with progress bars and dependencies.
  * `Zen`: Clean minimalist summary bar for narrow windows and focused development.
  * `Mosaic`: Compact multi-column grid of all compiling units.
  * `Plain`: Non-interactive terminal stream formatted with CI collapsible groups (`::group::`).
  * `Linear`: Accessible, screen-reader friendly sequential stream with zero redraws.
* **Transparent GHC Wrapper (`buildr-ghc`)**:
  * Transparently captures JSON diagnostics (`-fdiagnostics-as-json`) and timing passes (`-ddump-timings`).
  * Byte-identical object files and interfaces compared with plain GHC (benchmark B4). Switching between `buildr build` and plain `cabal build` makes cabal reconfigure once, because the compiler path differs.
* **Native Cabal External Command Integration**:
  * Symlinked or installed as `cabal-buildr` on `PATH`, enabling `cabal buildr [TARGETS]`.
  * Preserves Cabal informational query flags (`--numeric-version`, `--dry-run`, `--list-sources`, `--only-configure`, `--only-download`). `--version` / `-v` reports the `buildr` version; pass `--numeric-version` to query Cabal.
* **Hierarchical Configuration Resolution**:
  * Strict precedence: `CLI Flags > Project buildr.toml > User config.toml > Defaults`.
* **Process Group Signal Safety**:
  * Intercepts `SIGINT`/`SIGTERM` and propagates signals to the Cabal/GHC process group.
  * Restores cursor, echo, and line buffering under all abrupt exit paths.
* **Event-driven Watch Mode**: `buildr watch` uses `System.FSNotify` (kqueue/inotify/`ReadDirectoryChangesW`) with automatic capability-probed fallback to polling, verified with content-aware FNV-1a snapshots.
* **Windows**: Named Pipe IPC (owner-only `SECURITY_ATTRIBUTES` DACL, `PIPE_REJECT_REMOTE_CLIENTS`, PID + clock + 128-bit random nonce), atomic `.exe` copy shim, kill-on-close Job Object, and VT processing startup are implemented via consolidated `CApiFFI` bindings in `Buildr.Platform.Win32`; runtime test verification on Windows CI is still pending — see [Platform support](#platform-support).
  * Editor Protocol: LSP 3.17 diagnostic translation and `$/progress` notifications for editor plugins.
  * An RFC proposal for structured event streaming in `cabal-install` ([docs/cabal-upstream-proposal.md](docs/cabal-upstream-proposal.md)).

---

## Install

```bash
git clone https://github.com/Bombay-Boyz/buildr.git && cd buildr
cabal install exe:buildr exe:buildr-ghc exe:cabal-buildr --overwrite-policy=always
```

This puts three programs in cabal's install directory (shown at the end of `cabal install`; usually `~/.local/bin` or `~/.cabal/bin`), which must be on your `PATH`:

* `buildr` — the command you run;
* `buildr-ghc` — the compiler shim buildr points cabal at; it must sit next to `buildr` or on `PATH`;
* `cabal-buildr` — lets you type `cabal buildr …` instead.

Check the setup with `buildr doctor`. Nothing about plain `cabal build` changes: buildr only adds `-w <shim>` to the cabal it starts itself.

The committed `cabal.project` keeps `-Werror` disabled (`flag dev` defaults to `False`) and sets `tests: False` for clean user installs. Contributors and CI enable `-Werror` and tests via `cabal.project.ci` (or a local `cabal.project.local`).

## Uninstall

```bash
rm "$(command -v buildr)" "$(command -v buildr-ghc)" "$(command -v cabal-buildr)"
rm -rf "${XDG_CACHE_HOME:-$HOME/.cache}/buildr"        # timing history and build summaries
rm -rf "${XDG_RUNTIME_DIR:-/tmp}/buildr" /tmp/buildr-"$(id -u)"   # stable shim link; session dirs are removed after each build
```

Delete `buildr.toml` from projects and `~/.config/buildr/` if you created them.

## Troubleshooting

| Symptom                                      | Check                                                                                                                                           |
| -------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------- |
| `buildr-ghc` not found                       | It must be next to `buildr` or on `PATH`; `buildr doctor` shows where it looked.                                                                |
| Module rows never appear, only package lines | The shim is not being used: run `buildr doctor`; if you mixed `cabal build` and `buildr build`, the first run after a switch reconfigures once. |
| Garbled live view                            | Report your terminal; meanwhile use `--view plain` (append-only, no cursor movement) or `--view compact`.                                       |
| Terminal left without a cursor after a crash | `printf '\033[?25h'` or `reset`. buildr restores it on normal exit, Ctrl+C and SIGTERM.                                                         |
| Want to see exactly what GHC printed         | It is printed unchanged above the live view; `--record trace.jsonl` keeps every event.                                                          |

## Compatibility

|                      | Tested                             | Notes                                                                      |
| -------------------- | ---------------------------------- | -------------------------------------------------------------------------- |
| GHC 9.10.1 / 9.10.3 | **yes** (Linux aarch64, macOS arm64) | build, test suite (`--project-file=cabal.project.ci`), real builds through buildr |
| GHC 9.12.2           | **yes** (CI Linux & macOS)         | built (`-Werror`) and tested on `ubuntu-latest` / `macos-latest` in CI (re-verification pending after latest Windows/B8 changes) |
| GHC < 9.10           | not supported                      | needs `-fdiagnostics-as-json`                                              |
| cabal-install 3.12.1 / 3.16.1.0 | **yes**                   | tested on Linux aarch64 (`3.12.1`) and macOS arm64 (`3.16.1.0`)            |
| Linux                | **yes** (aarch64)                  | x86_64 through CI                                                          |
| macOS                | **yes** (arm64 local & CI)         | local build, `cabal --project-file=cabal.project.ci test`, PTY `buildr build`, and CI `macos-latest` pass |
| Windows              | partial (builds in CI)             | Named Pipe IPC, `.exe` copy shim, kill-on-close Job Object, and VT init implemented; runtime CI pass pending |
| Terminals            | xterm-compatible emulator (`pyte`) | iTerm2, Terminal.app, Ghostty, tmux untested                               |

## Invocations

### 1. Build and Test
```bash
# Default (no -Werror; cabal.project sets tests: False, benchmarks: False)
cabal build all
cabal test --enable-tests

# Strict CI/development profile (enables -Werror, tests, and benchmarks)
cabal --project-file=cabal.project.ci build all --enable-tests
cabal --project-file=cabal.project.ci test --test-show-details=direct
cabal --project-file=cabal.project.ci bench
```

### 2. Standalone Invocation
```bash
buildr build [TARGETS] [--view=dashboard|graph|zen|mosaic|plain|linear] [--errors=friendly|classic] [--keep-going]
```

### 3. Native Cabal External Command
Symlink or place `cabal-buildr` on your `$PATH`:
```bash
cabal buildr [TARGETS] [OPTIONS...]
```
All Cabal passthrough arguments (e.g. `-j8`, `--enable-tests`, `--flags=static`) are forwarded automatically.

---

## Demonstrations & Visual Showcase

`buildr` includes recorded Event Protocol v1 traces and an automated demonstration harness so you can inspect every view mode, cascading failure scenario, and automatic fallback tier:

### 1. Replay Individual Views
```bash
# Dashboard View (Default View)
cabal run exe:buildr -- replay examples/demo/multi/events/multi-clean.jsonl --view=dashboard

# Graph Frontier View
cabal run exe:buildr -- replay examples/demo/multi/events/multi-clean.jsonl --view=graph

# Zen View (Single-line for narrow terminal splits or watch loops)
cabal run exe:buildr -- replay examples/demo/multi/events/multi-clean.jsonl --view=zen

# Mosaic View (Dense multi-column module grid)
cabal run exe:buildr -- replay examples/demo/multi/events/multi-clean.jsonl --view=mosaic

# Plain CI View (GitHub Actions collapsible groups)
cabal run exe:buildr -- replay examples/demo/multi/events/multi-clean.jsonl --view=plain

# Linear Accessible View (Zero-redraw screen-reader stream)
cabal run exe:buildr -- replay examples/demo/multi/events/multi-clean.jsonl --view=linear
```

### 2. High-Level Showcase Modules
Run [`./examples/demo/run-demo.sh`](examples/demo/run-demo.sh) to target specific showcase workflows:
```bash
# Single-Package live build and trace replay
./examples/demo/run-demo.sh --single

# Multi-Package monorepo live build (6 packages) and binary execution
./examples/demo/run-demo.sh --multi

# Failure cascade demonstration with blocked dependency paths
./examples/demo/run-demo.sh --failure

# Visual tour across all 6 canonical views
./examples/demo/run-demo.sh --tour

# Automatic Colour & Font Fallback Showcase (TrueColor, 256-Color, 16-Color, ASCII)
./examples/demo/run-demo.sh --fallbacks

# Full end-to-end showcase suite
./examples/demo/run-demo.sh --all
```

### 3. Inspect Colour Depth & Font Fallback Tiers
Simulate and inspect how `buildr` adapts across different host environments:
```bash
# 24-bit TrueColor (Modern Terminals: Ghostty, iTerm2, WezTerm, VSCode)
TERM_PROGRAM=Ghostty COLORTERM=truecolor cabal run exe:buildr -- replay examples/demo/single/events/clean-build.jsonl --view=graph

# 256-Colour Palette Downgrade (macOS Terminal.app, tmux, screen)
TERM_PROGRAM=Apple_Terminal COLORTERM="" TERM=xterm-256color cabal run exe:buildr -- replay examples/demo/single/events/clean-build.jsonl --view=graph

# 16-Colour High-Intensity ANSI (Linux Virtual Consoles, VT100)
TERM_PROGRAM="" COLORTERM="" TERM=vt100 cabal run exe:buildr -- replay examples/demo/single/events/clean-build.jsonl --view=graph

# Monochrome Mode (NO_COLOR standard)
NO_COLOR=1 cabal run exe:buildr -- replay examples/demo/single/events/clean-build.jsonl --view=graph

# Strict 7-bit ASCII Glyphs (Non-UTF8 Locales / TERM=dumb)
LC_ALL=C LANG=C TERM=dumb cabal run exe:buildr -- replay examples/demo/single/events/clean-build.jsonl --view=graph
```

### 4. Live Environment Health Check
```bash
cabal run exe:buildr -- doctor
```

---

## Configuration (`buildr.toml`)

Create a `buildr.toml` in your project root or in `~/.config/buildr/config.toml`:

```toml
[build]
view = "dashboard"        # dashboard | graph | zen | mosaic | plain | linear (alias: compact -> zen)
errors = "friendly"       # friendly | classic
keep-going = true
explain-holes = true
theme = "rasika"          # rasika | plain
```

---

## Platform support

| Capability | Linux / macOS | Windows |
|---|---|---|
| Wrapper → buildr per-module events (IPC) | Unix domain socket in a private per-session directory (mode 0700) | Named Pipe `\\.\pipe\buildr-<session>` (owner-only `SECURITY_ATTRIBUTES` DACL, local clients only, PID + clock + 128-bit random nonce, pre-created instance, handle cleanup on error, flushed client writes). The `ghc.exe` / `ghc-pkg.exe` shims are installed by atomic copy (skipping when size and mtime match), avoiding Developer Mode / admin symlink requirements. **Compiles in CI; runtime test pass pending.** |
| Cancelling the build tree | Signal forwarded to the Cabal process group | Child spawned in a Win32 Job Object (`use_process_jobs = True`) plus `withKillOnCloseJob` attaching `JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE` via Win32 FFI; `terminateProcess` ends the job. **Runtime test pass pending.** |
| Terminal output | VT sequences | VT sequences after `enableVirtualTerminalProcessing` (`GetStdHandle`/`GetConsoleMode`/`SetConsoleMode` with `ENABLE_VIRTUAL_TERMINAL_PROCESSING = 0x0004`, called on startup in `buildr` and `cabal-buildr`). **Runtime test pass pending.** |

Nothing in this table is claimed beyond what the code does; Windows runtime verification stays pending until the Windows CI test job passes.

## Unicode width

Layout and truncation count terminal **cells**, not code points: East Asian Wide/Fullwidth and emoji are 2 cells; combining marks, format characters (incl. ZWJ), variation selectors and skin-tone modifiers are 0; East Asian *Ambiguous* characters are 1 (the non-CJK-locale default). A code point following ZWJ is treated as part of the same glyph. Terminals that render ZWJ sequences as separate glyphs will show a slightly wider line than buildr reserved.

## Verification & Benchmark Criteria

The test suite (`cabal test`, built with `tasty`) verifies invariants, audit regressions, fast fuzz/stress checks (`test/Audit/Stress.hs`), and **B4** transparency (143 tests total). Performance benchmarks (**B1**, **B2**, **B8**) run separately under `tasty-bench` via `cabal --project-file=cabal.project.ci bench` (uploading CSV artifacts in CI). Figures below are example runs on the reference machines noted — re-run on your hardware.

| Metric | What is actually timed | Target | Example |
|---|---|---|---|
| **B1** Diagnostic pipeline latency | `applyEvent` + `formatDiagnostic` + `renderZenView`, fully forced, in-process. Excludes GHC, IPC and the terminal. | p95 < 50 ms | macOS arm64 / GHC 9.10.3 (`tasty-bench`): single `1.51 μs`, batch-200 `572 μs` |
| **B2** IPC event cost | Wrapper→server round trips over a real Unix socket (connect, send, decode, callback) | mean < 1 ms/event | macOS arm64 / GHC 9.10.3 (`tasty-bench`): 100 round trips `3.15 ms` (~`31.5 μs`/event, `12 MB` peak memory) |
| **B4** Transparency | Real `ghc` invocations with and without buildr's flags (runs in `buildr-test`) | byte-identical `.o`, same ABI hash, 0 rebuilds | pass |
| **B8** Render cost | Forced render of each view at 1,000 modules | derived < 3 % at 15 fps | macOS arm64 / GHC 9.10.3 (`tasty-bench`): `graph 130 μs`, `zen 32.5 μs`, `mosaic 349 μs`, `linear 13.2 μs` (≈ `0.52 %` derived worst case) |

### Build overhead (real cabal builds, `scripts/bench-overhead.sh`)

Measured 2026-11-30, GHC 9.10.1, cabal 3.12.1.0, Linux aarch64 (4 cores), 5 runs per cell, medians; repeated runs vary by a few tens of ms.

| Scenario | 40-module project: plain → buildr | 2-module project: plain → buildr |
|---|---|---|
| No-op (nothing changed) | 0.022 s → 0.040 s (+0.018 s) | 0.012 s → 0.028 s (+0.016 s) |
| One module edited | 0.29 s → 0.33 s (+0.037 s, 12 %) | 0.14 s → 0.17 s (+0.026 s) |
| Clean (`dist-newstyle` deleted) | 4.69 s → 4.97 s (+0.16–0.28 s, 3–6 %) | 1.32 s → 1.31 s (within noise) |

There is no separate `cabal build --dry-run`: buildr starts cabal at once and holds events until cabal writes `plan.json`. About 6 % of a full compile is GHC's own `-ddump-timings`, the source of every per-module phase time buildr shows. Switching between plain `cabal build` and `buildr build` makes cabal reconfigure once, because the compiler path differs. Re-run on your project:

```bash
scripts/bench-overhead.sh path/to/project 5
```

## Live view

A build where nothing needed compiling prints one line — `buildr: up to date · 40 modules · 37ms` (and `· was failing` if the previous build failed); pass `--summary` for the full block. In `--view plain` cabal's own `Up to date` line is also shown, because plain view passes cabal's output through.

In a terminal without UTF-8 (`LANG=C`), buildr's output is pure ASCII: separators, arrows, box borders and bars are replaced one-for-one (`·`→`.`, `→`→`>`, `┌─│`→`+-|`), so lines keep their width.


The graph view always fits the window: modules that are compiling, failed or blocked stay at the top, the three most recently finished follow, and everything else folds into one line (`▸ 18 done · 6 waiting`). A `Bottleneck:` line names the compiling module the most unfinished modules wait on and how long it has been compiling. GHC and cabal messages are printed above the live frame, never under it, and the frame is erased when the build ends so the scrollback holds only diagnostics and the summary. Redraw rate is capped at 15 fps.

### Responsiveness, resizing and memory (2026-11-30, Linux aarch64)

| Check | Result | Reproduce |
|---|---|---|
| GHC event → frame on screen (40-module build, pseudo-terminal) | p50 21–29 ms, p95 44–51 ms over 5 runs (upper bound: harness clock starts first) | `scripts/bench-latency.py buildr build --record /tmp/lat.jsonl` |
| Resize mid-build (30×120 → 18×70 → 30×120) | 0 frames taller than the window, 0 live-frame remnants left | `scripts/test-resize.py buildr build` (needs `pyte`) |
| Peak live heap | 40 modules / 1,445 events: 0.6 MiB; 200 modules / 3,625 events: 2.6 MiB (process total 30–35 MiB) | `buildr +RTS -t --machine-readable -RTS build` |

The live view redraws when something changes, capped at 15 times a second (~66.7 ms minimum interval via `Buildr.Caps.renderMinIntervalNs`); a module that starts and finishes within one frame shows up in the recently-finished rows instead. Terminals that re-wrap old lines when the window narrows (iTerm2, Terminal.app, Ghostty) are not covered by the resize test, which emulates a non-reflowing terminal.

### Against other displays

[docs/comparison.md](docs/comparison.md) runs one failing 200-module build through buildr, the Rich library and an emulation of Cargo's format in the same terminal, and lists what each one shows. [docs/terminal-backend-decision.md](docs/terminal-backend-decision.md) records why the renderer is not Brick/Vty.

## Replay

`buildr build --record trace.jsonl` writes the event stream; `buildr replay trace.jsonl` plays it back at its recorded timing in the live view. Keys: space pause, `n`/`p` step forward/back, `+`/`-` speed, `g`/`G` start/end, `q` quit. `--speed N`, `--paused` and `--final` (print only the end state; always used when output is not a terminal).

## Comparison with the previous build

After each build buildr prints what changed since the previous build of the same project: modules compiled versus up to date, new / resolved / unchanged warnings (matched by file, code and message, not line number), and wall-time and per-module changes. If the GHC version, cabal version or optimisation level differ it says the builds are not comparable, and why. Stored in `$XDG_CACHE_HOME/buildr/builds.json`.

Run the test and benchmark suites:
```bash
cabal --project-file=cabal.project.ci test --test-show-details=direct
cabal --project-file=cabal.project.ci bench
```

---

## Architecture Overview

`buildr.cabal` splits the codebase into 5 private internal libraries (`buildr-protocol`, `buildr-core`, `buildr-render`, `buildr-ipc` with `src-posix/`/`src-windows/`, and `buildr-cli`), exposing only the pure `Buildr.Core` facade from `lib:buildr`. Benchmarks live separately in `bench/` (`buildr-bench`).

```
                      ┌──────────────────────────────────────┐
                      │             buildr CLI               │
                      │  (app/Main.hs / app/CabalMain.hs)    │
                      └──────────────────┬───────────────────┘
                                         │
                   ┌─────────────────────┼─────────────────────┐
                   ▼                     ▼                     ▼
         ┌──────────────────┐  ┌──────────────────┐  ┌──────────────────┐
         │  Buildr.Config   │  │  Buildr.Signal   │  │   Buildr.Ipc     │
         │  (TOML decoder & │  │ (POSIX signals / │  │ (Unix sockets /  │
         │   precedence)    │  │  Win Job Objects)│  │  Named Pipes)    │
         └──────────────────┘  └──────────────────┘  └────────▲─────────┘
                                                              │
                                       ┌──────────────────────┴───────┐
                                       │       buildr-ghc wrapper     │
                                       │  (intercepts GHC diagnostics)│
                                       └──────────────────────────────┘
                                         │
                                         ▼
                               ┌──────────────────┐
                               │   Buildr.Event   │ (Event Protocol v1)
                               └─────────┬────────┘
                                         │
                                         ▼
                               ┌──────────────────┐
                               │   Buildr.Model   │ (Pure state fold, 6 invariants)
                               └─────────┬────────┘
                                         │
                   ┌─────────────────────┼─────────────────────┐
                   ▼                     ▼                     ▼
         ┌──────────────────┐  ┌──────────────────┐  ┌──────────────────┐
         │ Buildr.Dashboard │  │  Buildr.Editor   │  │   buildr-bench   │
         │  & Buildr.View   │  │(LSP 3.17 events &│  │ (tasty-bench B1, │
         │(Dashboard/Graph/ │  │  diagnostics)    │  │ B2, B8; B4 in    │
         │Zen/Mosaic/Plain/ │  └──────────────────┘  │   buildr-test)   │
         │     Linear)      │                        └──────────────────┘
         └──────────────────┘
```

---

## Specifications & Documentation

* **[Event Protocol v1](docs/event-protocol-v1.md)**: canonical wire format; every example in it is a test.
* **[Visual Grammar v1](docs/visual-grammar-v1.md)**: states, glyphs, bar geometry, live-frame rules.
* **[Cabal Upstream Proposal RFC](docs/cabal-upstream-proposal.md)**: proposal for native machine-readable event streaming in `cabal-install`.
* **[Comparison](docs/comparison.md)**: the same failing build through buildr, Rich and Cargo's format.
* **[Terminal backend decision](docs/terminal-backend-decision.md)**: why the renderer is not Brick/Vty.
* **[Changelog](CHANGELOG.md)**: release history and changes.

---

## License

MIT License · Copyright © 2026 bombay boyz.
