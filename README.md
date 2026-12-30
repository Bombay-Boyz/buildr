# buildr

**A compilation renderer and build front-end for Haskell (GHC 9.10+, cabal-install 3.12–3.16).**

`buildr` replaces wall-of-text compiler output with a live, height-bounded **Dashboard**, honest timing and estimate provenance, structured diagnostics, trace replay, slot timelines, and CI-ready exporters (SARIF 2.1.0, Chrome Trace/Perfetto, `$GITHUB_STEP_SUMMARY`).

![buildr Dashboard rendering a multi-package trace](docs/assets/dashboard-demo.svg)

![buildr slot-by-time timeline rendering critical path](docs/assets/timeline-demo.svg)

*(Both SVGs are generated directly from real `buildr replay` runs on `examples/demo/multi/events/multi-clean.jsonl` via `scripts/render-terminal-svg.py`.)*

---

## Install

```bash
git clone https://github.com/Bombay-Boyz/buildr.git && cd buildr
cabal install exe:buildr exe:buildr-ghc exe:cabal-buildr --overwrite-policy=always
buildr doctor
```

Committed `cabal.project` keeps `-Werror` off for end users. Contributors and CI enable `-Werror`, tests, and benchmarks via `cabal.project.ci`:

```bash
cabal --project-file=cabal.project.ci build all --enable-tests
cabal --project-file=cabal.project.ci test --test-show-details=direct
cabal --project-file=cabal.project.ci bench
```

## 60-Second Quickstart

```bash
buildr build                                  # unified brick/vty drill-down view (stays open until q)
buildr build --no-wait                        # exit immediately printing Buildr.Text
cabal buildr                                  # native Cabal external command
buildr build --record trace.jsonl             # record Event Protocol v1 trace
buildr replay trace.jsonl                     # replay at real timing (space/n/p/+/-/g/G/q)
buildr timeline trace.jsonl --width 80        # slot-by-time lane view
buildr build --sarif out.sarif --chrome-trace trace.json
buildr completions bash                       # bash | zsh | fish
```

No-op builds print exactly one line: `buildr: up to date · 40 modules · 37ms` (`--summary` for the full block).

---

## Highlights

* **Unified `brick`/`vty` drill-down view:** Levels 0–4 (`Build → Unit → Module → Phase/Diagnostic → Source`), stable append-only row ordering, two layouts (`>= 100` side-by-side, `< 100` stacked), width-aware complete-token footer, word-wrapped inspector, stay-open post-build inspection until `q`, prompt mid-build cancel on `q`/`Ctrl-C`, `--no-wait` `Buildr.Text` output, safe `$VISUAL`/`$EDITOR` launch (`e`), and surfaced link steps & Cabal stdout. Legacy `--view` modes remain available with a deprecation warning during `0.2.x`.
* **Honest by construction:** Every displayed number traces to GHC, Cabal, the clock, or history (`prop_everyDisplayedNumberTracesToEvents`); ETAs withheld unless every remaining module has history; unknown/older compilers fall back cleanly to passthrough via `ghc --info` capability probing.
* **Custom theme & distinction without colour:** A self-contained custom dark theme is used by default (3-surface `Ink`/`Surface`/`Raised` hierarchy, Haskell syntax highlighting in source excerpts, backticked identifier highlighting in GHC diagnostics, plus light and custom `.toml` theme support). Pass `--no-color` to switch to black and white (`--theme plain` and `NO_COLOR=1` also work; `TERM=dumb` disables colour unless `FORCE_COLOR`/`CLICOLOR_FORCE` is set). Supports 4 colour depths (TrueColor, 256, 16, monochrome), 3 glyph tiers (Rich Unicode, Basic UTF-8, strict 7-bit ASCII), and WCAG 2.1 AA + Viénot 1999 CVD contrast checks.
* **Security & robustness:** `SafeText` escape-sequence allow-list, OS advisory locking (`filelock`), durable `fsync` atomic writes, strict UTF-8 on source edits, hardened `0700` POSIX session dirs, and 6-layer DAG architecture enforcement.
* **Transparent `buildr-ghc` wrapper:** Byte-identical `.o` artifacts and 0 rebuilds (`B4`); unmodified passthrough when `BUILDR_SOCKET` is unset.
* **Event-driven watch mode:** `buildr watch` uses `System.FSNotify` with automatic polling fallback and content-aware FNV-1a snapshots.
* **Exporters & CI:** `--sarif` (SARIF 2.1.0), `--chrome-trace` (Perfetto), automatic `$GITHUB_STEP_SUMMARY`, `--json -` pure JSONL stream, and shell completions.

---

## Compatibility

| | Status | Notes |
|---|---|---|
| GHC `9.10.1` / `9.10.3` | **Supported** | Linux aarch64/x86_64, macOS arm64; real `9.10.3` contract fixtures in `fixtures/ghc/9.10.3/` |
| GHC `9.12.2` | **Supported** | Built (`-Werror`) and tested in CI (Linux & macOS) |
| GHC `9.14.1` / `9.14.2` (LTS) | **Supported** | Promoted to `tested-with` & blocking CI (24/24 green on [`52695491978`](https://github.com/Bombay-Boyz/buildr/actions/runs/52695491978)); real `9.14.1` contract fixtures (`-fdiagnostics-as-json` v1.1 `reason.flags`) in `fixtures/ghc/9.14.1/` |
| cabal-install `3.12`–`3.16` | **Supported** | `3.12.1.0` in main CI matrix; `3.14.1.1` & `3.16.1.0` in `cabal-versions` |
| Linux / macOS | **Supported** | Tested locally and in CI (all 4 macOS legs green on [`52695491978`](https://github.com/Bombay-Boyz/buildr/actions/runs/52695491978); Alpine/musl static release build on [`52207285992`](https://github.com/Bombay-Boyz/buildr/actions/runs/52207285992)) |
| Windows | **Supported (CI)** | Overlapped Named Pipe IPC (owner-only SDDL DACL, fail-closed, 0% idle polling), `BUILDR_REAL_GHC` / `--with-hc-pkg`, kill-on-close Job Object, VT init (`Buildr.Platform.Win32`, `CApiFFI`, `cbits/win32_ipc.c`); 178/178 tests + E2E smoke green on [`52695491978`](https://github.com/Bombay-Boyz/buildr/actions/runs/52695491978) (manual second-user ACL check pending) |
| Terminals | `pyte` emulator | `iTerm2`, `Terminal.app`, `Ghostty`, `tmux` manual verification pending |

---

## Verification & Benchmarks

The `tasty` test suite (`cabal --project-file=cabal.project.ci test`) runs **178 tests** covering invariants, acceptance checks (`Audit.Acceptance`), Tiers 1–5 hardening, Phase 1 architectural suites, audit regressions, GHC contract fixtures (`9.10.3` and `9.14.1`), exporters, Tufte renderers, incremental watch, fast fuzz/stress checks, and `B4` transparency (pure-core HPC expression coverage **`86.0%`** vs `85.0%` gate). Baseline CI verified **24/24 green** on [`52695491978`](https://github.com/Bombay-Boyz/buildr/actions/runs/52695491978) across Linux, macOS, and Windows (GHC `9.10.1`, `9.10.3`, `9.12.2`, `9.14.1`, `9.14.2`, and Stackage LTS); latest pushed commit `642e488` passed 20/24 CI jobs (all Linux, Windows, `HPC`, `weeder`, `haddock`, `hlint`, `fourmolu`, `mdBook`, and link checks green; 4 hosted macOS legs hit queue timeout). Nightly CI (**5/5 blocking green** on [`52738917003`](https://github.com/Bombay-Boyz/buildr/actions/runs/52738917003)) runs the **41-case real-GHC error torture suite** (`scripts/test-error-torture.py`), seed-corpus fuzz smoke (`buildr-fuzz` / `scripts/run-afl-fuzz.sh`, `irPendingLen` fixed in `d314620`), fault injection, 64- & 256-proc `wrapper-storm` (fixed in `642e488`), Hackage corpus (`9.10.3` & `9.14.2`), and a **2-hour replay soak** (`593,518` iters, `127,240B` → `131,144B` on [`52207289374`](https://github.com/Bombay-Boyz/buildr/actions/runs/52207289374)). Benchmarks (`B1`, `B2`, `B8`) run separately via `tasty-bench` (`cabal --project-file=cabal.project.ci bench`).

| Metric | Target | Reference Run |
|---|---|---|
| **B1** Diagnostic pipeline (in-process) | p95 `< 50 ms` | macOS arm64 / GHC 9.10.3: single `1.51 μs`, batch-200 `572 μs` (Linux PTY p95 44–51 ms) |
| **B2** IPC round-trip / build overhead | `< 1 ms`/event; clean `<= +8%` (formal exception) | macOS arm64 / GHC 9.10.3: 100 round trips `3.15 ms` (`12 MB` peak); Linux 40-mod clean `+3–6%` |
| **B4** Transparency | Byte-identical `.o`, 0 rebuilds | PASS (in `buildr-test`) |
| **B8** Render cost (1,000 modules) | Derived `< 3%` CPU at 15 fps | macOS arm64 / GHC 9.10.3: `graph 130 μs`, `zen 32.5 μs`, `mosaic 349 μs`, `linear 13.2 μs` (`~0.52%`) |

*(Figures above are reference runs; re-run `scripts/bench-overhead.sh <project>` and `cabal --project-file=cabal.project.ci bench` on your machine. Update a machine-generated benchmark section from CI `bench-results.csv` with `scripts/update-readme-benchmarks.py`.)*

---

## Documentation ([full index](docs/index.md) · [online site](https://bombay-boyz.github.io/buildr/))

* **Tutorials:** [First build in 5 minutes](docs/tutorials/first-build.md) · [Reading the Dashboard](docs/tutorials/reading-the-dashboard.md) · [Using buildr in CI](docs/tutorials/ci-integration.md) · [Writing a non-Haskell producer](docs/tutorials/custom-producer.md)
* **How-to:** [Views, themes & fallbacks](docs/how-to/views-and-themes.md) · [Record, replay & share traces](docs/how-to/replay-and-share.md) · [Troubleshooting & tool integration](docs/how-to/troubleshooting.md)
* **Reference:** [CLI, config & env vars](docs/reference/configuration-and-env.md) · [Event Protocol v1](docs/event-protocol-v1.md) · [Visual Grammar v1](docs/visual-grammar-v1.md) · [GHC & Cabal Support Policy](docs/ghc-support-policy.md)
* **Explanation:** [Architecture, security & design rationale](docs/explanation/architecture-and-security.md) · [Terminal backend decision](docs/terminal-backend-decision.md) · [Comparison vs Rich & Cargo](docs/comparison.md) · [Cabal upstream proposal](docs/cabal-upstream-proposal.md) · [Changelog](CHANGELOG.md)

## Uninstall

```bash
rm "$(command -v buildr)" "$(command -v buildr-ghc)" "$(command -v cabal-buildr)"
rm -rf "${XDG_CACHE_HOME:-$HOME/.cache}/buildr" "${XDG_RUNTIME_DIR:-/tmp}/buildr" /tmp/buildr-"$(id -u)"
```

## License

MIT License · Copyright © 2026 bombay boyz.
