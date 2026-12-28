# GHC & Cabal Support Policy

This document states the standing compiler and build-tool support policy for `buildr`.

## 1. Support Tiers

Only versions verified in CI are listed in `tested-with` inside [`buildr.cabal`](../buildr.cabal).

| Series | `base` | Tier | Notes |
|---|---|---|---|
| **GHC 9.10** | `4.20` | Supported (floor: `9.10.1`) | First series with `-fdiagnostics-as-json`. Tested on `9.10.1` and `9.10.3`. |
| **GHC 9.12** | `4.21` | Supported | Tested on `9.12.2` (Linux & macOS). |
| **GHC 9.14 (LTS)** | `4.22` | Supported (`9.14.1`, `9.14.2`) | Promoted to `tested-with` and blocking CI (`ghc-lts` job), verified green on [`52233443124`](https://github.com/Bombay-Boyz/buildr/actions/runs/52233443124) (24/24). |
| **Future GHC LTS** | next | Standing commitment | Add a matrix leg within 30 days of its first patch release; retain until end of upstream LTS support. |
| **Stackage LTS** | snapshot | Blocking CI leg (`stackage-lts`) | Fetches `https://www.stackage.org/lts/cabal.config` against GHC `9.12.5` (Cabal `3.16.1.0`), verified green on [`52233443124`](https://github.com/Bombay-Boyz/buildr/actions/runs/52233443124). |
| **GHC HEAD / alpha** | n/a | Non-blocking canary | Nightly early-warning leg in `.github/workflows/nightly.yml` (not a release blocker). |

`cabal-install`: `3.12.1.0` (main CI matrix), `3.14.1.1`, and `3.16.1.0` (`cabal-versions` matrix).

## 2. Capability Detection & Explicit Degradation

Instead of hard-failing on unrecognized compiler versions, `buildr` probes `ghc --info` at startup (`Buildr.Cli.Toolchain.probeGhcCapabilitiesFor`, honoring user `-w` / `--with-compiler` overrides and resolving sibling `--with-hc-pkg=`):

- **Full support (`SupportFull`):** `json-diagnostics`, `-ddump-timings`, and (on GHC `>= 9.14.2`) jobserver v2 awareness.
- **Older / degraded (`SupportDegraded`):** e.g., GHC `< 9.10` lacking `-fdiagnostics-as-json`. Prints an explicit notice and sets `BUILDR_GHC_PASSTHROUGH=1` so `buildr-ghc` runs `ghc` unmodified.
- **Unrecognized (`SupportUnknown`):** Prints an explicit notice and falls back to transparent passthrough rather than guessing flags.

All GHC stdout/stderr lines flow through `Buildr.Ghc.Output.classifyGhcLine`. Malformed JSON diagnostics or timing lines emit `PayloadOpaque` (`class = "unrecognised-json"` / `"unrecognised-timing"`), recorded as model anomalies and surfaced in summaries rather than silently dropped.

## 3. Contract Fixtures & Differential Testing

- **Contract fixtures (`fixtures/ghc/<version>/`):** Real recorded outputs (`ghc-info.txt`, `compiling.txt`, `timings.txt`, `diagnostics.jsonl`, `hi-diff.txt`, `plan.json`) decoded on every CI leg by `test/Audit/GhcContract.hs`. Populated for **GHC 9.10.3 / cabal 3.16.1.0** (`-fdiagnostics-as-json` v1.0) and **GHC 9.14.1 / cabal 3.18.2.0** (`-fdiagnostics-as-json` v1.1 with `reason.flags`, `-ddump-hi-diffs` on stderr, `JoinsToTop` timing lines).
- **Differential testing (`scripts/test-differential.py`):** Uses plain `cabal build` as an oracle across 7 cases (clean DAG `-j2`, warning, error cascade, `.hs-boot` cycle, seeded random 10-module DAG `-j4`, TemplateHaskell + CPP, and multi-package `lib`/`exe`/`test`/`bench`), verifying matching exit status, JSON schema validity, contiguous trace sequences, `BuildDone` outcome, `.hi` byte/ABI parity (`B4`), executable stdout match, and `buildr replay --final`.
- **Error torture suite (`scripts/test-error-torture.py`):** 41 real compiled Haskell failure/warning/edge-case projects (parse, layout, scope, cycles, type/kind/GADT/type-family/constraints, typed holes, TH escape injection, CPP `#error`, FFI linker & C-source errors, Unicode, huge diagnostics, 12-module fan-out, parallel `-j4` errors, `-Werror`, global flag warnings). Verified **41/41 on GHC `9.10.3` and `9.14.1`**, and green on Linux nightly [`52231319991`](https://github.com/Bombay-Boyz/buildr/actions/runs/52231319991).
- **HPC pure-core coverage (`scripts/hpc-coverage.py`):** Blocking CI gate enforcing >= 85% combined expression coverage across `buildr-protocol`, `buildr-core`, and `buildr-render`.
