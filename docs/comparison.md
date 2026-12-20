# Same build, three displays (report §9, pending B4)

**Measured 2026-11-30** with `scripts/compare/compare.py` (Linux aarch64, GHC 9.10.1, 30×120 pseudo-terminal, screen reconstructed with the `pyte` terminal emulator).

**Workload:** a generated 200-module library (`ghc-options: -O0 -Wall`, imports to 1, 5 and 17 modules back, a `-Wmissing-signatures` warning every 10th module) with a type error in `B100`, so 101 modules start and the error stops the rest. buildr ran the build live (second run, so its timing history exists as it would for a real user); the other two replay **buildr's recorded trace of that same build** at its recorded timing, so all three show identical events.

| | buildr (live) | Rich 15 (real library) | Cargo format (emulated) |
|---|---|---|---|
| module being compiled shown | yes | yes | yes |
| progress n/N shown | yes | yes | yes |
| names the bottleneck while building | yes | not provided | not provided |
| time left | history-based, labelled | linear extrapolation (ETA column) | not provided |
| error location in final scrollback | yes | yes | yes |
| says how many modules the error blocks | yes | not provided | not provided |
| groups the warnings | yes | not provided | yes |
| final scrollback lines | 57 | 27 | 129 |
| bytes written to the terminal | 22,731 | 8,926 | 15,403 |
| wall time (s) | 2.1 | 2.1 | 2.1 |

## What this does and does not show

* **Rich** is the real library, configured the way its documentation shows for task progress (`Progress` with spinner, description, bar, n/N, elapsed and ETA columns; messages printed with `progress.console.print` above the live display). Rich *could* show more if someone wrote more code for it; this measures the display a build tool would typically get.
* **Cargo** is an **emulation of its output format** (permanent `Compiling` lines, a `Building [==>] n/N: names` bar, errors above, a final `could not compile` and `generated N warnings` line), because no Rust toolchain is available in the test environment. It is not cargo itself and says nothing about cargo's speed.
* buildr writes the most bytes (2.5× Rich): it repainted a multi-line frame up to 20 times a second when measured (cap since lowered to 15 fps). Rich leaves the shortest scrollback because it shows less; Cargo's format leaves one line per compiled module.
* The usability side of the report (§9: time for independent users to find the blocker and the first actionable error) needs people and is **not** measured here.

Re-run: from a project directory, `scripts/compare/compare.py "$(cabal list-bin buildr)"` (needs `pip install pyte rich`).
