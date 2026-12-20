# Terminal backend decision (audit Stage 3, pending B5)

**Date:** 2026-11-30 · **Decision:** keep the current renderer for the live build view; revisit Brick/Vty only for a future optional full-screen inspector.

The audit asked for Brick/Vty, a custom virtual-screen renderer, and the current renderer (after its correctness fixes) to be compared on the same fixtures, Unicode corpus, resize cases, latency, dependency footprint and maintenance cost, and warned against choosing on familiarity.

## Hard requirement first

buildr's live view is **inline**: it draws below the shell prompt, prints GHC diagnostics permanently above itself, and erases itself at the end so the scrollback keeps only diagnostics and the summary (Visual spec VIS-5). Plain logs and CI must stay untouched.

Vty (and therefore Brick) owns the whole terminal: it switches to the alternate screen and restores the previous screen on exit, so nothing drawn during the build remains in scrollback. That fails the requirement regardless of how well it scores elsewhere, so no Brick prototype was built for the live view.

## Scores

| Criterion | Current renderer | Brick / Vty | Custom virtual screen + diff |
|---|---|---|---|
| Inline mode, output kept in scrollback | Yes (VIS-5) | **No** — alternate screen | Yes |
| Frame correctness | 10,000-frame VT-emulator test: exact content, no scroll growth | Mature, diff-based | Would need the same tests |
| Resize | `scripts/test-resize.py`: 0 oversize frames, 0 remnants | Native | Would need the same tests |
| Unicode cells | 17-case corpus + 500 random truncation cases (`charCellWidth`) | Own width tables | Would reuse `charCellWidth` |
| Event → screen latency | p95 44–51 ms (`scripts/bench-latency.py`), 15 fps cap (lowered from 20 fps) | Not measured (not prototyped) | Same cap would apply |
| Bytes per frame | ~0.7 KB at 120 columns (≈10.5 KB/s at 15 fps) | Smaller (cell diff) | Smaller (cell diff) |
| Extra dependencies | **0** | **18 packages** (measured with `cabal build --dry-run`: brick, vty, vty-unix, vty-crossplatform, megaparsec, microlens, microlens-th, microlens-mtl, text-zipper, config-ini, …) | 0 |
| Windows console | VT sequences after `enableVirtualTerminalProcessing` (implemented, pending Windows CI runtime pass) | vty-windows backend | VT sequences |
| Code to maintain | ~150 lines (`paintFrame`, `LiveConsole`, render loop) | Library | Several hundred lines more |

## Why not the diff renderer

The full-frame repaint is wrapped in synchronized output (DEC 2026), so terminals that support it show no tearing, and at ~0.7 KB per frame the bandwidth saved by diffing (~10.5 KB/s at most) does not matter for a build view. A diff renderer adds code and a second screen model to keep in sync, for no measured user-visible gain.

## When to revisit

* An interactive full-screen mode (`buildr inspect` over a recorded trace: navigate packages, modules, diagnostics) is where Brick fits: alternate screen is expected there, and it would bring Windows console support via vty-windows.
* If a terminal in the real-terminal matrix (pending C5) shows tearing or reflow damage that synchronized output does not prevent.
