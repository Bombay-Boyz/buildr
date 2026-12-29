# Terminal backend decision (updated for unified drill-down view)

**Date:** 2026-12-29 · **Decision:** adopt **`brick` / `vty`** (`brick >=3.1 && <3.2`, `vty >=6.1 && <6.7`, `vty-crossplatform >=0.4 && <0.6`) for the interactive unified drill-down view (`Buildr.Term`), while keeping `Buildr.Text` for non-interactive output and `--no-wait`.

*This supersedes the earlier 2026-11-30 decision to keep the hand-written inline painter.*

## Why Brick / Vty won

1. **Unified Levels 0–4 drill-down UI:** `buildr` moved from 6 separate inline views to a single hierarchical explorer (`Build → Unit → Module → Phase/Diagnostic → Source`) with stable row identity, scrollable viewports (`RnTree`, `RnInspector`), search (`/`), filters (`f`, `t`), and safe `$VISUAL`/`$EDITOR` launch (`e` via `suspendAndResume`).
2. **Post-build stay-open mode:** The interactive view now stays open after build completion until the user presses `q`, so errors, phase timings, critical paths, and source excerpts remain inspectable. Users who want an immediate exit pass `--no-wait`, which prints `Buildr.Text` directly.
3. **Alternate screen & line diffing:** `vty` manages the alternate screen, diff-based repainting, resize events (`EvResize`), and cross-platform terminal input parsing natively — eliminating the bespoke ANSI painter and CSI/SS3 parser maintenance burden.
4. **Compatibility verified:** `brick-3.1`, `vty-6.6`, `vty-unix-0.5.0.0`, and `vty-crossplatform-0.5.0.0` resolve and build cleanly with `-Werror` across **GHC 9.10.3**, **GHC 9.12.4**, and **GHC 9.14.1**.

## Architecture

- Pure analytics (`Buildr.Analytics.buildReport`) computes every metric once.
- Pure view state (`Buildr.View.State`) holds stable `FocusNode` identity and append-only row ordering.
- Pure frame renderer (`Buildr.View.Render`) emits sanitized (`StripAll`) `ViewFrame`s in two layouts (`>= 100` side-by-side, `< 100` stacked).
- Thin `brick`/`vty` shell (`Buildr.Term`) handles `BChan` updates, viewports, keyboard dispatch, and `suspendAndResume` editor launch.
- Non-interactive / CI / `--no-wait` runs render `Buildr.Text` from the exact same `BuildReport`.
