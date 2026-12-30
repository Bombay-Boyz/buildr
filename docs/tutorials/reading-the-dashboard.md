# Tutorial 2: Reading the Default Dashboard

`buildr build` opens the unified **`brick`/`vty` drill-down view** by default (Levels 0–4: `Build → Unit → Module → Phase/Diagnostic → Source`, side-by-side when `W >= 100`, stacked when `W < 100`, staying open until `q`; pressing `q`/`Ctrl-C` mid-build cancels promptly; pass `--no-wait` for immediate `Buildr.Text` output or `--no-color` for black and white). The custom dark theme renders `Ink`/`Surface`/`Raised` panes with syntax-highlighted source excerpts and backticked diagnostic identifiers on 24-bit/256-colour terminals. Legacy `--view dashboard` remains available with a deprecation warning during `0.2.x`. Every displayed number traces directly to GHC, Cabal, the monotonic clock, or your timing history cache — missing data is omitted rather than guessed.

![buildr Dashboard rendered from multi-clean.jsonl](../assets/dashboard-demo.svg)

To inspect parallelism over time, run `buildr timeline trace.jsonl` or `buildr replay trace.jsonl --view lanes`:

![buildr slot-by-time timeline rendered from multi-clean.jsonl](../assets/timeline-demo.svg)

## Layout regions (top to bottom)

1. **Identity & finality line:** Shows `buildr`, the build finality (`RUNNING`, `SUCCESS`, `FAILED`, `CANCELLED`, `INTERRUPTED / INCOMPLETE`, or `BUILDR ERROR`), known module count (qualified with `(partial)` when the module graph came from a source scan), GHC version, and optimisation profile.
2. **Metrics & provenance line:** Displays wall/elapsed duration with provenance (`observed` / `reported`), overrun notice (`+Xs vs usual`) when strictly above `1.5×` median, deduplicated error/warning counts, and remaining-time estimate **only** when every remaining module has history (otherwise showing `N timed · N untimed`).
3. **Tree header & columns (`W >= 60`):**
   - Hierarchy column (`Package / Component / Module`, `W - 30` cells).
   - Fixed `Stage` column (`18` cells).
   - Fixed `Time` column (`10` cells).
4. **Hierarchy rows:**
   - Grouped as `Package (name-version) → Component → Module`.
   - Active (`compiling`), `failed`, and `blocked` modules are **pinned** so failures never scroll off screen, followed by up to 3 most recently finished modules.
   - Older finished and waiting rows fold into one line (`▸ N done · N waiting`).
   - Modules on the computed critical path carry a quiet left-margin marker (`▎` in Unicode, `│` in basic UTF-8, `>` in strict ASCII).
5. **Analytics rows (shown when terminal size permits):**
   - `W >= 80, H >= 18`: up to 2 analytics rows (phase distribution, dependency-path status).
   - `W >= 100, H >= 20`: up to 5 rows (top module timings, top-4 + `Other` phase distribution summing to 100% by largest remainder, dependency-path status, slots busy/total, and `vs previous comparable build`).
6. **Footer legend:** Glyph meanings adapted to the active glyph tier.

## Responsive collapse

- When terminal height `< 10` rows or width `< 60` columns, `Dashboard` automatically collapses to **`Zen`** (single-line summary).
- When `stdout` is not a TTY (unless `--view linear` is requested), `buildr` falls back to **`Plain`** with one `stderr` notice and emits zero cursor-movement sequences.

## Related references

- [Visual Grammar v1](../visual-grammar-v1.md)
- [Configuration & Environment Variables](../reference/configuration-and-env.md)
