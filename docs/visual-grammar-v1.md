# buildr Visual Grammar v1 Specification

**Specification Version**: 1.0  
**Status**: Canonical Standard & Published Specification (§11, §23)  
**Reference Implementation**: [buildr](https://github.com/Bombay-Boyz/buildr)  

---

## 1. Design Philosophy: Distinction Without Colour

The foundational requirement of **buildr Visual Grammar v1** is that every compilation state, lifecycle event, and progress transition MUST be uniquely identifiable by **glyph, label, and layout alone**.

Colour is used strictly as a secondary reinforcement (WCAG 2.1 compliance). In environments without color support (`TERM=dumb`, `NO_COLOR=1`, monochrome terminals) or for color-blind users, zero structural information is lost.

---

## 2. State & Glyph Matrix

Visual states adapt dynamically across three glyph tiers based on the terminal's font and locale capabilities (`GlyphRichUnicode`, `GlyphBasicUtf8`, `GlyphAscii7`):

| State | Rich Unicode | Basic UTF-8 | Strict 7-bit ASCII | Semantic Meaning & Informational Text |
|---|:---:|:---:|:---:|---|
| **Done** | `●` | `✔` | `[O]` | Reported compilation time and heap allocation. |
| **Compiling** | `◐` | `o` | `[>]` | Elapsed observed time against statistical estimate. |
| **Overrun** | `▲` | `!` | `[!]` | Exceeded statistical median duration (`+Xs vs usual`). |
| **No History** | `◎` | `?` | `[?]` | Compiling module with no prior recorded history. |
| **Waiting** | `○` | `·` | `[ ]` | Pending module awaiting upstream dependencies. |
| **Skipped** | `◇` | `-` | `[-]` | Cached or unchanged module (`interface unchanged`). |
| **Folded Group**| `▸` | `>` | ` > ` | Collapsed subtree showing done/compiling counts. |
| **Failed** | `✖` | `X` | `[X]` | Fatal compilation failure (`✖ n errors`). |
| **Blocked** | `⊘` | `#` | `[#]` | Unreached due to upstream dependency failure. |
| **Not Reached** | `◌` | `.` | `[.]` | Target aborted before compilation was attempted. |

---

## 3. Progress Bar Geometry & Font Fallbacks

### 3.1 Cell Geometry
Progress bars are slim and scale with terminal width: **6 cells** below 60 columns, **10** below 100, **12** below 140 and **16** above (`calculateDynamicBarWidth`). With eighth-block glyphs, 10 cells already give 80 visible steps; the reclaimed columns go to module names, phase and memory. Module rows use a bar half that width (minimum 6). The overall summary bar in the zen/compact line keeps 20 cells.

### 3.2 Tiered Character Resolution
- **Tier 1: Rich Unicode 15**: Fractional cells use Unicode eighth-block characters (` ▏▎▍▌▋▊▉█`):
  $$\text{remainder} = \lfloor 8 \times (\text{fractional remainder}) \rfloor$$
- **Tier 2: Basic UTF-8**: Single-width solid blocks `[████████            ]`.
- **Tier 3: Strict 7-bit ASCII**: Equal-sign progress bars `[========            ]` for minimal shells and non-UTF8 locales.

---

## 4. Layout Rules & View Modes

### 4.1 Tree Truncation & Frontier Priority
1. **Height budget**: the whole live frame fits in $H - 1$ rows (it never makes the terminal scroll). Header, bottleneck line, folded-dependencies line, overall bar and key help are fixed; units share the rest.
2. **Per unit**: modules that are compiling, failed or blocked are always shown (pinned); then the three most recently finished; everything else folds into one line (`▸ 18 done · 6 waiting · 2 not reached`).
3. **If the window is still too short**: recently finished rows are dropped first, then rows are cut with a `… N more rows (window too short)` line.
4. **Bottleneck line**: `Bottleneck: M compiling 2.5s · 36 modules wait on it` names the compiling module that the most unfinished modules of its unit depend on (counted from the observed module graph only).

### 4.2 Error Formatting & Scrollback Cleanliness
1. GHC and cabal output (including errors) is printed **above** the live frame, permanently; the frame is redrawn below it.
2. Live frames are rewritten in place: return to the frame's first row, rewrite each line clearing to end of line (`\ESC[K`), clear the rest of the screen (`\ESC[J`), inside synchronized output (`\ESC[?2026h` … `\ESC[?2026l`). Every line is cut to the terminal's width in cells (East Asian Wide and emoji = 2, combining marks = 0), so no line wraps.
3. Redraws happen when something changes, at most 15 per second, plus a 250 ms refresh when idle.
4. When the build ends the live frame is erased; the scrollback keeps only the diagnostics and the summary block.

### 4.3 Standard Views
* **Dashboard View** *(Default)*: Responsive `Package -> Component -> Module` hierarchy with fixed `Stage` (18) and `Time` (10) columns, pinned compiling/failed/blocked rows plus 3 recent `Done`, folded remainder, provenance-tagged metrics, largest-remainder phase work, deterministic Kahn critical path (excluding `{-# SOURCE #-}` edges), and 6 finality labels (`SUCCESS`, `FAILED`, `CANCELLED`, `INTERRUPTED / INCOMPLETE`, `BUILDR ERROR`, `BUILDING`).
* **Graph View** (`--view graph`): Visual dependency frontier and active compiling units.
* **Zen / Compact View** (`--view zen` or `--view compact`): one line — bar, n/N, state, the module compiling now and for how long, error and warning counts — cut to the window width; used automatically when rows $< 10$.
* **Mosaic View**: High-density multi-column module grid for large monitors.
* **Plain / CI View**: Non-interactive sequential stream formatting with GitHub Actions `::group::` folds.
* **Linear View**: Accessible, non-redraw sequential stream formatted for screen readers.
