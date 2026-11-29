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
| **Overrun** | `◐` | `!` | `[!]` | Exceeded statistical median duration (`+Xs vs usual`). |
| **No History** | `○` | `·` | `[ ]` | Compiling module with no prior recorded history. |
| **Waiting** | `○` | `·` | `[ ]` | Pending module awaiting upstream dependencies. |
| **Skipped** | `◇` | `-` | `[-]` | Cached or unchanged module (`interface unchanged`). |
| **Folded Group**| `▸` | `>` | ` > ` | Collapsed subtree showing done/compiling counts. |
| **Failed** | `✖` | `X` | `[X]` | Fatal compilation failure (`✖ n errors`). |
| **Blocked** | `⊘` | `#` | `[#]` | Unreached due to upstream dependency failure. |
| **Not Reached** | `◌` | `.` | `[.]` | Target aborted before compilation was attempted. |

---

## 3. Progress Bar Geometry & Font Fallbacks

### 3.1 Cell Geometry
All progress bars in `buildr` conform to a fixed geometric budget of **20 character cells** (dynamically scaled across 8–28 cells on narrow/wide terminals), right-aligned before the module diagnostic/info column.

### 3.2 Tiered Character Resolution
- **Tier 1: Rich Unicode 15**: Fractional cells use Unicode eighth-block characters (` ▏▎▍▌▋▊▉█`):
  $$\text{remainder} = \lfloor 8 \times (\text{fractional remainder}) \rfloor$$
- **Tier 2: Basic UTF-8**: Single-width solid blocks `[████████            ]`.
- **Tier 3: Strict 7-bit ASCII**: Equal-sign progress bars `[========            ]` for minimal shells and non-UTF8 locales.

---

## 4. Layout Rules & View Modes

### 4.1 Tree Truncation & Frontier Priority
1. **Dynamic Row Allocation**: Terminal height minus header and summary block ($H - 8$).
2. **Deepest First Folding**: Deep dependency subtrees are folded first into `▸` group nodes.
3. **Frontier Invariant**: Active compiling modules (`◐`) are NEVER folded; they remain pinned in the active frontier view.

### 4.2 Error Formatting & Scrollback Cleanliness
1. Errors print **above** the active live region.
2. In-progress live frames are rewritten in place using `\ESC[K` line clear sequences.
3. The final exit frame preserves an honest, linear scrollback history with a deterministic summary block.

### 4.3 Standard Views
* **Graph View** (Default): Visual dependency frontier and active compiling units.
* **Zen View** (One-line / Narrow): Minimalist single-line progress indicator, activated dynamically when rows $< 10$.
* **Mosaic View**: High-density multi-column module grid for large monitors.
* **Plain / CI View**: Non-interactive sequential stream formatting with GitHub Actions `::group::` folds.
* **Linear View**: Accessible, non-redraw sequential stream formatted for screen readers.
