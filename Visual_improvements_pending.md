# Visual Improvements & Terminal Stability Specification: Beating Rust's Compilation Interface

**Document:** `Visual_improvements_pending.md`  
**Status:** Canonical Implementation Specification & Action Plan  
**Target Milestone:** Beat Rust's Compilation Rendering & Terminal UX Standards  
**Governing Documents:** [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/vision-document.md) (§1, §11, §12, §16, §19), [Visual Grammar v1](file:///Users/air/Documents/seby/projects/Haskell/buildr/docs/visual-grammar-v1.md), [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/haskell-engineering-standard.md)

---

## 1. Executive Summary & Objective

`buildr`'s primary, non-negotiable objective (§1) is to **provide a compilation rendering better than Rust's or any other current language's, and set the standard for how build progress is shown in a terminal**.

> [!IMPORTANT]
> **"Remember: we have to beat Rust."**  
> Rust's Cargo is beloved because running `cargo build` feels **calm, rock-solid, and readable**. The progress bar stays on a single line, updates quietly in place, and never jerks or scrolls. The human eye rests effortlessly.
>
> In contrast, running `buildr` today feels **chaotic, frantic, and unreadable**. The terminal violently jerks downward 7 to 10 times a second like a runaway receipt printer. You cannot read module names, track progress bars, or see allocations because text is constantly flying off the top of the screen. In the replay demos, the build finishes in a split-second flash before anyone can perceive what happened.
>
> To beat Rust, `buildr` cannot merely provide more data—it must deliver a terminal experience that is **motionless, elegant, butter-smooth, and visually superior**.

---

## 2. Root Cause Analysis: Why the Screen Jerks & Rushes

1. **Overly Wide Progress Bars Triggering Line Wrapping**:
   - The default progress bar is hardcoded to 20 cells (`[████████████████████]`), occupying 22 horizontal characters.
   - On standard 80-column terminal splits, package names + broad bars + module paths + duration + memory allocations exceed 80 columns.
   - When a terminal wraps a line, 1 logical row becomes 2 physical rows. This breaks cursor math, pushes the screen down even further, and clips critical diagnostic information.

---

## 3. Industry Research & Best Practices in Terminal TUI Rendering

Research into gold-standard terminal engines (Rust's **`indicatif`**, Go's **`mpb`**, **`ratatui`**, Charmbracelet's **`bubbletea`**, and Python's **`rich`**) reveals seven foundational rules for rock-solid, flicker-free terminal rendering:

### Rule 4: Slim, High-Density Progress Bar Geometry
* In modern TUI design, giant 20-to-40 cell progress bars are considered an obsolete legacy of 1980s ASCII terminal limits.
* Using Unicode fractional eighths (` ▏▎▍▌▋▊▉█`), a **10-cell slim bar** provides **80 discrete sub-character progress states** (1.25% resolution)—indistinguishable to the human eye from a continuous graphical bar.
* Slimming the bar from 20 cells to 10 cells frees up **10 to 12 horizontal character columns**. This provides ample room for full module paths, compilation phases (`[typecheck]`, `[codegen]`), and memory allocations on the exact same line, preventing height creep and keeping the screen still.

### Rule 5: Frame-Rate Throttling (Locked 10–15 FPS)
* High-speed compilers (like GHC compiling small modules) can emit hundreds of lifecycle events per second.
* Attempting to render a terminal frame on every single IPC event chokes the OS Pseudo-Terminal (PTY) buffer, creating massive latency and tearing.
* **Best Practice**: Ingest events asynchronously into a pure in-memory model (`MVar BuildModel`), and let a dedicated rendering thread draw at a steady, calm 10 to 15 FPS (66ms–100ms ticks).

### Rule 7: Epilogue Clean-Up & Clean Scrollback Hand-off
* While compilation is active: the multi-line dashboard lives in place.
* When compilation finishes:
  1. The transient in-place dashboard is wiped cleanly from the screen (`\ESC[<N>A\r\ESC[J`).
  2. Any compiler warnings, errors, and source spans are printed permanently.
  3. The final canonical Summary Block is printed permanently.
  4. The cursor is restored to normal at the shell prompt.

---

## 4. Issue Index & Implementation Specifications

| Issue # | Domain | Core Defect | Gold Standard Solution | Implementing Module |
|---|---|---|---|---|
| **VIS-2** | Bar Geometry | 20-cell progress bar is unnecessarily wide, crowding out data columns | Slim, high-density progress bar geometry (compact 8-to-12 cells) utilizing fractional eighth resolution (` ▏▎▍▌▋▊▉█`) | `Buildr.Grammar`, `Buildr.View` |
| **VIS-3** | Viewport Clamping | Module list grows taller than terminal window height ($H$), causing scroll overflow | Strict viewport budgeting ($H - 4$ rows): pin active compiling frontier, fold deep inactive trees, and clamp total height | `Buildr.View` |
| **VIS-5** | Scrollback Hand-off | Obsolete intermediate frames pollute terminal scrollback history | Epilogue clean-up: clear in-place live canvas on completion and emit only permanent diagnostics and the final Summary Block | `Buildr.Cli` |

---

## 5. Detailed Technical Specifications

---

### VIS-2: Slim & Proportional Progress Bar Geometry (`Buildr.Grammar`, `Buildr.View`)

#### 5.2 Geometry Redesign
* **Standard Bar Width**: Change default bar width from 20 to **10 cells** (`slimBarWidth = 10`).
* **Fractional Resolution**:
  $$8 \text{ eighths/cell} \times 10 \text{ cells} = 80 \text{ discrete steps (1.25\% resolution)}$$
* **Dynamic Scaling (`calculateSlimBarWidth`)**:
  - Columns $< 60$: 6 cells (48 discrete steps)
  - Columns $< 100$: 10 cells (80 discrete steps)
  - Columns $< 140$: 12 cells (96 discrete steps)
  - Columns $\ge 140$: 16 cells (128 discrete steps)
* **Horizontal Space Reallocation**:
  By reclaiming 10 to 12 characters, rows on an 80-column terminal format cleanly as:
  ```text
  ● Buildr.Core.Analytics [██████████] 85ms (3 MB) · codegen
  ◐ Buildr.Core.Engine    [█████▎    ] 52% (est 1.1s) · typecheck
  ```

---

### VIS-3: Viewport Clamping & Height Budgeting (`Buildr.View`)

#### 5.3 Height Constraints
To prevent multi-line output from exceeding the terminal window height:
$$\text{Max Visible Rows} = \max 4 \; (\text{tdRows dims} - 6)$$
1. **Frontier Priority**: Modules in `VisCompiling` or `VisOverrun` are permanently pinned at the top.
2. **Done Priority**: Show up to the 3 most recently finished modules.
3. **Queue Folding**: Remaining modules in `VisWaiting` or `VisDone` are folded into a single clean line:
   ```text
     ▸ 18 modules finished | 6 modules in queue
   ```
4. **Invariant**: Total frame height strictly $\le \text{tdRows dims}$, guaranteeing that terminal auto-scroll is never triggered.

---

### VIS-5: Clean Terminal Hand-Off & Scrollback Epilogue (`Buildr.Cli`)

#### 5.5 Build Completion Epilogue
Upon compilation termination:
```haskell
-- In runBuild IO completion:
st <- readMVar stateVar
let prevCount = ipsLastLineCount st
-- 1. Erase transient in-place dashboard completely
when (prevCount > 0) $ do
  putStr ("\ESC[" <> show prevCount <> "A\r\ESC[J")
  hFlush stdout

-- 2. Restore cursor
putStr "\ESC[?25h"

-- 3. Emit permanent diagnostics and canonical Summary Block to scrollback
unless (viewMode == ViewZen) $ do
  summaryModel <- attachFailedStoreLogs finalModel
  TIO.putStr (renderSummaryBlockWithCaps caps resolvedTheme summaryModel totalWallNs)
```

---

## 6. Verification & Invariant Properties (`test/Spec.hs`)

QuickCheck invariant properties to enforce:

1. **Property 58: Slim Bar Bounds & Monotonicity**
   ```haskell
   prop_slimBarWidthBounds :: Property
   prop_slimBarWidthBounds = forAll (choose (-20, 300)) $ \cols ->
     let w = calculateSlimBarWidth cols
     in w >= 6 && w <= 16
   ```

2. **Property 59: Frame Line Count Strictly Bounded by Window Height**
   ```haskell
   prop_frameHeightBoundedByDimensions :: TerminalDimensions -> BuildModel -> Property
   prop_frameHeightBoundedByDimensions dims model =
     let frame = renderGraphViewWithDimsAndCaps defaultCaps rasikaTheme dims Nothing model
         lineCount = length (T.lines frame)
     in tdRows dims >= 10 ==> lineCount <= tdRows dims
   ```

---

## 7. Action Plan & Roadmap

- [ ] **Phase 1: Geometry & Viewport Budgeting**: Implement slim bars (`slimBarWidth = 10`) and height clamping in `Buildr.Grammar` and `Buildr.View`.
- [ ] **Phase 3: Clean Epilogue**: Implement transient canvas erasure and permanent summary block printing on exit.
- [ ] **Phase 5: Demo Integration**: Update `./examples/demo/run-demo.sh` to use paced replays and slim bars.
- [ ] **Phase 6: Invariant Testing**: Implement Properties 58–60 in `test/Spec.hs` and verify all tests pass.
