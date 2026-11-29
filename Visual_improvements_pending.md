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

1. **The Multi-Line Cursor Reset Defect**:
   - `buildr` renders a multi-line Graph Frontier view (12 to 20 lines).
   - In [`src/Buildr/Cli.hs`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli.hs#L1218), `liveRenderLoop` outputs `putStr "\r\ESC[K"` followed by `TIO.putStr frame`.
   - Printing `frame` with `\n` pushes the physical cursor down 15 to 20 rows.
   - The escape sequence `\r\ESC[K` only returns to column 0 of the **bottom-most line** and clears that single line. It **never moves the cursor back up** to the top of the frame (`\ESC[<N>A`).
   - Every 150ms tick prints a completely new 15-line block below the previous one, causing the screen to violently scroll downward at high speed.

2. **Overly Wide Progress Bars Triggering Line Wrapping**:
   - The default progress bar is hardcoded to 20 cells (`[████████████████████]`), occupying 22 horizontal characters.
   - On standard 80-column terminal splits, package names + broad bars + module paths + duration + memory allocations exceed 80 columns.
   - When a terminal wraps a line, 1 logical row becomes 2 physical rows. This breaks cursor math, pushes the screen down even further, and clips critical diagnostic information.

3. **Instantaneous Replay Flash**:
   - In `buildr replay`, all recorded JSON Lines events are parsed and folded in memory in `< 0.5 ms`.
   - The entire build history is dumped as a finished frame instantaneously. Viewers cannot observe compilation waves, active slots, or module transitions.

4. **Terminal Scrollback Buffer Pollution**:
   - Because frames are repeatedly appended rather than overwritten in place, hundreds of intermediate transient frames remain in the terminal's scrollback history, burying previous command outputs and compiler diagnostics.

---

## 3. Industry Research & Best Practices in Terminal TUI Rendering

Research into gold-standard terminal engines (Rust's **`indicatif`**, Go's **`mpb`**, **`ratatui`**, Charmbracelet's **`bubbletea`**, and Python's **`rich`**) reveals seven foundational rules for rock-solid, flicker-free terminal rendering:

### Rule 1: Absolute Hardware Cursor Discipline
* **Hide the Cursor on Startup**: Modern terminal emulators show an active hardware block cursor. During rapid line overwriting, the cursor jumps across coordinates, creating visible flicker. Modern tools immediately hide the cursor with `\ESC[?25l` on initialization.
* **Guaranteed Cursor Restoration**: Terminal restore hooks (`\ESC[?25h`) must be installed on normal exit, `SIGINT` (Ctrl+C), `SIGTERM`, and unhandled exceptions.

### Rule 2: In-Place Multi-Line Rewinding (`\ESC[<N>A`)
* **Never Clear the Whole Screen (`\ESC[2J` is banned)**: Full-screen clears cause harsh black flashes and wipe terminal history.
* **Line Height Tracking**: The renderer must store the exact number of physical lines rendered in the prior frame ($N_{\text{prev}}$).
* **The Rewind Sequence**:
  1. Rewind cursor up: `\ESC[<N>A`
  2. Return to column 0: `\r`
  3. For each line: print content + emit `\ESC[K` (clear to end of line).
  4. If new frame has fewer lines ($N_{\text{new}} < N_{\text{prev}}$): clear remaining stale rows below with `\ESC[J`.

### Rule 3: Strict Line Clamping to Prevent Accidental Line Wrapping
* **The Fatal Bug of Multi-Line TUIs**: In ANSI terminal emulation, if a string is even 1 character wider than the terminal width ($W$), the terminal wraps it onto the next row.
* **Why this breaks everything**: If 1 logical line becomes 2 physical lines, `\ESC[<N>A` only moves up $N$ physical lines, undershooting the top of the frame by 1 line every tick! Within seconds, the UI collapses into cascading garbage.
* **Best Practice**: Every single rendered line MUST be strictly truncated to `cols - 1` characters, with trailing ANSI escapes preserved.

### Rule 4: Slim, High-Density Progress Bar Geometry
* In modern TUI design, giant 20-to-40 cell progress bars are considered an obsolete legacy of 1980s ASCII terminal limits.
* Using Unicode fractional eighths (` ▏▎▍▌▋▊▉█`), a **10-cell slim bar** provides **80 discrete sub-character progress states** (1.25% resolution)—indistinguishable to the human eye from a continuous graphical bar.
* Slimming the bar from 20 cells to 10 cells frees up **10 to 12 horizontal character columns**. This provides ample room for full module paths, compilation phases (`[typecheck]`, `[codegen]`), and memory allocations on the exact same line, preventing height creep and keeping the screen still.

### Rule 5: Frame-Rate Throttling (Locked 10–15 FPS)
* High-speed compilers (like GHC compiling small modules) can emit hundreds of lifecycle events per second.
* Attempting to render a terminal frame on every single IPC event chokes the OS Pseudo-Terminal (PTY) buffer, creating massive latency and tearing.
* **Best Practice**: Ingest events asynchronously into a pure in-memory model (`MVar BuildModel`), and let a dedicated rendering thread draw at a steady, calm 10 to 15 FPS (66ms–100ms ticks).

### Rule 6: Time-Scaled Event Replay
* Recorded build traces contain high-precision monotonic timestamps (`evTimestampNs`).
* For replays and demos, replay engines must compute the delta between timestamps ($\Delta t$) and sleep for $\Delta t / \text{speed}$ before rendering each step, giving viewers a smooth, human-perceptible playback of the compilation.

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
| **VIS-1** | Frame Overwriting | Runaway scrolling caused by printing multi-line frames with only `\r\ESC[K` | Two-pass in-place frame overwriting: rewind cursor up by $N_{\text{prev}}$ lines (`\ESC[<N>A\r`) and clear trailing content with `\ESC[K` | `Buildr.Cli` |
| **VIS-2** | Bar Geometry | 20-cell progress bar is unnecessarily wide, crowding out data columns | Slim, high-density progress bar geometry (compact 8-to-12 cells) utilizing fractional eighth resolution (` ▏▎▍▌▋▊▉█`) | `Buildr.Grammar`, `Buildr.View` |
| **VIS-3** | Viewport Clamping | Module list grows taller than terminal window height ($H$), causing scroll overflow | Strict viewport budgeting ($H - 4$ rows): pin active compiling frontier, fold deep inactive trees, and clamp total height | `Buildr.View` |
| **VIS-4** | Animated Replay | `replay` processes events in 0.5ms with zero time pacing | Time-scaled animated event replay (`--speed=1x`, `--speed=2x`, `--pace=Nms`) computing nanosecond timestamp deltas | `Buildr.Cli` |
| **VIS-5** | Scrollback Hand-off | Obsolete intermediate frames pollute terminal scrollback history | Epilogue clean-up: clear in-place live canvas on completion and emit only permanent diagnostics and the final Summary Block | `Buildr.Cli` |

---

## 5. Detailed Technical Specifications

---

### VIS-1: Zero-Jerk In-Place Multi-Line Overwriting (`Buildr.Cli`)

#### 5.1 Concrete Implementation Blueprint
In `Buildr.Cli`:
1. Define `InPlaceState` holding `ipsLastLineCount :: !Int` and `ipsFirstFrame :: !Bool`.
2. Wrap `liveRenderLoop` in `withCursorHidden`:
   ```haskell
   -- | Executes an action with the terminal cursor hidden, guaranteeing restoration.
   withCursorHidden :: IO a -> IO a
   withCursorHidden action = bracket_ (putStr "\ESC[?25l" >> hFlush stdout)
                                      (putStr "\ESC[?25h" >> hFlush stdout)
                                      action
   ```
3. Implement `renderFrameInPlace`:
   ```haskell
   renderFrameInPlace :: MVar InPlaceState -> Text -> IO ()
   renderFrameInPlace stateVar frameText = do
     let newLines = T.lines frameText
         newCount = length newLines
     modifyMVar_ stateVar $ \st -> do
       let prevCount = ipsLastLineCount st
       -- 1. Rewind cursor up to the top of the previous frame
       when (prevCount > 0) $
         putStr ("\ESC[" <> show prevCount <> "A\r")
       
       -- 2. Print every line with guaranteed trailing line-clear (\ESC[K)
       forM_ newLines $ \line ->
         TIO.putStrLn (line <> "\ESC[K")
       
       -- 3. If previous frame had more lines, wipe out residual rows below
       when (prevCount > newCount) $ do
         let excess = prevCount - newCount
         replicateM_ excess (putStrLn "\ESC[2K")
         putStr ("\ESC[" <> show excess <> "A\r")
       
       hFlush stdout
       pure st { ipsLastLineCount = newCount, ipsFirstFrame = False }
   ```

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

### VIS-4: Time-Scaled Animated Replay Engine (`Buildr.Cli`)

#### 5.4 Replay Pacing Architecture
Extend `buildr replay`:
```bash
buildr replay trace.jsonl --pace=50ms
buildr replay trace.jsonl --speed=1x
buildr replay trace.jsonl --speed=2x
```
1. Parse event stream with timestamps (`evTimestampNs`).
2. When `--pace=50ms` is specified:
   - Run a 20 FPS loop.
   - Advance model state to match elapsed virtual time.
   - Redraw frame in place via `renderFrameInPlace`.
3. Viewers see modules smoothly advance, bars fill gradually, and slots transition in real-time.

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

3. **Property 60: Paced Replay Timestamp Monotonicity**
   ```haskell
   prop_pacedReplayTimestampMonotonic :: [Event] -> Property
   prop_pacedReplayTimestampMonotonic events =
     let times = map evTimestampNs events
     in isSorted times
   ```

---

## 7. Action Plan & Roadmap

- [ ] **Phase 1: Geometry & Viewport Budgeting**: Implement slim bars (`slimBarWidth = 10`) and height clamping in `Buildr.Grammar` and `Buildr.View`.
- [ ] **Phase 2: In-Place Redraw Engine**: Implement cursor-up rewinding (`\ESC[<N>A`), line-clearing (`\ESC[K`), and cursor hiding (`\ESC[?25l`) in `Buildr.Cli`.
- [ ] **Phase 3: Clean Epilogue**: Implement transient canvas erasure and permanent summary block printing on exit.
- [ ] **Phase 4: Time-Paced Replay**: Add `--pace` and `--speed` flags to `buildr replay` with nanosecond delta pacing.
- [ ] **Phase 5: Demo Integration**: Update `./examples/demo/run-demo.sh` to use paced replays and slim bars.
- [ ] **Phase 6: Invariant Testing**: Implement Properties 58–60 in `test/Spec.hs` and verify all tests pass.
