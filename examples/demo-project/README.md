# buildr Capability Showcase Demo Project

A multi-module Haskell demonstration project engineered to showcase the full feature set of **buildr**—the high-performance terminal compilation visualizer for Haskell.

This demo illustrates buildr's core compilation-visualization features using a realistic multi-module package.

---

## What This Demo Showcases

1. **Multi-Module Dependency Topology**:
   - Layered architecture with 6 library modules and 1 executable:
     `Demo.Types` & `Demo.Config` ➔ `Demo.Parser` & `Demo.Analytics` ➔ `Demo.Engine` & `Demo.Holes` ➔ `Main`.
2. **Project-Level Configuration**:
   - Configured via [`buildr.toml`](buildr.toml) demonstrating theme (`rasika`), view (`graph`), error style (`tadka`), and `keep-going = true`.
3. **All 5 Pure View Renderers (Visual Grammar v1)**:
   - **Graph Frontier View**: Active and pending compilation waves, slim progress bars (6–16 cells by terminal width), and monotonic timing.
   - **Zen View**: Single-line ultra-compact mode for narrow terminals (< 10 rows) and watch loops.
   - **Mosaic View**: Dense multi-column grid displaying all project modules simultaneously.
   - **Plain CI View**: Emits standard GitHub Actions `::group::`, `::error::`, and `::warning::` annotations.
   - **Linear Accessible View**: Deterministic plain-text sentences with 0 redraws for screen-reader accessibility.
4. **Error Handling & Diagnostics**:
   - **Tadka Diagnostics**: Rich source spans, clickable OSC 8 file links, and contextual hints.
   - **Typed Holes**: Prepared demonstration in [`Demo.Holes`](src/Demo/Holes.hs) for GHC hole-fit suggestions.
   - **Failure Summaries**: errors grouped by file with the modules (and packages) they block, the first error to fix, log tails for failed Cabal store dependencies, and actionable rebuild commands (`Next steps: Run 'buildr build <failed-units> --keep-going'`).
5. **Interactive Controls & Analytics**:
   - Real-time job slot tracking (`Slots: busy/total`).
   - Longest weighted critical path calculation.
   - Offline and online event replay via `buildr replay`.
6. **Universal Terminal Colour & Font Fallback Architecture**:
   - **4-Tier Colour Depth**: Automatic fallback between 24-bit TrueColor, ANSI 256-color palette (for Apple Terminal & tmux), 16-color ANSI, and Monochrome (`NO_COLOR`).
   - **3-Tier Font Glyphs**: Automatic adaptation across Rich Unicode 15, Basic UTF-8, and 7-bit ASCII for legacy/minimal environments.

---

## Directory Structure

```
examples/demo-project/
├── buildr.toml             # Project-level configuration resolution
├── cabal.project           # Cabal project configuration
├── demo-project.cabal      # Multi-module package definition
├── run-demo.sh             # Interactive terminal showcase script
├── README.md               # Showcase documentation
├── events/
│   ├── clean-build.jsonl   # Recorded from a real clean build (7 modules)
│   └── failure-build.jsonl # Recorded from a real build with a type error in Demo.Types:
│                           #   3 modules blocked, the executable not built
└── src/
    ├── Demo/
    │   ├── Types.hs        # Foundation data types
    │   ├── Config.hs       # Application configuration
    │   ├── Parser.hs       # Parsers depending on Types
    │   ├── Analytics.hs    # Metrics summary engine
    │   ├── Engine.hs       # Execution pipeline depending on Types, Config, Parser
    │   └── Holes.hs        # Typed-hole & diagnostic demonstration module
app/
└── Main.hs                 # Executable entry point (own directory, so the
                            # executable uses the library instead of recompiling it)
```


The traces in `events/` are real recordings made by `scripts/record-demo-traces.sh` (repository root) with the current buildr; the failure is a real compile error injected only for the recording.

---

## Running the Showcase

### 1. Instant Automated Walkthrough
Run the bundled showcase script from the repository root or demo directory:

```bash
# Make executable and run
chmod +x examples/demo-project/run-demo.sh
./examples/demo-project/run-demo.sh
```

### 2. Manual Replay of Canonical Views
Inspect the included Event Protocol v1 event streams in any view:

```bash
# Graph Frontier View (Default)
buildr replay examples/demo-project/events/clean-build.jsonl --view=graph

# Zen Compact View
buildr replay examples/demo-project/events/clean-build.jsonl --view=zen

# Mosaic Multi-Column View
buildr replay examples/demo-project/events/clean-build.jsonl --view=mosaic

# Plain / CI View with GitHub Annotations
buildr replay examples/demo-project/events/clean-build.jsonl --view=plain

# Screen-Reader Accessible Linear View
buildr replay examples/demo-project/events/clean-build.jsonl --view=linear

# Failure Presentation with Tadka Diagnostics & Store Log Tail
buildr replay examples/demo-project/events/failure-build.jsonl --view=graph
```

### 3. Live Compilation
When GHC 9.10+ and `cabal-install` are installed on your system:

```bash
cd examples/demo-project

# Standard build with live visualization
buildr build

# Continuous watch rebuild loop
buildr watch

# Native Cabal external command invocation
cabal buildr
```
