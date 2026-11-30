# buildr Comprehensive Demonstration Suite

A production-grade, multi-faceted showcase demonstrating **buildr**'s compilation rendering, dependency graph frontier visualization, and error diagnostics across both single-package projects and multi-package monorepo workspaces.

---

## Workspace Architecture

```
examples/demo/
├── run-demo.sh               # Unified interactive & CLI demonstration launcher
├── README.md                 # Demonstration documentation
├── single/                   # Option A: Single-Package Project
│   ├── buildr.toml           # Project-level configuration
│   ├── demo-project.cabal    # 4-tier module hierarchy (7 modules, 2 components)
│   ├── events/               # Real recorded traces (scripts/record-demo-traces.sh)
│   ├── src/                  # Library sources
│   └── app/                  # Executable entry point
└── multi/                    # Option B: Multi-Package Monorepo Workspace
    ├── cabal.project         # Multi-package project workspace (6 packages)
    ├── buildr.toml           # Workspace configuration overrides
    ├── events/
    │   ├── multi-clean.jsonl # Real build: 6 packages, 12 modules
    │   └── multi-failure.jsonl # Real build where core-types fails (Core.Id does not export
    │                           #   EntityId): its 5 dependent packages (9 modules) are not built
    └── packages/
        ├── core-types/       # Level 0: Foundation types, entities, clocks
        ├── crypto-util/      # Level 1: Hashing & tokens (depends on core-types)
        ├── storage-db/       # Level 1: In-memory KV store (depends on core-types)
        ├── compute-engine/   # Level 2: Pipelines & worker pools
        ├── api-gateway/      # Level 3: Request router & dispatch handler
        └── app-cli/          # Level 4: Unified client executable
```

---

## Running the Showcase

### 1. Interactive Menu
Running without arguments presents an interactive selector:
```bash
./examples/demo/run-demo.sh
```

### 2. Direct CLI Options
You can target specific demonstration workflows directly:

- **Single-Package Demo**:
  ```bash
  ./examples/demo/run-demo.sh --single
  ```
- **Multi-Package Monorepo Demo (6 packages)**:
  ```bash
  ./examples/demo/run-demo.sh --multi
  ```
- **Multi-Package Failure Cascade & Diagnostics**:
  ```bash
  ./examples/demo/run-demo.sh --failure
  ```
- **Visual Tour of all 5 Views**:
  ```bash
  ./examples/demo/run-demo.sh --tour
  ```
- **Automatic Colour & Font Fallback Showcase**:
  ```bash
  ./examples/demo/run-demo.sh --fallbacks
  ```
- **Run Full End-to-End Suite**:
  ```bash
  ./examples/demo/run-demo.sh --all
  ```

---

## Automatic Colour & Font Fallback Architecture (§11, §17, §19)

`buildr` guarantees that terminal build progress always renders in rich color and crisp glyphs without manual user configuration:

1. **4-Tier Colour Depth Model**:
   - **24-bit TrueColor (`\ESC[38;2;R;G;Bm`)**: Direct RGB for modern terminal emulators (Ghostty, WezTerm, iTerm2, Alacritty, VSCode).
   - **256-Colour Palette (`\ESC[38;5;Nm`)**: Perceptual Euclidean matching across the 216-color cube + 24-step grayscale ramp for default macOS `Terminal.app`, tmux, and screen.
   - **16-Colour High-Intensity ANSI (`\ESC[92m`, `\ESC[96m`, etc.)**: Vibrant semantic role fallbacks for Linux consoles and legacy VT100 terminals.
   - **Monochrome**: Strict honoring of `NO_COLOR` standard and `--theme=plain`.

2. **3-Tier Font Glyph Hierarchy**:
   - **Rich Unicode 15**: Fractional eighth-block resolution (` ▏▎▍▌▋▊▉█`) and geometric markers (`●`, `◐`, `◇`, `✖`, `⊘`, `◌`).
   - **Basic UTF-8**: Standard single-width blocks (`█`) and universal symbols (`✔`, `o`, `!`, `·`, `-`, `X`, `#`, `.`).
   - **Strict 7-bit ASCII**: Bracketed markers (`[O]`, `[>]`, `[!]`, `[ ]`, `[-]`, `[X]`, `[#]`, `[.]`) and `=` progress bars for non-UTF-8 locales (`LC_ALL=C`) or minimal terminals (`TERM=dumb`).
