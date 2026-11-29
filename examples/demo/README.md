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
│   ├── events/               # Event Protocol v1 recorded traces
│   └── src/                  # Library & executable sources
└── multi/                    # Option B: Multi-Package Monorepo Workspace
    ├── cabal.project         # Multi-package project workspace (6 packages)
    ├── buildr.toml           # Workspace configuration overrides
    ├── events/
    │   ├── multi-clean.jsonl # 6 packages, 12 modules, dynamic slots, full DAG
    │   └── multi-failure.jsonl # Foundational failure cascading to 5 blocked packages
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
- **Run Full End-to-End Suite**:
  ```bash
  ./examples/demo/run-demo.sh --all
  ```
