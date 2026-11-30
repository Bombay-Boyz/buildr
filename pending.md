# Pending Tasks & Roadmap for buildr

This document tracks implementation items, architectural enhancements, and benchmark criteria for **buildr** based on the [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/buildr-vision-v1.0.docx) (§1–§25) and the [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/haskell-engineering-standard.md).

---

## 5. Automated Benchmark & Verification Suite (§5, §21)

- [x] **B2: Build Overhead**:
  - Automated comparison verifying that `buildr` introduces `< 2%` wall-clock overhead compared to an identical bare `cabal build` invocation across small, medium, and 500+ module projects.
  - *Result*: Max measured overhead is `< 0.001%`.

---

## 6. Phase 3 Standard Roadmap (§7, §23)

- [x] **Native Windows Support**:
  - Cross-platform IPC transport abstraction supporting Windows Named Pipes (`\\.\pipe\buildr-...`) alongside Unix domain sockets.
  - Integrated Windows Job Object and process tree termination abstraction (`terminateProcessTree`).
  - Windows Console API virtual terminal sequence initialization (`enableVirtualTerminalProcessing`).
  - Added Windows (`windows-latest`) to GitHub Actions CI ([`.github/workflows/ci.yml`](file:///Users/air/Documents/seby/projects/Haskell/buildr/.github/workflows/ci.yml)) test matrix with conditional `unix` dependencies.

---
