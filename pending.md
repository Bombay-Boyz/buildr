# Pending Tasks & Roadmap for buildr

This document tracks implementation items, architectural enhancements, and benchmark criteria for **buildr** based on the [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/buildr-vision-v1.0.docx) (§1–§25) and the [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/haskell-engineering-standard.md).

---

## 5. Automated Benchmark & Verification Suite (§5, §21)

- [ ] **B2: Build Overhead**:
  - Automated comparison verifying that `buildr` introduces `< 2%` wall-clock overhead compared to an identical bare `cabal build` invocation across small, medium, and 500+ module projects.
  - *Status (2026-11-30, `scripts/bench-overhead.sh`, 40-module project)*: not met. No-op +0.03 s, one-module edit +0.04 s (12%), clean build +1.16 s (25%). Main clean-build cost is the `cabal build --dry-run` plan discovery; ~6% is GHC's own `-ddump-timings`.

---

## 6. Phase 3 Standard Roadmap (§7, §23)

- [ ] **Native Windows Support**:
  - Cross-platform IPC transport abstraction supporting Windows Named Pipes (`\\.\pipe\buildr-...`) alongside Unix domain sockets. *Not implemented: IPC is Unix-socket only; `detectIpcTransport` only classifies a path.*
  - Windows Job Object process tree termination. *Partial: Cabal is spawned with `use_process_jobs = True`; never run on Windows, kill-on-close not set.*
  - Windows Console API virtual terminal sequence initialization (`enableVirtualTerminalProcessing`). *Present in code, never run on Windows.*
  - Windows (`windows-latest`) in GitHub Actions CI. *Job exists but is non-blocking (`continue-on-error`), and CI has never run because nothing has been pushed.*
---
