# Pending Tasks & Roadmap for buildr

This document tracks implementation items, architectural enhancements, and benchmark criteria for **buildr** based on the [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/buildr-vision-v1.0.docx) (§1–§25) and the [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/haskell-engineering-standard.md).

---

## 5. Automated Benchmark & Verification Suite (§5, §21)

- [ ] **B2: Build Overhead**:
  - Automated comparison verifying that `buildr` introduces `< 2%` wall-clock overhead compared to an identical bare `cabal build` invocation across small, medium, and 500+ module projects.
  - *Status (2026-11-30, `scripts/bench-overhead.sh`)*: not met. 40-module project: no-op +0.018 s, one-module edit +0.037 s (12%), clean +0.16–0.28 s (3–6%). The remaining cost is mostly GHC's own `-ddump-timings` (~6% of compile time) and wrapper start-up per GHC invocation.

---

## 6. Phase 3 Standard Roadmap (§7, §23)

- [ ] **Native Windows Support**:
  - Cross-platform IPC transport abstraction supporting Windows Named Pipes (`\\.\pipe\buildr-...`) alongside Unix domain sockets. *Not implemented: IPC is Unix-socket only; `detectIpcTransport` only classifies a path.*
  - Windows Job Object process tree termination. *Partial: Cabal is spawned with `use_process_jobs = True`; never run on Windows, kill-on-close not set.*
  - Windows Console API virtual terminal sequence initialization (`enableVirtualTerminalProcessing`). *Present in code, never run on Windows.*
  - Windows (`windows-latest`) in GitHub Actions CI. *Job exists but is non-blocking (`continue-on-error`), and CI has never run because nothing has been pushed.*

---

## 10. Event Protocol conformance (docs/event-protocol-v1.md)

- [ ] **Encoder output does not match the published spec**:
  - The spec (§3.8 `Diagnostic`) names fields `severity`, `code`, `span` (`file`, `startLine`, …), `message`, `hints`, `flag`; buildr writes `diagSeverity`, `diagCode`, `diagSpan` (`spanFile`, `spanStartLine`, …), `diagMessage`, `diagHints`, `diagFlag`. `BuildDone` outcome: spec `"BuildSuccess"`, buildr writes `"success"`.
  - Since 2026-11-30 the decoder accepts both spellings, so every existing trace still loads. Decide which form is canonical, then either change the encoder (and bump nothing, since both decode) or update the spec. Other event kinds have not been checked field by field against the spec.
