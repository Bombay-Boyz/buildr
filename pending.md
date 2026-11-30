# Pending Tasks & Roadmap for buildr

This document tracks implementation items, architectural enhancements, and benchmark criteria for **buildr** based on the [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/buildr-vision-v1.0.docx) (§1–§25) and the [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/haskell-engineering-standard.md).

---

## Consolidated remaining work (2026-11-30)

Single list of everything still open, from the technical audit report, the earlier pending files and issues found while fixing them. **Owner** says who can close it: *buildr* (doable in code here) or *you* (needs your machine, a push, or a release decision).

### A. Decisions taken, to implement

- [ ] **A1. Event protocol: the spec is canonical.** Encoder must write the field names of docs/event-protocol-v1.md (Diagnostic: `severity`, `code`, `span{file,startLine,…}`, `message`, `hints`, `flag`; BuildDone outcome `BuildSuccess`…). Check every event kind field by field. Decoder keeps accepting the old names. *Owner: buildr.*
- [ ] **A2. B2 build overhead: restate as a measured budget.** Keep `-ddump-timings` (source of all phase data); replace "< 2%" with an absolute budget backed by `scripts/bench-overhead.sh`. *Owner: buildr.*
- [ ] **A3. Windows Named Pipe transport** (audit R-03), written without a Windows machine; unverified until Windows CI runs. Also set Job Object kill-on-close (R-04). *Owner: buildr (code), you (run Windows CI).*

### B. Improvements over the alternatives (report §6)

- [ ] **B1. Remaining-time estimate** from timing history, labelled with its sample size; "unknown" when there is no history.
- [ ] **B2. Diagnostic grouping:** cascading errors grouped under their root cause, first actionable error first, raw GHC output kept.
- [ ] **B3. Compact one-line mode** for small panes.
- [ ] **B4. Comparison harness** against Cargo-style and Rich-style output on identical workloads (report §9), with raw results.
- [ ] **B5. Terminal backend spike** (audit Stage 3): Brick/Vty vs custom virtual screen vs current renderer, scored on the same fixtures.

### C. Measurements the audit requires (report §9)

- [ ] **C1. End-to-end latency:** GHC event → frame on screen, p50/p95/p99, through a pseudo-terminal.
- [ ] **C2. Resize mid-build** (SIGWINCH) through a pseudo-terminal: no corruption, frame refits.
- [ ] **C3. Memory on a long build:** bounded residency over a large/long event stream through the real pipeline.
- [ ] **C4. GHC version matrix:** at least one more GHC (9.12) besides 9.10.1. *Owner: buildr if disk allows.*
- [ ] **C5. Real terminal matrix:** iTerm2, Terminal.app, Ghostty, tmux. *Owner: you.*
- [ ] **C6. Run on macOS** (`cabal test` + one real build) and **run CI** (needs a push). *Owner: you.*

### D. Release and adoption (audit Stage 5)

- [ ] **D1. Install / uninstall instructions** and troubleshooting.
- [ ] **D2. Issue templates** asking for buildr/GHC/cabal version, OS, terminal, view, and a recorded trace.
- [ ] **D3. Compatibility matrix** in the README (what is tested, what is not).
- [ ] **D4. Release date / version in CHANGELOG** when you cut a release. *Owner: you.*

### E. Small defects found

- [ ] **E1.** Live "compiling (…)" shows the first two phase names alphabetically, not the phase GHC is in.
- [ ] **E2.** Graph header "Units: N" counts dependencies like `base`; should separate local units from dependencies.
- [ ] **E3.** Timing history file: check it is capped and cannot grow without bound.
