# Pending Tasks & Roadmap for buildr

This document tracks implementation items, architectural enhancements, and benchmark criteria for **buildr** based on the [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/buildr-vision-v1.0.docx) (§1–§25) and the [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/haskell-engineering-standard.md).

---

## Consolidated remaining work (updated 2026-11-30)

Everything still open from the technical audit report, the earlier pending files and issues found while fixing them. Items closed on 2026-11-30 were removed (see CHANGELOG). **Owner** says who can close it.

### Windows (audit R-03 / R-04)

- [ ] **Run the Windows build.** The Named Pipe transport and every other Windows branch are written and type-check against Win32 stubs (`scripts/typecheck-windows.sh`, run in CI on Linux), but have never been compiled, linked or run on Windows. The CI `windows-latest` job is non-blocking. *Owner: you (push; read the Windows job).*
- [ ] **Job Object kill-on-close.** Cabal runs in a Win32 Job Object (`use_process_jobs`) and `terminateProcess` ends the job, but `JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE` is not set (needs `SetInformationJobObject` through FFI; not written because it cannot be tested here). *Owner: buildr, once Windows CI exists.*
- [ ] **Shim on Windows.** The ghc shim is a symlink; Windows only allows that with Developer Mode or admin rights, and cabal will look for `ghc.exe`. Needs a copy or hard link named `ghc.exe`. *Owner: buildr, once Windows CI exists.*

### Platforms and terminals

- [ ] **GHC 9.12.** In the CI matrix; never run (no disk space for a second GHC in the development sandbox). *Owner: you (push).*
- [ ] **macOS and CI.** Run `cabal test` and one real `buildr build` on a Mac; push to run CI on Linux x86_64 and macOS. *Owner: you.*
- [ ] **Real terminal matrix.** iTerm2, Terminal.app, Ghostty, tmux: live view, resize while building (these terminals re-wrap lines, which the emulated resize test does not cover), Ctrl+C. *Owner: you.*

### Release

- [ ] **Version and date in CHANGELOG** when you cut a release (the hardening work is under "Unreleased"). *Owner: you.*
- [ ] **Usability comparison with people** (report §9: time to find the blocker and the first actionable error, against the selected baselines). `docs/comparison.md` covers what each display shows, not how fast people use it. *Owner: you.*
