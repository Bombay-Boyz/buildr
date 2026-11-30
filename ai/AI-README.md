# AI-README: Mandatory Instructions & Protocols for AI Agents

**Status: Binding on all AI agents, assistants, and automated systems editing this repository.**

This document defines the strict operational rules, architectural constraints, and post-commit update protocols that every AI assistant **must** follow when reading, modifying, or extending the **buildr** codebase.

---

## 1. Governance & Core Documents

Before proposing, generating, or committing any code, you **must** read and adhere to the governing documents located in the [`ai/`](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai) directory:

1. **[Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/haskell-engineering-standard.md)**:
   * **Constitutional authority**. All code must satisfy Part 0 (Design Principles), Part 1 (Language Principles), Part 2 (Architecture), and Part 5 (Verification).
   * **Zero partiality**: Never use `head`, `tail`, `fromJust`, `(!!)`, `error`, `undefined`, or non-exhaustive pattern matches.
   * **Compiler flags**: Mandatory `-Wall -Wcompat -Werror -Wincomplete-uni-patterns -Wincomplete-record-updates -Wmissing-export-lists -Wunused-imports -Wunused-top-binds -Wunused-local-binds -Wunused-matches -Wredundant-constraints -Wpartial-fields -Widentities`.
2. **[Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/vision-document.md)**:
   * The canonical specification (§1 through §25).
   * Objective (§1) is immutable: *compilation rendering better than Rust's*.
3. **[Module Dependency & Architecture Graph](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/graph.md)**:
   * The structural map of all modules, data flows, and IPC connections.
4. **[Pending Tasks & Roadmap Matrix](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/pending.md)**:
   * The single list of **open** work, with an owner per item. Completed work is not kept there; it is recorded in [`CHANGELOG.md`](file:///Users/air/Documents/seby/projects/Haskell/buildr/CHANGELOG.md).
5. **[Event Protocol v1](file:///Users/air/Documents/seby/projects/Haskell/buildr/docs/event-protocol-v1.md)**:
   * **Canonical wire format.** The encoder must write exactly the field names in this spec; every JSON example in it is a test (`test/Audit.hs`). Change the spec and the code together.
6. **[Intended Visual Mockups](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/images)**:
   * Canonical rendering output references (`00-visual-grammar.png` through `08-linear-accessible.png`).

---

## 2. Mandatory Post-Commit / Post-Edit Update Protocol

Whenever you perform an edit or prepare a commit in this repository, you **MUST** execute the following update sequence without fail:

### Step 1: Run Full Verification Suite
```bash
cabal test
```
* **Exit code must be 0**.
* **Zero compiler warnings**. All warnings are treated as fatal errors (`-Werror`).
* All QuickCheck properties, boundary invariants, IPC tests, golden replay tests, audit regressions (`test/Audit.hs`) and benchmark criteria (**B1, B2, B4, B8**) must pass.
* If you touched any `#if defined(mingw32_HOST_OS)` branch or its imports: `scripts/typecheck-windows.sh src/Buildr/Core.hs wrapper/Main.hs app/Main.hs app/CabalMain.hs` must pass.
* If you touched the build path, wrapper, IPC or live view: run one real `buildr build` on a project, and `scripts/bench-overhead.sh <project>` (it exits 1 when over budget: no-op +0.05 s, edit +0.10 s, clean +8 %).

### Step 2: Synchronize Pending List Documents
* Pending files list **only work that is still open**. When an item is done and verified, **remove it** and record it in `CHANGELOG.md` under "Unreleased". Do not leave `[x]` items behind.
* Never mark something done that was not verified. If code exists but is untested (e.g. Windows), the item stays open and says exactly what is missing.
* If a new sub-task, defect or requirement was found, add it with an owner (*buildr* = doable in code, *you* = needs the maintainer's machine, a push or a decision).
* Root and `ai/` copies of `pending.md`, `Visual_improvements_pending.md`, `colour_work_pending.md`, `AI-README.md` and `haskell-engineering-standard.md` must be **byte-identical** (`cmp` them).

### Step 3: Update Vision Document Status Matrix
* Check [`ai/vision-document.md`](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/vision-document.md).
* If you modified or implemented functionality relating to any section (§1 to §25), update the status table in **§0**, the benchmark table in **§4** and the roadmap checklist in **§7** with exact module references.
* **COMPLETED** means implemented *and* verified. Measured values in §4 must come from an actual run (say where), never from expectation.

### Step 4: Update the Architectural Graph
* Check [`ai/graph.md`](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/graph.md).
* If you added a new module, renamed a module, altered imports, or modified the IPC/event data flow, update the Mermaid diagram and the module table in `ai/graph.md`.

---

## 3. Haskell Architecture & Implementation Rules

When authoring Haskell code in this codebase:

1. **Hexagonal Dependency Direction**:
   * Pure Core modules (`Buildr.Model`, `Buildr.Event`, `Buildr.Grammar`, `Buildr.Theme`, `Buildr.Editor`) must **never** import IO boundary adapters (`Buildr.Ipc`, `Buildr.Signal`, `Buildr.Terminal`, `Buildr.Config`, `Buildr.Cli`).
   * Core modules must remain 100% pure, total, and deterministic.
2. **Closed Error Taxonomy**:
   * All failure modes are declared in [`Buildr.Error`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Error.hs) as layered, documented sum types.
   * Never introduce string-based errors, catch-all wildcards (`_ -> error ...`), or uninformative messages.
3. **Property-Based Verification**:
   * Any new pure function or state transformation must ship with a QuickCheck property test in [`test/Spec.hs`](file:///Users/air/Documents/seby/projects/Haskell/buildr/test/Spec.hs).
4. **Platform Portability**:
   * When dealing with system resources (IPC, signals, console), use CPP (`#if defined(mingw32_HOST_OS)`) to guarantee portability across Linux, macOS, and Windows.
   * On Windows, the IPC transport is a Named Pipe (`\\.\pipe\buildr-<session>`) and cabal runs in a Job Object (`use_process_jobs`). These are **unverified on Windows**; do not describe them as working until a Windows CI run shows it.
5. **Honesty of every displayed number**:
   * Every value buildr shows or records must come from GHC, cabal, the clock or the build history, and estimates must say so. No placeholder values (the 2026-11 audit removed a fake `Unknown` module, a hard-coded 100 ms / 1024 B history entry, 1000 ms critical-path guesses and a "100%" doctor line).
   * No performance or platform claim in any document without a script or test that reproduces it.

---

## 4. Verification Checklist for AI Turns

Before replying to the user or finalizing changes, confirm each item:

- [ ] Does `cabal test` pass cleanly with zero warnings?
- [ ] Are all functions total with no partial record fields or non-exhaustive matches?
- [ ] Has [`pending.md`](file:///Users/air/Documents/seby/projects/Haskell/buildr/pending.md) been updated?
- [ ] Has [`ai/pending.md`](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/pending.md) been updated?
- [ ] Has [`ai/vision-document.md`](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/vision-document.md) been updated?
- [ ] Has [`ai/graph.md`](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/graph.md) been updated if architecture changed (module table generated from real imports)?
- [ ] Are root and `ai/` copies of the shared documents identical?
- [ ] Does every number you wrote in a document come from a run you can point to?
- [ ] Are all references using clickable `file:///` markdown links?
