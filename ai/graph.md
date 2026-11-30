# buildr Architecture & Module Dependency Graph

Structural map of the **buildr** repository for AI agents and human contributors: module layers, the event pipeline, IPC, and the dependency rules of the [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/haskell-engineering-standard.md). Regenerated on 2026-11-30 from the actual `import` lines of every module (not from intent).

---

## 1. High-Level Pipeline

```mermaid
flowchart TD
    subgraph Producers["Producers (separate processes)"]
        Wrapper["buildr-ghc\n(reads GHC stdout/stderr: Compiling lines,\n-ddump-timings, JSON diagnostics)"]
        Cabal["cabal build stdout\n(unit lifecycle lines)"]
        ExtProducer["buildr-clang\n(non-Haskell prototype)"]
    end

    subgraph Shell["IO shell (application)"]
        CliTop["Buildr.Cli\n(command dispatch, doctor, why, stats, theme, replay)"]
        Args["Buildr.Cli.Args\n(pure argument model)"]
        Build["Buildr.Cli.Build\n(build orchestration, PlanGate, trace writer)"]
        Tui["Buildr.Cli.Tui\n(LiveConsole, event-driven render loop, keys)"]
        CliReplay["Buildr.Cli.Replay\n(timed replay loop)"]
        Toolchain["Buildr.Cli.Toolchain\n(companion binaries, real ghc/cabal versions)"]
        Watch["Buildr.Cli.Watch\n(source scanning)"]
    end

    subgraph Adapters["Boundary adapters"]
        IPC["Buildr.Ipc\n(bounded framing, per-connection seq;\nUnix socket / Named Pipe*)"]
        Signal["Buildr.Signal\n(process group, terminal restore)"]
        Terminal["Buildr.Terminal\n(size, caps, cell width, paintFrame)"]
        Config["Buildr.Config\n(buildr.toml)"]
        Plan["Buildr.Plan\n(plan.json)"]
        Graph["Buildr.Graph\n(import scan, Kahn sort)"]
        History["Buildr.History\n(timing history, pruning)"]
        Hinsight["Buildr.Hinsight\n(typed-hole explanations)"]
    end

    subgraph Core["Pure core"]
        Event["Buildr.Event\n(Event Protocol v1, spec-conformant codecs,\nUnitId/PackageName/ModuleName)"]
        Model["Buildr.Model\n(strict fold, BuildLifecycle, tiered unit resolution)"]
        Replay["Buildr.Replay\n(playback state machine)"]
        Estimate["Buildr.Estimate\n(time left from history)"]
        Compare["Buildr.Compare\n(previous-build comparison)"]
        Grammar["Buildr.Grammar"]
        Theme["Buildr.Theme"]
        Error["Buildr.Error"]
    end

    subgraph Presentation["Presentation (pure renderers)"]
        View["Buildr.View\n(graph/zen/mosaic/plain/linear, summary,\ndiagnostic digest, critical path O(V+E))"]
        Editor["Buildr.Editor\n(LSP 3.17)"]
    end

    Wrapper -- "JSONL, one connection,\nseq 1,2,3…" --> IPC
    ExtProducer -- "JSONL" --> IPC
    Cabal --> Build
    IPC -- "Event" --> Build
    Build -- "held until plan.json (PlanGate)" --> Model
    Plan --> Build
    Graph --> Build
    History --> Build
    Build -- "trace / --json: seq 1..N, t since start" --> TraceFile[("trace.jsonl")]
    Model --> View
    Estimate --> Tui
    View --> Tui
    Tui -- "paintFrame ≤ 20 fps" --> TTY[("terminal")]
    TraceFile --> CliReplay
    Replay --> CliReplay
    Compare --> Build
    Model --> Editor
```

\* The Named Pipe transport is written and type-checks against Win32 stubs (`scripts/typecheck-windows.sh`); it has never been compiled or run on Windows.

---

## 2. Modules

"IO" means the module has functions in `IO`; "pure" modules have none. Dependencies are the `Buildr.*` modules it imports.

| Module | Layer | Responsibility | IO? | Imports (`Buildr.*`) |
|---|---|---|---|---|
| [`Buildr.Event`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Event.hs) | Core | Event Protocol v1 envelope and payloads, wire format per `docs/event-protocol-v1.md` (old field names still decoded), identifier newtypes, GHC stdout/diagnostic recognisers, dump-line joiner | pure | — |
| [`Buildr.Error`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Error.hs) | Core | Closed error sum types | pure | — |
| [`Buildr.Grammar`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Grammar.hs) | Core | Visual Grammar v1 states, glyph sets, bars | pure | — |
| [`Buildr.Theme`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Theme.hs) | Core | Palette, colour-depth downgrade, contrast checks | pure | — |
| [`Buildr.Model`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Model.hs) | Core | Strict event fold, `BuildLifecycle`, exact tiered unit resolution (`bmUnresolved`), failed-module settlement, recent finishes, last phase | pure | Event |
| [`Buildr.Replay`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Replay.hs) | Core | Replay state machine: due times, pause, step, seek, speed | pure | Event, Model |
| [`Buildr.Estimate`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Estimate.hs) | Core | Remaining compile work from history, with coverage; "unknown" without history | pure | Event, Model |
| [`Buildr.Compare`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Compare.hs) | Core + small IO edge | Build summaries and previous-build comparison; load/save of `builds.json` | IO (persistence only) | Event, Model |
| [`Buildr.View`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/View.hs) | Presentation | All views, height-budgeted graph view, bottleneck line, summary, one-line no-op result, diagnostic digest, linear-time critical path; ASCII output under the ASCII glyph set | pure | Caps, Event, Grammar, Model, Theme, Width |
| [`Buildr.Editor`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Editor.hs) | Presentation | LSP 3.17 diagnostics and progress | pure | Event |
| [`Buildr.Width`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Width.hs) | Core | `charCellWidth`, `visibleWidth`, `truncateToCols`, `paintFrame` | pure | — |
| [`Buildr.Caps`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Caps.hs) | Core | `TerminalCaps`, `TerminalDimensions`, bar width, view-mode choice, capability detection from an environment list, OSC 8 / undercurl / OSC 9;4 / diagnostic formatting | pure | Event, Grammar, Theme, Width |
| [`Buildr.Terminal`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Terminal.hs) | Adapter | Real terminal size (0×0 → 80×24), capability detection from the real environment, locale-safe output (`configureLocaleSafeIO`), tolerant input; re-exports `Caps` and `Width` | IO | Caps, Width |
| [`Buildr.Utf8`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Utf8.hs) | Adapter | Locale-independent UTF-8 file reads/writes | IO | — |
| [`Buildr.Ipc`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Ipc.hs) | Adapter | Pure bounded framing (`feedIpcBuffer`), per-connection seq check, stats; transports: Unix socket in private session dir, Windows Named Pipe*; one thread per connection | IO | Error, Event |
| [`Buildr.Signal`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Signal.hs) | Adapter | Process-group signals, terminal restore, cancellation | IO | Event, Model, View |
| [`Buildr.Plan`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Plan.hs) | Adapter | `plan.json` (incl. `components` depends), interface diffs | IO | Error, Event |
| [`Buildr.Graph`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Graph.hs) | Adapter | Module graph from import declarations, Kahn sort | IO | Event |
| [`Buildr.History`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/History.hs) | Adapter | Timing history (10 samples/key), medians, pruning and 50,000-key cap | IO | — |
| [`Buildr.Config`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Config.hs) | Adapter | `buildr.toml` resolution and precedence | IO | Error, Event, View |
| [`Buildr.Hinsight`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Hinsight.hs) | Adapter | hinsight gate, typed-hole fits | IO | Event |
| [`Buildr.Cli`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli.hs) | Application | Command dispatch, doctor, replay, why, stats, theme; re-exports the `Cli.*` API | IO | Cli.*, Config, Error, Event, Hinsight, History, Ipc, Model, Plan, Terminal, Theme, View |
| [`Buildr.Cli.Args`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli/Args.hs) | Application | Option types, `partitionCliArgs`, help/version | pure | Event, Grammar |
| [`Buildr.Cli.Build`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli/Build.hs) | Application | `runBuild`: session dir, stable shim, cabal child, `PlanGate`, trace writer (seq/t), stderr above frame, summary, comparison, history | IO | Cli.Args, Cli.Toolchain, Cli.Tui, Cli.Watch, Compare, Error, Event, Grammar, Graph, Hinsight, History, Ipc, Model, Plan, Signal, Terminal, Theme, View |
| [`Buildr.Cli.Tui`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli/Tui.hs) | Application | `LiveConsole` (print-above, clear, notify), event-driven render loop (≤ 20 fps, 250 ms idle refresh), keys | IO | Cli.Toolchain, Estimate, Event, Grammar, Hinsight, Model, Terminal, Theme, View |
| [`Buildr.Cli.Replay`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli/Replay.hs) | Application | Timed replay loop | IO | Cli.Tui, Event, Grammar, Replay, Signal, Terminal, Theme, View |
| [`Buildr.Cli.Toolchain`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli/Toolchain.hs) | Application | Companion binaries, real ghc/cabal versions, optimisation level | IO | — |
| [`Buildr.Cli.Watch`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli/Watch.hs) | Application | Watch-mode source scanning | IO | — |
| [`Buildr.Benchmark`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Benchmark.hs) | Verification | B1/B2/B4/B8 in-process benchmarks (forced work) | IO | Event, Ipc, Model, Terminal, View |
| [`Buildr.Core`](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Core.hs) | Facade | Re-exports the public modules | — | all |

Executables: `buildr` and `cabal-buildr` (`app/`), `buildr-ghc` (`wrapper/`). Tests: `test/Spec.hs` (original suite), `test/Audit.hs` (audit regressions).

---

## 3. Build-time Data Flow

```mermaid
sequenceDiagram
    autonumber
    participant U as User
    participant B as Buildr.Cli.Build
    participant C as cabal build
    participant W as buildr-ghc
    participant G as GHC
    participant M as Buildr.Model
    participant T as Buildr.Cli.Tui
    U->>B: buildr build [targets]
    B->>B: private session dir, stable shim ghc → buildr-ghc
    B->>B: plan.json current? load it : close PlanGate
    B->>C: cabal build -w shim (stderr piped when live)
    C-->>B: plan.json written → PlanReady + GraphKnown, held events released
    loop each GHC invocation
        C->>W: ghc --make …
        W->>G: same args + -fdiagnostics-as-json -ddump-timings
        G-->>W: [k of n] Compiling M / Phase [M]: alloc= time= / JSON diagnostics
        W->>B: one connection: ModuleStarted, ModulePhase, ModuleFinished, Diagnostic (seq 1,2,3…)
    end
    B->>M: applyEvent (strict), trace writer stamps seq/t
    M-->>T: notify → frame within ≤ 50 ms
    T-->>U: paintFrame in place; stderr printed above
    C-->>B: exit code → BuildDone
    B-->>U: erase frame, summary + digest + comparison
```

---

## 4. Dependency Rules (as enforced today)

1. **Core purity.** `Event`, `Error`, `Grammar`, `Theme`, `Model`, `Replay`, `Estimate`, `View`, `Editor`, `Caps` and `Width` contain no `IO`. `Compare` is pure except its two persistence functions.
2. **No exceptions.** `View` takes width and capability functions from the pure `Buildr.Width` and `Buildr.Caps`, never from `Buildr.Terminal`. The architecture test in `test/Audit.hs` fails if any pure module imports an IO adapter or gains an `IO` signature.
3. **Errors.** Failure constructors live in `Buildr.Error`; no `undefined`/`error` in production code.
4. **Protocol.** The encoder follows `docs/event-protocol-v1.md`; every JSON example in it is decoded and re-encoded by `test/Audit.hs`.
5. **Windows.** Every `#if defined(mingw32_HOST_OS)` branch must pass `scripts/typecheck-windows.sh` (run in CI on Linux).
