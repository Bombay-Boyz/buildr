# Non-Haskell Prototype Compiler Producer: buildr-clang

This example demonstrates that the **buildr Event Protocol v1** is a language-agnostic specification, fulfilling the exit criteria of Phase 3 of the [Vision Document](../../ai/vision-document.md) (§23).

## How it works

1. `buildr-clang FILE.c …` compiles each file with a real compiler: `$CC`, default `clang` (any compiler with clang/gcc-style messages works, e.g. `CC=gcc`).
2. It emits Event Protocol v1 JSON Lines following [docs/event-protocol-v1.md](../../docs/event-protocol-v1.md): `BuildStarted` (with the compiler's real `--version`), `PlanReady`, `ModuleStarted`, `Diagnostic` (file, line, column and `-W` flag as the compiler printed them), `ModuleFinished` or `UnitFailed`, `BuildDone` with real counts.
3. It reports only what it observes: module times come from the event timestamps, no allocation figures are claimed (C compilers give none), and a missing compiler or a failed compile is reported as a failure, never as a success.
4. If `BUILDR_SOCKET` is set, events go to `buildr`'s live view; otherwise to stdout, so they can be saved and replayed.

## Running the demonstration

```bash
cd examples/clang-producer
python3 buildr-clang main.c > c-build.jsonl          # or: CC=gcc python3 buildr-clang main.c
buildr replay c-build.jsonl --view=graph
```

Tested 2026-11-30 with gcc 11.4 (clang was not installed in the test environment); the test suite runs it with whichever of clang, gcc or cc is installed.
