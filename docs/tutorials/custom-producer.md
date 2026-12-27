# Tutorial 4: Writing a Non-Haskell Producer

The [Event Protocol v1](../event-protocol-v1.md) wire format is independent of GHC and Haskell. Any compiler wrapper or build system can emit newline-delimited JSON objects validated against [`schema/event-protocol-v1.schema.json`](../../schema/event-protocol-v1.schema.json).

## Reference example: `buildr-clang`

[`examples/clang-producer/buildr-clang`](../../examples/clang-producer/buildr-clang) wraps `clang` or `gcc` (`$CC`) in ~110 lines of Python:

1. **Envelope fields on every line:** `v: 1`, strictly increasing `seq` (`1, 2, 3, ...`), monotonic `t` in nanoseconds since start, `src`, `valueKind` (`"observed"`, `"reported"`, `"derived"`, `"estimate"`), and `kind`.
2. **Lifecycle events emitted:**
   - `BuildStarted` (with real compiler `--version`)
   - `PlanReady` (listing units/files to compile)
   - `ModuleStarted` → `Diagnostic` (parsed file, line, column, `-W` flag) → `ModuleFinished` or `UnitFailed`
   - `BuildDone` (real exit outcome, counts, `wallNs`)
3. **Transport rule:** Write to `$BUILDR_SOCKET` when set (for live rendering), or to `stdout` when unset (for recording and replay).
4. **Honesty rule:** Never invent metrics a compiler does not report (for example, `buildr-clang` emits no allocation counts).

## Run the example

```bash
cd examples/clang-producer
python3 buildr-clang main.c > c-build.jsonl       # or: CC=gcc python3 buildr-clang main.c
buildr replay c-build.jsonl --view dashboard --final
buildr timeline c-build.jsonl --width 72
```

## Validate your producer's output

```bash
python3 scripts/validate-schema.py
buildr replay c-build.jsonl --final
```

`buildr replay` runs the shared strict protocol validator and reports version, sequence, timestamp, or schema anomalies directly on `stderr`.
