# How-To: Record, Replay, and Share Build Traces

## Record a trace

```bash
buildr build --record trace.jsonl
```

Each invocation truncates and opens the target path in `WriteMode` so `seq` starts cleanly at `1`. Passing identical paths to `--record` and `--json` is rejected.

## Interactive replay

```bash
buildr replay trace.jsonl
buildr replay trace.jsonl --speed 2 --paused --view graph
```

Interactive keys:
- `space` — pause / resume
- `n` / `p` — step forward / backward
- `+` / `-` — adjust playback speed
- `g` / `G` — jump to start / end
- `q` — quit

## Non-interactive replay & timelines

```bash
buildr replay trace.jsonl --final
buildr timeline trace.jsonl --width 100
buildr replay trace.jsonl --final --sarif build.sarif --chrome-trace perfetto.json
```

Open `perfetto.json` in [ui.perfetto.dev](https://ui.perfetto.dev) or `chrome://tracing` to inspect unit, module, phase, and diagnostic timing spans.

## Stream live JSONL

```bash
buildr build --json - > live.jsonl
```

When `--json -` is active, live TUI rendering is disabled and all human-facing messages route to `stderr` so `stdout` stays pure Event Protocol v1 JSON Lines.
