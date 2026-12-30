# Tutorial 1: Your First Build in Five Minutes

This walkthrough takes you from installation to your first live `buildr` build, trace replay, and slot timeline.

## Prerequisites

- **GHC 9.10+** (tested on `9.10.1`, `9.10.3`, `9.12.2`, `9.14.1`, `9.14.2`; see [GHC & Cabal Support Policy](../ghc-support-policy.md))
- **cabal-install 3.12–3.16**

## 1. Install the three binaries

```bash
git clone https://github.com/Bombay-Boyz/buildr.git && cd buildr
cabal install exe:buildr exe:buildr-ghc exe:cabal-buildr --overwrite-policy=always
```

Verify that all three executables (`buildr`, `buildr-ghc`, `cabal-buildr`) are on your `PATH`:

```bash
buildr doctor
```

`buildr doctor` probes `ghc --info`, reports detected compiler capabilities (`json-diagnostics`, `timings`, `jobserver-v2`), checks `cabal-install` and `buildr-ghc`, verifies terminal colour/VT capabilities, and checks the optional `hinsight` gate.

## 2. Run a build with live rendering

From any Haskell Cabal project:

```bash
buildr build
```

The unified interactive `brick`/`vty` drill-down view stays open after completion so you can inspect errors and timings (press `q` to quit, or pass `--no-wait` to exit immediately printing `Buildr.Text`).

Or through Cabal external command discovery:

```bash
cabal buildr
```

Plain `cabal build` is completely untouched — `buildr` only passes `-w <shim>` to the `cabal` process it spawns itself.

## 3. Record and replay a build

Save the structured Event Protocol v1 stream while building:

```bash
buildr build --record trace.jsonl
```

Replay it later at real timing (with pause `space`, step `n`/`p`, speed `+`/`-`, jump `g`/`G`, quit `q`):

```bash
buildr replay trace.jsonl
```

Print only the final frame non-interactively:

```bash
buildr replay trace.jsonl --final
```

## 4. Inspect parallelism with `buildr timeline`

Render a slot-by-time lane view directly from any recorded trace:

```bash
buildr timeline trace.jsonl --width 80
```

```text
buildr timeline (slots over time):
 slot 1                           ===         ==        ###        ==        =
 slot 2                                       ==
         0s                                                                3.4s
         # critical path   = compiling
```

## 5. Run a no-op build

Run `buildr build` a second time with no edits:

```text
buildr: up to date · 40 modules · 37ms
```

Pass `--summary` whenever you want the full summary block even on a no-op build.

## Next steps

- [Reading the Dashboard](reading-the-dashboard.md)
- [Using buildr in CI](ci-integration.md)
- [Choosing Views and Themes](../how-to/views-and-themes.md)
