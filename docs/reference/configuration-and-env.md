# Reference: CLI Commands, Configuration & Environment Variables

## CLI Commands

| Command | Purpose |
|---|---|
| `buildr build [TARGETS] [OPTIONS]` | Compile with live rendering (`cabal buildr` invokes the same command). |
| `buildr watch [TARGETS]` | Continuous rebuilds on source change (`fsnotify` + polling fallback). |
| `buildr why MODULE [--unit UNIT]` | Inspect `-ddump-hi-diffs` rebuild cause (3-state honest reporting). |
| `buildr replay FILE.jsonl [OPTIONS]` | Replay a recorded Event Protocol v1 trace (`--view` incl. `lanes`, `--theme`, `--no-color`, `--speed`, `--paused`, `--final`, `--sarif`, `--chrome-trace`). |
| `buildr timeline FILE.jsonl [--width COLS] [--theme NAME\|FILE] [--no-color]` | Render a slot-by-time lane timeline from a recorded trace. |
| `buildr stats [DIR]` | Rolling-origin MAE/MAPE estimate quality, slowest and heaviest modules. |
| `buildr theme <list\|preview\|check\|use> ...` | Inspect, verify WCAG/CVD contrast, and select themes. |
| `buildr doctor` | Probe `ghc --info` capabilities, `cabal`, `buildr-ghc`, terminal VT support, and `hinsight` gate. |
| `buildr completions <bash\|zsh\|fish>` | Print standalone shell completion script. |

### `buildr build` options

- `--no-wait` (exit immediately after build completion, printing `Buildr.Text` instead of staying open in the drill-down view)
- `--view dashboard|graph|zen|compact|mosaic|plain|linear` *(deprecated during `0.2.x`; emits a deprecation warning)*
- `--errors friendly|classic`
- `--keep-going` / `-k` / `--no-keep-going`
- `--explain-holes` / `--no-explain-holes`
- `--json FILE|-` (use `-` for pure JSONL on `stdout`, human output routed to `stderr`)
- `--record FILE.jsonl` (per-run `WriteMode`, cannot duplicate `--json`)
- `--sarif FILE.sarif` (SARIF 2.1.0 diagnostics report)
- `--chrome-trace FILE.json` (Chrome Trace / Perfetto timeline)
- `--theme NAME|FILE` (custom theme; dark `"rasika"` is default; also `"rasika-light"`, `"plain"`, or a `.toml` theme file path)
- `--no-color` (switch to black and white / monochrome output; overrides `--theme`)
- `--summary` (always print the full summary block, even for no-op builds)
- `-- <CABAL_ARGS...>` (pass arguments verbatim to `cabal build`)

Cabal query flags passed directly through: `--dry-run`, `--numeric-version`, `--list-sources`, `--only-configure`, `--only-download`.

## `buildr.toml` Keys

Resolved with precedence: `CLI flags > project buildr.toml > ~/.config/buildr/config.toml > defaults`.

| Key | Section | Accepted Values | Default |
|---|---|---|---|
| `view` | `[build]` or top-level | `dashboard`, `graph`, `zen`, `compact` (alias for `zen`), `mosaic`, `plain`, `linear` | `"dashboard"` |
| `errors` | `[build]` or top-level | `friendly`, `classic` | `"friendly"` |
| `keep-going` | `[build]` or top-level | `true`, `false` | `true` |
| `explain-holes` | `[build]` or top-level | `true`, `false` | `true` |
| `theme` | `[build]` or top-level | `"rasika"` (dark default), `"rasika-light"`, `"plain"`, or a `.toml` theme file path | `"rasika"` |

Unknown keys in top-level or active sections fail closed.

## Environment Variables

| Variable | Effect |
|---|---|
| `BUILDR_SOCKET` | IPC endpoint passed from `buildr` to `buildr-ghc` (when unset, `buildr-ghc` runs `ghc` unmodified). |
| `BUILDR_ERROR_STYLE` | `friendly` or `classic` diagnostic layout inside `buildr-ghc`. |
| `BUILDR_WHY` | `1` enables `-ddump-hi-diffs` inside `buildr-ghc`. |
| `BUILDR_IPC_DEBUG` | When set on Windows, emits Named Pipe accept/drain/cancel counters to `stderr` on server close. |
| `BUILDR_GHC_PASSTHROUGH` | `1` forces `buildr-ghc` to run `ghc` unmodified (set automatically for older/unrecognized compilers). |
| `BUILDR_GHC_REASON` | Human-readable reason accompanying `BUILDR_GHC_PASSTHROUGH=1`. |
| `BUILDR_TEST_ROOT` | Override root directory for fixture resolution in `test-suite`. |
| `NO_COLOR` | Disables ANSI colour (takes precedence over `FORCE_COLOR` / `CLICOLOR_FORCE`). |
| `TERM=dumb` | Automatically disables ANSI colour unless `FORCE_COLOR` / `CLICOLOR_FORCE` is set. |
| `FORCE_COLOR` / `CLICOLOR_FORCE` | Enables colour output even when `stdout` is not a TTY (unless `NO_COLOR` is set). |
| `LC_ALL`, `LC_CTYPE`, `LANG` | Locale precedence (`LC_ALL > LC_CTYPE > LANG`) for UTF-8 vs pure 7-bit ASCII glyph tier. |
| `GITHUB_STEP_SUMMARY` | When set, `buildr build` appends a Markdown summary table to that path. |
| `XDG_CACHE_HOME` | Timing history (`history.json`) and previous-build summaries (`builds.json`). |
| `XDG_CONFIG_HOME` | User configuration (`buildr/config.toml`). |
| `XDG_RUNTIME_DIR` | Preferred parent for private POSIX IPC session directories (`0700`). |

## Exit Codes

| Code | Meaning |
|---|---|
| `0` | Success (`BuildCompleted ExitSuccess`, or healthy `buildr doctor`). |
| `1` | Build failure, infrastructure error, or `buildr doctor` blocker(s). |
| `2` | Invalid CLI / configuration / theme / shell option. |
| `130` | Cancelled by user (`SIGINT` / `SIGTERM`). |
| *passthrough* | When `cabal` returns another non-zero exit code, `buildr` forwards it directly. |

## Related Specifications

- [Event Protocol v1](../event-protocol-v1.md) & [`schema/event-protocol-v1.schema.json`](../../schema/event-protocol-v1.schema.json)
- [Visual Grammar v1](../visual-grammar-v1.md)
- [GHC & Cabal Support Policy](../ghc-support-policy.md)
