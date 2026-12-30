# How-To: Choose Views, Themes, and Colour Fallbacks

## Unified interactive view & legacy `--view` modes

By default, `buildr build` launches the unified `brick`/`vty` drill-down view (Levels 0–4: `Build → Unit → Module → Phase/Diagnostic → Source`), staying open after completion until `q`. Pass `--no-wait` to exit immediately printing `Buildr.Text`.

Legacy `--view` modes remain accepted with a deprecation warning during `0.2.x`:

```bash
buildr build --view dashboard   # Package -> Component -> Module hierarchy + analytics
buildr build --view graph       # active frontier modules with progress bars and bottleneck line
buildr build --view zen         # single-line summary (alias: compact)
buildr build --view mosaic      # dense multi-column module grid
buildr build --view plain       # append-only stream with CI annotations
buildr build --view linear      # screen-reader sequential stream, zero redraws
```

Unknown view names are rejected immediately with the list of accepted values.

## Configure `buildr.toml`

Precedence (highest first): `CLI flags > project buildr.toml > ~/.config/buildr/config.toml > defaults`.

```toml
[build]
view = "dashboard"
errors = "friendly"     # friendly | classic
keep-going = true
explain-holes = true
theme = "rasika"        # custom theme: default dark ("rasika") | "rasika-light" | "plain" | path to .toml
```

Unknown keys in top-level or active sections fail closed with an explicit error.

## Themes, black-and-white mode & contrast verification

`buildr` ships a self-contained custom theme, with the **dark theme** enabled by default (a light variant `rasika-light` and custom `.toml` theme files are also supported). On 24-bit and 256-colour terminals, the unified TUI renders three distinct surfaces (`Ink` outer frame/tree, `Surface` inspector pane, and `Raised` focused row with an accent bar that preserves status colours), syntax-highlights Haskell source excerpts using `syn.*` roles, and highlights backticked identifiers/types inside GHC diagnostics.

Switch to black and white at any time using `--no-color` (or `--theme plain`):

```bash
buildr build --no-color
buildr replay trace.jsonl --no-color
buildr timeline trace.jsonl --no-color
```

`TERM=dumb` automatically disables colour unless `FORCE_COLOR` or `CLICOLOR_FORCE` is explicitly set (`NO_COLOR` always takes precedence over both).

List, preview, and WCAG/CVD-check themes:

```bash
buildr theme list
buildr theme preview rasika
buildr theme check rasika
```

## Colour & glyph fallback tiers

`buildr` automatically adapts across 4 colour depths (TrueColor, 256-colour, 16-colour ANSI, monochrome) and 3 glyph tiers (Rich Unicode, Basic UTF-8, strict 7-bit ASCII):

```bash
NO_COLOR=1 buildr build                # force monochrome (takes precedence over FORCE_COLOR)
FORCE_COLOR=1 buildr build             # force colour when piping (also CLICOLOR_FORCE=1)
LC_ALL=C LANG=C TERM=dumb buildr build # strict 7-bit ASCII output
```

POSIX locale precedence is `LC_ALL` (non-empty) > `LC_CTYPE` > `LANG`.
