# How-To: Choose Views, Themes, and Colour Fallbacks

## Select a view mode

Pass `--view` on the CLI or set `view` in `buildr.toml`:

```bash
buildr build --view dashboard   # default: Package -> Component -> Module hierarchy + analytics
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
theme = "rasika"        # rasika | plain
```

Unknown keys in top-level or active sections fail closed with an explicit error.

## Themes & contrast verification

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
