# Contributing to buildr

Thank you for contributing to `buildr`!

## Development Setup

The default `cabal.project` disables tests and `-Werror` so end-user installs stay resilient across GHC versions. For development and CI verification, use `cabal.project.ci`:

```bash
cabal check
cabal --project-file=cabal.project.ci build all --enable-tests
cabal --project-file=cabal.project.ci test --test-show-details=direct
```

## Coding Standards

- **Zero partial functions:** Follow `.hlint.yaml` (no `head`, `tail`, `last`, `init`, `!!`, `Map.!`, `T.head`, `T.last`, `undefined`, `error`, `minimum`, `maximum`). Use `Data.List.NonEmpty`, `Data.Foldable1`, `Data.Text.uncons`/`unsnoc`, and `Map.lookup`.
- **Exception safety:** Route synchronous catches through `Buildr.Exception` (`trySync`, `tryIO`, `ignoreIO`, `ignoreSync`) so asynchronous exceptions always propagate promptly.
- **Terminal safety:** Never print untrusted compiler/build output without passing through `Buildr.Terminal.Sanitize` (`SafeText`).
- **Explicit deriving strategies:** `-Wmissing-deriving-strategies` is enabled across all targets.
- **Documentation & links:** Keep relative Markdown links valid (`lychee.toml` runs offline in CI).

## Pull Requests

1. Keep each PR focused on a single issue or milestone.
2. Add tests that fail before the fix and pass after.
3. Ensure `cabal check`, `cabal --project-file=cabal.project.ci build all --enable-tests`, and `cabal --project-file=cabal.project.ci test --test-show-details=direct` pass.
4. For protocol or visual-grammar changes, update `docs/event-protocol-v1.md` or `docs/visual-grammar-v1.md` and keep fixture/spec examples passing.

## Reporting Bugs

Please open an issue using `.github/ISSUE_TEMPLATE/bug_report.md` and include your GHC version, `cabal-install` version, OS, terminal emulator, and (when possible) a trace recorded with `--record trace.jsonl`.
