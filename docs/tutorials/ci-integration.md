# Tutorial 3: Using `buildr` in CI

`buildr` emits clean, non-interactive output whenever `stdout` is not a TTY, and includes native exporters for GitHub Actions, Code Scanning (SARIF 2.1.0), and Perfetto timelines.

## GitHub Actions

```yaml
- name: Build with buildr
  run: |
    buildr build \
      --view plain \
      --record build.jsonl \
      --sarif build.sarif \
      --chrome-trace build-trace.json

- name: Upload SARIF diagnostics
  if: always()
  uses: github/codeql-action/upload-sarif@v3
  with:
    sarif_file: build.sarif
```

What you get automatically on GitHub Actions:
- **`::group::` folds and `::error::` / `::warning::` annotations** in `plain` view.
- **`$GITHUB_STEP_SUMMARY`:** When the `GITHUB_STEP_SUMMARY` environment variable is set (default in GitHub Actions), `buildr build` automatically appends a Markdown outcome table, module counts, top errors, and anomaly count.
- **Control-sequence safety:** Forwarded GHC/Cabal output is sanitized through `SafeText` (`StripAll` when non-TTY or `NO_COLOR` is set).

## GitLab CI & generic pipelines

Use `--json -` to stream pure Event Protocol v1 JSON Lines to `stdout` while keeping human-facing diagnostics/summaries on `stderr`:

```bash
buildr build --json - > events.jsonl 2> build.log
```

## Exporting from an existing trace

You can generate SARIF, Perfetto traces, or slot timelines offline from any recorded trace:

```bash
buildr replay build.jsonl --final --sarif build.sarif --chrome-trace build-trace.json
buildr timeline build.jsonl --width 100
```

## Related references

- [Event Protocol v1](../event-protocol-v1.md)
- [Configuration & Environment Variables](../reference/configuration-and-env.md)
