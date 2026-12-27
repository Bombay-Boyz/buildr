# How-To: Troubleshoot `buildr` and Use Alongside Other Tools

## Common symptoms

| Symptom | Cause & Fix |
|---|---|
| `buildr-ghc` not found | `buildr-ghc` must sit beside `buildr` or on `PATH`. Run `buildr doctor` to see where it searched. |
| Module rows never appear (only package lines) | The compiler shim was bypassed or inactive. Run `buildr doctor`. Switching between plain `cabal build` and `buildr build` triggers one reconfigure because `-w` differs. |
| Garbled live frame | Report your terminal emulator; meanwhile use `--view plain` (no cursor movement) or `--view compact`. |
| Cursor hidden after an abrupt crash | Run `printf '\033[?25h'` or `reset`. `buildr` restores cursor/echo/buffering on normal exit, `Ctrl+C`, and `SIGTERM`. |
| Build says "passthrough mode" | `probeGhcCapabilities` detected an older (`< 9.10`) or unrecognized compiler and set `BUILDR_GHC_PASSTHROUGH=1` so `ghc` runs unmodified. |

## Explain why a module rebuilt

```bash
buildr why My.Module
buildr why My.Module --unit my-pkg
```

Reports one of three honest states: known source change, known dependency interface change (from `-ddump-hi-diffs`), or undetermined when no matching diff was captured.

## Inspect history & estimate quality

```bash
buildr stats
buildr stats path/to/project
```

Reports rolling-origin holdout MAE and MAPE (checking the `< 20%` B6 target against strictly prior builds), slowest modules, and heaviest modules by allocation.

## Using with Stack, `ghcid`, and HLS

- **Stack:** `buildr` currently wraps `cabal-install` projects via `-w <shim>`. For Stack projects, run `stack` directly; Stackage LTS CI compatibility is tracked in [GHC & Cabal Support Policy](../ghc-support-policy.md).
- **`ghcid` / `HLS`:** These invoke GHC directly for interactive feedback and do not conflict with `buildr`. For continuous Cabal builds, use `buildr watch` (uses `System.FSNotify` with automatic polling fallback and content-aware FNV-1a snapshots).
- **LSP consumers:** `buildr-core` exposes `Buildr.Editor`, translating Event Protocol v1 streams into cumulative LSP 3.17 diagnostics (UTF-16 columns, canonical `file://` URIs) and progress tokens.
