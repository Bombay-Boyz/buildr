## Summary

- What changed and why:
- Related issue / audit ID:

## Verification

- [ ] `cabal check` passes with zero errors or warnings
- [ ] `cabal --project-file=cabal.project.ci build all --enable-tests` passes (`-Werror`)
- [ ] `cabal --project-file=cabal.project.ci test --test-show-details=direct` passes
- [ ] Added/updated tests covering the change
- [ ] Updated docs/specs if CLI, protocol, or visual grammar changed
