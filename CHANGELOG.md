# Revision history for buildr

## Unreleased — hardening (technical audit, 30 Nov 2026)

* R-01: live view repaints in place (rewind to frame origin, clear to end of screen, clip to rows-1, DEC 2026 synchronized output). Tested against a VT emulator over 10,000 frames.
* R-02: benchmarks force the work they time; B2 no longer divides by hard-coded build durations; B8 no longer asserts a constant. README figures replaced with reproducible ones; `scripts/bench-overhead.sh` added for real cabal overhead.
* R-04: Cabal child spawned with `use_process_jobs` (Win32 Job Object). Windows claims in README reduced to what is implemented.
* R-05: removed `throwTo undefined` from the Windows cancellation path.
* R-06: cell-accurate Unicode width and truncation (CJK, emoji, combining marks, ZWJ).
* R-07: `foldl'` throughout the model (was `foldl`; 72 MiB residency at -O0 on 300k events, now ~0).
* R-08: `BuildLifecycle` sum type replaces the `bmCompleted` + `bmOutcome` field pair.
* R-09: exact, tiered unit resolution; ambiguous references are counted in `bmUnresolved`, never resolved by map order.
* R-11: IPC frames bounded at 1 MiB without buffering; malformed / wrong-version frames counted and reported; socket moved to a private per-user, per-session directory.
* Fix: `plan.json` parsing failed on cabal-install 3.12 units that nest `depends` under `components`.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
