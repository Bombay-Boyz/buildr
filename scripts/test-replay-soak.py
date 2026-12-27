#!/usr/bin/env python3
"""Replay soak harness for buildr under +RTS -T / -s (audit M-13 / §6.3).

Repeatedly invokes `buildr replay` against a representative trace for
`--duration-secs` (default 30s for CI; pass 7200 for the full 2-hour soak)
and verifies zero crashes and bounded peak live bytes across the run.
"""
import argparse
import os
import re
import subprocess
import sys
import time


LIVE_RE = re.compile(r'\("max_live_bytes",\s*"(\d+)"\)')


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--duration-secs", type=int, default=30)
    ap.add_argument(
        "--trace",
        default="examples/demo/multi/events/multi-clean.jsonl",
    )
    ap.add_argument("--view", default="dashboard")
    args = ap.parse_args()

    t0 = time.monotonic()
    deadline = t0 + args.duration_secs
    iters = 0
    residencies = []

    while True:
        r = subprocess.run(
            ["buildr", "replay", args.trace, "--view", args.view, "--final", "+RTS", "-tstderr", "--machine-readable", "-RTS"],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.PIPE,
            text=True,
            encoding="utf-8",
            errors="replace",
            timeout=60,
        )
        assert r.returncode == 0, f"replay iter {iters} failed rc={r.returncode}:\n{r.stderr}"
        m = LIVE_RE.search(r.stderr)
        if m:
            residencies.append(int(m.group(1)))
        iters += 1
        if time.monotonic() >= deadline:
            break

    elapsed = time.monotonic() - t0
    assert residencies, "could not parse RTS maximum residency from +RTS -s output"
    first = residencies[0]
    peak = max(residencies)
    # Allow small GC jitter while catching unbounded growth across long runs.
    assert peak <= max(int(first * 1.15), first + 1024 * 1024), (
        f"heap grew unexpectedly: first={first} peak={peak}"
    )
    print(
        f"PASS [replay-soak]: iters={iters} elapsed={elapsed:.1f}s "
        f"first_residency={first}B peak_residency={peak}B"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
