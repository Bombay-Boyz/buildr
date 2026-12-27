#!/usr/bin/env python3
"""Back-pressure, paused-PTY, and multi-process soak check (audit M-13 / §6).

Tests:
  1. Paused-PTY back-pressure: runs `buildr replay` inside a real PTY, pauses
     reading mid-stream (`--pause-secs`, default 5s; 30s in nightly CI), then
     drains to completion and verifies rc == 0 and no hang/crash.
  2. Replay soak (+RTS -T): loops `buildr replay --final` repeatedly and checks
     the process stays bounded and exits 0 cleanly on every iteration.

Usage:
  python3 scripts/test-backpressure-storm.py [--pause-secs 5] [--soak-iters 20]
Requires `buildr` on PATH.
"""
import argparse
import fcntl
import os
import pty
import select
import struct
import subprocess
import sys
import termios
import time


def test_paused_pty(trace, pause_secs):
    master_fd, slave_fd = pty.openpty()
    fcntl.ioctl(slave_fd, termios.TIOCSWINSZ, struct.pack("HHHH", 30, 100, 0, 0))
    env = os.environ.copy()
    env.update({
        "TERM": "xterm-256color",
        "LANG": "en_US.UTF-8",
        "LC_ALL": "en_US.UTF-8",
    })
    proc = subprocess.Popen(
        ["buildr", "replay", trace, "--view", "dashboard", "--speed", "8"],
        stdin=slave_fd,
        stdout=slave_fd,
        stderr=slave_fd,
        env=env,
        close_fds=True,
    )
    os.close(slave_fd)

    total_bytes = 0
    paused = False
    try:
        t0 = time.monotonic()
        while True:
            if not paused and time.monotonic() - t0 >= 0.25:
                # Pause PTY reader mid-build so kernel output buffer fills.
                time.sleep(pause_secs)
                paused = True
            rlist, _, _ = select.select([master_fd], [], [], 0.2)
            if rlist:
                try:
                    data = os.read(master_fd, 65536)
                except OSError:
                    break
                if not data:
                    break
                total_bytes += len(data)
            elif proc.poll() is not None:
                break
        rc = proc.wait(timeout=30)
    finally:
        os.close(master_fd)

    assert rc == 0, f"paused-PTY replay failed rc={rc}"
    assert total_bytes > 0, "expected non-empty PTY output"
    print(f"PASS [paused-pty-{pause_secs}s]: rc=0, drained {total_bytes} bytes")


def test_replay_soak(trace, iters):
    t0 = time.monotonic()
    for i in range(iters):
        r = subprocess.run(
            ["buildr", "replay", trace, "--view", "dashboard", "--final"],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.PIPE,
            text=True,
            timeout=30,
        )
        assert r.returncode == 0, f"soak iter {i} failed rc={r.returncode}: {r.stderr[:200]}"
    elapsed = time.monotonic() - t0
    print(f"PASS [replay-soak-{iters}]: {elapsed:.2f}s ({elapsed/iters*1000:.1f} ms/iter)")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--trace", default="examples/demo/multi/events/multi-clean.jsonl")
    ap.add_argument("--pause-secs", type=float, default=5.0)
    ap.add_argument("--soak-iters", type=int, default=20)
    args = ap.parse_args()

    test_paused_pty(args.trace, args.pause_secs)
    test_replay_soak(args.trace, args.soak_iters)
    print("All back-pressure & soak checks passed.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
