#!/usr/bin/env python3
"""Multi-process IPC storm harness for buildr (audit M-13 / §6.3).

Places a fake `cabal` shim on PATH that spawns `--procs` independent OS worker
processes streaming real Event Protocol v1 JSONL events over `$BUILDR_SOCKET`
(totalling `--events` across surviving workers), while randomly SIGKILLing
`--kill-frac` of doomed worker processes mid-stream.

Verifies:
  - buildr exits cleanly without hanging or crashing.
  - Every single event sent by every surviving process appears in `--record`.
  - Trailing BuildDone event is present and trace sequences are contiguous.

Usage:
  python3 scripts/test-wrapper-storm.py --procs 64 --events 50000
  python3 scripts/test-wrapper-storm.py --procs 256 --events 50000 --kill-frac 0.2
"""
import argparse
import json
import os
import random
import signal
import stat
import subprocess
import sys
import tempfile
import time


WORKER_SCRIPT = r"""
import json, os, socket, sys, time
sock_path = os.environ["BUILDR_SOCKET"]
wid = int(sys.argv[1])
count = int(sys.argv[2])
kill_after = int(sys.argv[3])
s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
s.connect(sock_path)
buf = []
for seq in range(1, count + 1):
    ev = {
        "v": 1,
        "seq": seq,
        "t": seq * 1000,
        "src": "ghc",
        "valueKind": "observed",
        "kind": "ModuleStarted",
        "unit": f"storm-{wid}",
        "module": f"Storm.W{wid}.M{seq}",
        "k": seq,
        "n": count,
        "sourcePath": f"src/W{wid}.hs",
        "obj": f"W{wid}.o",
        "reason": None,
    }
    buf.append(json.dumps(ev, separators=(",", ":")) + "\n")
    if len(buf) >= 64:
        s.sendall("".join(buf).encode("utf-8"))
        buf.clear()
        if kill_after > 0 and seq >= kill_after:
            # Hold open briefly so parent SIGKILL hits mid-stream.
            time.sleep(5)
if buf:
    s.sendall("".join(buf).encode("utf-8"))
if kill_after > 0:
    time.sleep(5)
s.close()
"""

FAKE_CABAL = r"""#!/usr/bin/env python3
import os, random, signal, subprocess, sys, time
procs_n = int(os.environ["STORM_PROCS"])
total_events = int(os.environ["STORM_EVENTS"])
kill_frac = float(os.environ["STORM_KILL_FRAC"])
worker_py = os.environ["STORM_WORKER_PY"]
seed = int(os.environ["STORM_SEED"])
rng = random.Random(seed)

n_kill = int(procs_n * kill_frac)
n_good = max(1, procs_n - n_kill)
base, rem = divmod(total_events, n_good)

children = []
expected_good = 0
for wid in range(procs_n):
    if wid < n_good:
        cnt = base + (1 if wid < rem else 0)
        expected_good += cnt
        kill_after = 0
        doomed = False
    else:
        cnt = max(10, base)
        kill_after = rng.randint(1, cnt)
        doomed = True
    p = subprocess.Popen([sys.executable, worker_py, str(wid), str(cnt), str(kill_after)])
    children.append((p, doomed))

# Give doomed workers a tiny window, then SIGKILL them mid-stream.
if n_kill > 0:
    time.sleep(0.05)
    for p, doomed in children:
        if doomed and p.poll() is None:
            try:
                os.kill(p.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass

bad = 0
for p, doomed in children:
    rc = p.wait()
    if not doomed and rc != 0:
        print(f"good worker exited rc={rc}", file=sys.stderr)
        bad += 1

with open(os.environ["STORM_EXPECTED_FILE"], "w", encoding="utf-8") as f:
    f.write(str(expected_good))
sys.exit(1 if bad else 0)
"""


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--procs", type=int, default=64)
    ap.add_argument("--events", type=int, default=50000)
    ap.add_argument("--kill-frac", type=float, default=0.2)
    ap.add_argument("--seed", type=int, default=42)
    args = ap.parse_args()

    with tempfile.TemporaryDirectory(prefix="buildr-storm-") as work:
        fake_bin = os.path.join(work, "fake-bin")
        os.makedirs(fake_bin, exist_ok=True)
        worker_py = os.path.join(work, "worker.py")
        cabal_py = os.path.join(fake_bin, "cabal")
        expected_file = os.path.join(work, "expected.txt")
        trace = os.path.join(work, "trace.jsonl")
        with open(worker_py, "w", encoding="utf-8") as f:
            f.write(WORKER_SCRIPT)
        with open(cabal_py, "w", encoding="utf-8") as f:
            f.write(FAKE_CABAL)
        os.chmod(cabal_py, os.stat(cabal_py).st_mode | stat.S_IXUSR)

        env = os.environ.copy()
        env["PATH"] = fake_bin + os.pathsep + env.get("PATH", "")
        env["STORM_PROCS"] = str(args.procs)
        env["STORM_EVENTS"] = str(args.events)
        env["STORM_KILL_FRAC"] = str(args.kill_frac)
        env["STORM_WORKER_PY"] = worker_py
        env["STORM_EXPECTED_FILE"] = expected_file
        env["STORM_SEED"] = str(args.seed)

        t0 = time.monotonic()
        r = subprocess.run(
            ["buildr", "build", "--view", "plain", "--record", trace],
            cwd=work,
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            encoding="utf-8",
            errors="replace",
            timeout=180,
        )
        dt = time.monotonic() - t0
        assert r.returncode == 0, f"storm buildr failed rc={r.returncode}:\n{r.stdout}\n{r.stderr}"
        with open(expected_file, encoding="utf-8") as f:
            expected_good = int(f.read().strip())

        n_kill = int(args.procs * args.kill_frac)
        n_good = max(1, args.procs - n_kill)
        good_units = {f"storm-{wid}" for wid in range(n_good)}

        seen_good = 0
        seqs = []
        last_kind = None
        with open(trace, encoding="utf-8") as f:
            for line in f:
                line = line.strip()
                if not line:
                    continue
                ev = json.loads(line)
                seqs.append(ev.get("seq"))
                last_kind = ev.get("kind")
                if ev.get("kind") == "ModuleStarted" and ev.get("unit") in good_units:
                    seen_good += 1

        assert last_kind == "BuildDone", f"expected trailing BuildDone, got {last_kind!r}"
        assert seqs == list(range(1, len(seqs) + 1)), "trace seq numbers are not contiguous 1..N"
        assert seen_good == expected_good, (
            f"lost valid events: seen={seen_good} expected={expected_good}"
        )
        print(
            f"PASS [wrapper-storm]: procs={args.procs} (good={n_good}, killed={n_kill}) "
            f"good_events={seen_good}/{expected_good} total_trace={len(seqs)} time={dt:.2f}s"
        )
    return 0


if __name__ == "__main__":
    sys.exit(main())
