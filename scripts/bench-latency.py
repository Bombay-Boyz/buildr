#!/usr/bin/env python3
# Event -> visible frame latency through a real pty (audit §9, pending C1).
# Runs a live `buildr build --record TRACE` in a 40x120 pseudo-terminal, notes
# when each module's "compiling" row first appears on screen, and compares it
# with that module's ModuleStarted timestamp in the trace.
#
# usage (from a project dir): scripts/bench-latency.py buildr build --record /tmp/lat.jsonl
# Test harness only; not part of buildr.
# Upper bound: buildr's clock starts a few ms after ours, which only adds latency.
import os, pty, sys, time, select, json, fcntl, termios, struct, re
cmd = sys.argv[1:]
pid, fd = pty.fork()
if pid == 0:
    os.environ['TERM'] = 'xterm-256color'; os.execvp(cmd[0], cmd)
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', 40, 120, 0, 0))
t0 = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
chunks = []
while True:
    r, _, _ = select.select([fd], [], [], 0.05)
    if r:
        try: d = os.read(fd, 65536)
        except OSError: break
        if not d: break
        chunks.append((time.clock_gettime_ns(time.CLOCK_MONOTONIC) - t0, d))
os.waitpid(pid, 0)
trace = [json.loads(l) for l in open(cmd[cmd.index('--record') + 1]) if l.strip()]
buf = b''; seen = {}
for t, d in chunks:
    buf += d
    txt = re.sub(rb'\x1b\[[0-9;?]*[A-Za-z]', b'', buf[-20000:]).decode('utf8', 'replace')
    for m in re.findall(r'◐ (\S+) ', txt):
        seen.setdefault(m, t)
lat = []
for e in trace:
    if e['kind'] == 'ModuleStarted' and e['module'] in seen:
        lat.append((seen[e['module']] - e['t']) / 1e6)
started = sum(1 for e in trace if e['kind'] == 'ModuleStarted')
lat.sort()
pct = lambda p: lat[min(len(lat) - 1, int(p / 100 * (len(lat) - 1)))]
print(f"modules started {started}, seen compiling on screen {len(lat)}")
if lat: print(f"event->screen latency ms: p50={pct(50):.1f} p95={pct(95):.1f} p99={pct(99):.1f} max={lat[-1]:.1f}")
