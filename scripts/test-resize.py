#!/usr/bin/env python3
# Resize mid-build through a real pty (audit §9, pending C2). Shrinks the
# window during a live `buildr build`, grows it back, replays the byte stream
# into a terminal emulator (pyte) resized at the same byte offsets, and checks:
#   * no live-frame remnants are left anywhere in scrollback at the end;
#   * every frame fits the window size in force when it was drawn.
# usage (from a project dir): scripts/test-resize.py [--chaos N] buildr build
# Needs: pip install pyte. Test harness only; not part of buildr.
import os, pty, sys, time, select, fcntl, termios, struct, re, random
import pyte
args = sys.argv[1:]
chaos_n = 0
allow_final = False
while args:
    if args[0] == '--chaos' and len(args) >= 2:
        chaos_n = int(args[1])
        args = args[2:]
    elif args[0] == '--allow-final-frame':
        allow_final = True
        args = args[1:]
    else:
        break
if chaos_n > 0:
    rng = random.Random(42)
    sizes = [((i + 1) * 0.004, rng.randint(10, 50), rng.randint(40, 160)) for i in range(chaos_n)]
else:
    sizes = [(1.2, 18, 70), (2.6, 30, 120)]          # (seconds, rows, cols)
pid, fd = pty.fork()
if pid == 0:
    os.environ['TERM'] = 'xterm-256color'; os.execvp(args[0], args)
setsz = lambda r, c: fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', r, c, 0, 0))
setsz(30, 120)
start = time.time(); out = bytearray(); marks = []; pending = list(sizes)
while True:
    if pending and time.time() - start >= pending[0][0]:
        _, r, c = pending.pop(0); setsz(r, c); marks.append((len(out), r, c))
    rd, _, _ = select.select([fd], [], [], 0.02)
    if rd:
        try: d = os.read(fd, 65536)
        except OSError: break
        if not d: break
        out += d
_, status = os.waitpid(pid, 0)
child_ok = os.WIFEXITED(status) and os.WEXITSTATUS(status) == 0
scr = pyte.HistoryScreen(120, 30, history=10000); st = pyte.ByteStream(scr)
rows = 30; pos = 0; worst = []
frames = [m.start() for m in re.finditer(rb'\x1b\[\?2026h', out)]
cuts = sorted(set([m[0] for m in marks] + frames + [len(out)]))
size_at = lambda off: next((r for o, r, c in reversed(marks) if o <= off), 30)
for cut in cuts:
    st.feed(bytes(out[pos:cut])); pos = cut
    for o, r, c in marks:
        if o == cut: scr.resize(r, c); rows = r
for i, f in enumerate(frames):
    end = out.find(b'\x1b[?2026l', f)
    body = re.sub(rb'\x1b\[[0-9;?]*[A-Za-z]', b'', out[f:end]).replace(b'\r', b'')
    n = body.count(b'\n') + 1
    if n > size_at(f) - 1: worst.append((i, n, size_at(f)))
text = [''.join(ch.data for ch in l.values()).rstrip() for l in scr.history.top] + [l.rstrip() for l in scr.display]
remnants = [l for l in text if 'Graph Frontier' in l or l.startswith('Overall:') or 'Package / Component / Module' in l]
print(f"resizes at byte offsets {[(o, r, c) for o, r, c in marks]}, frames {len(frames)}")
print(f"frames taller than their window: {len(worst)} {worst[:3]}")
print(f"live-frame remnants left on screen/scrollback: {len(remnants)}")
print(f"child exit status: {status} (ok={child_ok})")
passed = not worst and (allow_final or not remnants) and bool(marks) and bool(frames) and child_ok
print("RESULT", "PASS" if passed else "FAIL")
sys.exit(0 if passed else 1)
