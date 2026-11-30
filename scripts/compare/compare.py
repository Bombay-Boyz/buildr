#!/usr/bin/env python3
# Same build, three displays (report §9, pending B4). From a project dir:
#   scripts/compare/compare.py /path/to/buildr
# 1. `buildr build --record trace.jsonl` runs live in a 30x120 pty (run twice:
#    the first run only creates timing history, as a real user would have);
# 2. the same trace is replayed at recorded timing through Rich and through an
#    emulation of Cargo's format (scripts/compare/renderers.py);
# 3. each byte stream is fed to a terminal emulator (pyte) and checked for
#    what the user could see during the build and what is left afterwards.
# Needs: pip install pyte rich. Results are facts about these displays on this
# workload only; "not provided" means the display has no such information.
import os, pty, sys, time, select, fcntl, termios, struct, re, json, subprocess
import pyte
ROWS, COLS = 30, 120
here = os.path.dirname(os.path.abspath(__file__))
def run_pty(cmd):
    pid, fd = pty.fork()
    if pid == 0:
        os.environ['TERM'] = 'xterm-256color'; os.environ['COLUMNS'] = str(COLS)
        os.execvp(cmd[0], cmd)
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', ROWS, COLS, 0, 0))
    out = bytearray(); t0 = time.time()
    while True:
        r, _, _ = select.select([fd], [], [], 0.05)
        if r:
            try: d = os.read(fd, 65536)
            except OSError: break
            if not d: break
            out += d
    os.waitpid(pid, 0)
    return bytes(out), time.time() - t0
def final_transcript(data):
    scr = pyte.HistoryScreen(COLS, ROWS, history=20000); pyte.ByteStream(scr).feed(data)
    lines = [''.join(c.data for c in l.values()).rstrip() for l in scr.history.top] + [l.rstrip() for l in scr.display]
    while lines and not lines[-1]: lines.pop()
    return lines
def seen(data): return re.sub(r'\x1b\[[0-9;?]*[A-Za-z]|\x1b\][^\x07]*\x07', '', data.decode('utf8', 'replace'))
buildr = sys.argv[1]; trace = '/tmp/compare-trace.jsonl'
for f in ['/tmp/compare-warm.jsonl', trace]:
    if os.path.exists(f): os.remove(f)
subprocess.run(['rm', '-rf', 'dist-newstyle']); run_pty([buildr, 'build', '--record', '/tmp/compare-warm.jsonl'])
subprocess.run(['rm', '-rf', 'dist-newstyle']); bdata, bwall = run_pty([buildr, 'build', '--record', trace])
runs = {'buildr (live)': (bdata, bwall)}
for m, label in [('rich', 'Rich 15 (real library)'), ('cargo', 'Cargo format (emulated)')]:
    runs[label] = run_pty([sys.executable, os.path.join(here, 'renderers.py'), m, trace])
err = next(json.loads(l)['diagnostic']['span'] for l in open(trace) if '"severity":"Error"' in l)
errloc = f"{err['file']}:{err['startLine']}:"
rows = []
for name, (data, wall) in runs.items():
    s = seen(data); fin = final_transcript(data); fint = '\n'.join(fin)
    yesno = lambda b: 'yes' if b else 'not provided'
    rows.append((name, [
        ('module being compiled shown', yesno(re.search(r'(Compiling|◐) B\d{3}', s))),
        ('progress n/N shown', yesno(re.search(r'\b\d+/\d+\b', s))),
        ('names the bottleneck while building', yesno('Bottleneck' in s)),
        ('time left', 'history-based, labelled' if 'Time left' in s else ('linear extrapolation (ETA column)' if name.startswith('Rich') else 'not provided')),
        ('error location in final scrollback', yesno(errloc in fint)),
        ('says how many modules the error blocks', yesno(re.search(r'blocks \d+ module', fint))),
        ('groups the warnings', yesno(re.search(r'Warnings: \d+|GHC-\d+\s+×\d+|generated \d+ warnings', fint))),
        ('final scrollback lines', str(len([l for l in fin if l.strip()]))),
        ('bytes written to the terminal', str(len(data))),
        ('wall time (s)', f"{wall:.1f}"),
    ]))
nstart = sum(1 for l in open(trace) if '"ModuleStarted"' in l)
print(f"workload: {nstart} modules started, error at {errloc}, terminal {ROWS}x{COLS}")
print()
names = [n for n, _ in rows]
print('| | ' + ' | '.join(names) + ' |'); print('|---|' + '---|' * len(names))
for i, (crit, _) in enumerate(rows[0][1]):
    print(f"| {crit} | " + ' | '.join(r[1][i][1] for r in rows) + ' |')
