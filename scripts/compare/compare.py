#!/usr/bin/env python3
# Same build, three displays. From a project dir:
#   scripts/compare/compare.py /path/to/buildr
# 1. `buildr build --record trace.jsonl` runs live in a 30x120 pty (run twice:
#    the first run only creates timing history, as a real user would have);
# 2. the same trace is replayed at recorded timing through Rich and through an
#    emulation of Cargo's format (scripts/compare/renderers.py);
# 3. each byte stream is fed to a terminal emulator (pyte) and checked for
#    what the user could see during the build and what is left afterwards.
# Needs: pip install pyte rich. Results are facts about these displays on this
# workload only; "not provided" means the display has no such information.
import argparse, os, pty, shutil, sys, tempfile, time, select, fcntl, termios, struct, re, json, subprocess
import pyte
ROWS, COLS = 30, 120
here = os.path.dirname(os.path.abspath(__file__))
def run_pty(cmd, cwd):
    pid, fd = pty.fork()
    if pid == 0:
        os.chdir(cwd)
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
ap = argparse.ArgumentParser()
ap.add_argument('buildr', help='path to buildr binary')
ap.add_argument('--project-dir', default='.', help='project directory to build')
ap.add_argument('--clean', action='store_true', help='remove dist-newstyle before each run')
args = ap.parse_args()
proj = os.path.abspath(args.project_dir)
if not args.clean:
    sys.exit('refusing to run without --clean (pass --clean to remove dist-newstyle inside --project-dir)')
dist_dir = os.path.join(proj, 'dist-newstyle')
with tempfile.TemporaryDirectory(prefix='buildr-compare-') as tmpdir:
    warm = os.path.join(tmpdir, 'compare-warm.jsonl')
    trace = os.path.join(tmpdir, 'compare-trace.jsonl')
    if os.path.isdir(dist_dir): shutil.rmtree(dist_dir)
    run_pty([args.buildr, 'build', '--no-wait', '--record', warm], proj)
    if os.path.isdir(dist_dir): shutil.rmtree(dist_dir)
    bdata, bwall = run_pty([args.buildr, 'build', '--no-wait', '--record', trace], proj)
    runs = {'buildr (live)': (bdata, bwall)}
    for m, label in [('rich', 'Rich 15 (real library)'), ('cargo', 'Cargo format (emulated)')]:
        runs[label] = run_pty([sys.executable, os.path.join(here, 'renderers.py'), m, trace], proj)
    with open(trace, encoding='utf8') as tf:
        trace_lines = tf.readlines()
    err = next((json.loads(l)['diagnostic']['span'] for l in trace_lines if '"severity":"Error"' in l), None)
    errloc = f"{err['file']}:{err['startLine']}:" if err else None
    rows = []
    for name, (data, wall) in runs.items():
        s = seen(data); fin = final_transcript(data); fint = '\n'.join(fin)
        yesno = lambda b: 'yes' if b else 'not provided'
        rows.append((name, [
            ('module being compiled shown', yesno(re.search(r'(Compiling|◐) B\d{3}', s))),
            ('progress n/N shown', yesno(re.search(r'\b\d+/\d+\b', s))),
            ('names the bottleneck while building', yesno('Bottleneck' in s)),
            ('time left', 'history-based, labelled' if 'Time left' in s else ('linear extrapolation (ETA column)' if name.startswith('Rich') else 'not provided')),
            ('error location in final scrollback', yesno(errloc in fint) if errloc else 'n/a'),
            ('says how many modules the error blocks', yesno(re.search(r'blocks \d+ module', fint))),
            ('groups the warnings', yesno(re.search(r'Warnings: \d+|GHC-\d+\s+×\d+|generated \d+ warnings', fint))),
            ('final scrollback lines', str(len([l for l in fin if l.strip()]))),
            ('bytes written to the terminal', str(len(data))),
            ('wall time (s)', f"{wall:.1f}"),
        ]))
    nstart = sum(1 for l in trace_lines if '"ModuleStarted"' in l)
print(f"workload: {nstart} modules started, error at {errloc or 'none'}, terminal {ROWS}x{COLS}")
print()
names = [n for n, _ in rows]
print('| | ' + ' | '.join(names) + ' |'); print('|---|' + '---|' * len(names))
for i, (crit, _) in enumerate(rows[0][1]):
    print(f"| {crit} | " + ' | '.join(r[1][i][1] for r in rows) + ' |')
