#!/usr/bin/env python3
# Replays a buildr trace (Event Protocol v1 JSONL) at its recorded timing
# through a competitor-style display, so every tool shows the identical build.
#   rich   - the real Rich library (Progress + console.print above the live display)
#   cargo  - an EMULATION of Cargo's output format (Rust toolchain not available
#            here): permanent "Compiling" lines, a "Building [=> ] n/N: names"
#            bar, errors above, final "error: could not compile".
# usage: renderers.py {rich|cargo} TRACE.jsonl
import json, sys, time
mode, path = sys.argv[1], sys.argv[2]
evs = [json.loads(l) for l in open(path) if l.strip()]
total = sum(len(e['modules']) for e in evs if e['kind'] == 'GraphKnown') or 1
def pace():
    t0 = time.monotonic(); first = evs[0]['t']
    for e in evs:
        delay = (e['t'] - first) / 1e9 - (time.monotonic() - t0)
        if delay > 0: time.sleep(delay)
        yield e
def diag_text(d):
    sp = d['span']; code = d.get('code')
    head = f"{sp['file']}:{sp['startLine']}:{sp['startCol']}: {d['severity'].lower()}" + (f" [GHC-{code:05d}]" if code else "")
    return head + "\n    " + "\n    ".join(d['message'])

if mode == 'rich':
    from rich.progress import Progress, SpinnerColumn, TextColumn, BarColumn, MofNCompleteColumn, TimeElapsedColumn, TimeRemainingColumn
    with Progress(SpinnerColumn(), TextColumn("{task.description}"), BarColumn(), MofNCompleteColumn(),
                  TimeElapsedColumn(), TimeRemainingColumn()) as p:
        task = p.add_task("Building", total=total); done = set()
        for e in pace():
            k = e['kind']
            if k == 'ModuleStarted': p.update(task, description=f"Compiling {e['module']}")
            elif k == 'ModuleFinished' and e['module'] not in done:
                done.add(e['module']); p.update(task, advance=1)
            elif k == 'Diagnostic': p.console.print(diag_text(e['diagnostic']))
            elif k == 'BuildDone':
                p.update(task, description="Done" if e['outcome'] == 'BuildSuccess' else "Failed")
elif mode == 'cargo':
    out = sys.stdout; done = set(); active = []; errors = 0; warns = 0
    def bar():
        n = len(done); w = 25; fill = int(w * n / total)
        names = ", ".join(active[-3:])
        line = f"    Building [{'=' * max(0, fill - 1)}{'>' if fill else ''}{' ' * (w - fill)}] {n}/{total}: {names}"
        out.write("\r\x1b[K" + line[:119]); out.flush()
    for e in pace():
        k = e['kind']
        if k == 'ModuleStarted':
            out.write(f"\r\x1b[K   Compiling {e['module']}\n"); active.append(e['module']); bar()
        elif k == 'ModuleFinished' and e['module'] not in done:
            done.add(e['module']); active = [a for a in active if a != e['module']]; bar()
        elif k == 'Diagnostic':
            d = e['diagnostic']
            if d['severity'] == 'Error': errors += 1
            else: warns += 1
            out.write("\r\x1b[K" + diag_text(d) + "\n"); bar()
        elif k == 'BuildDone':
            out.write("\r\x1b[K")
            if warns: out.write(f"warning: `{e.get('unit', 'big')}` generated {warns} warnings\n")
            out.write("error: could not compile `big` due to " + str(errors) + " previous error(s)\n" if errors else "    Finished build\n")
            out.flush()
