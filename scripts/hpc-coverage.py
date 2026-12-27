#!/usr/bin/env python3
"""Check minimum HPC expression coverage for the pure libraries
(buildr-protocol, buildr-core, buildr-render) from cabal's generated
hpc_index.html report (audit §10).

Usage: scripts/hpc-coverage.py [min_percent]
Default threshold: 85% combined expression coverage (pure core).
"""
import glob
import re
import sys

PURE_LIBS = ("buildr-protocol", "buildr-core", "buildr-render")
ROW_RE = re.compile(
    r'module <a href="[^"]+">([^<]+)</a>'
    r'.*?<td>(\d+)/(\d+)</td>'
    r'.*?<td>(\d+)/(\d+)</td>'
    r'.*?<td>(\d+)/(\d+)</td>',
    re.S,
)


def main():
    threshold = float(sys.argv[1]) if len(sys.argv) > 1 else 85.0
    matches = sorted(
        glob.glob("dist-newstyle/build/**/t/buildr-test/hpc/vanilla/html/hpc_index.html", recursive=True)
    )
    if not matches:
        print("FAIL: no hpc_index.html found; run `cabal test --enable-coverage` first", file=sys.stderr)
        return 1
    report_path = matches[-1]
    with open(report_path, encoding="utf-8") as f:
        html = f.read()

    by_lib = {}
    for m in ROW_RE.finditer(html):
        full_mod = m.group(1)
        _fc, _ft, _ac, _at, ec, et = map(int, m.groups()[1:])
        lib_part, mod_name = full_mod.split("/", 1)
        lib = lib_part.split("-inplace-")[-1]
        by_lib.setdefault(lib, []).append((mod_name, ec, et))

    missing = [lib for lib in PURE_LIBS if lib not in by_lib]
    if missing:
        print(f"FAIL: missing pure libraries in HPC report: {', '.join(missing)}", file=sys.stderr)
        return 1

    total_cov = 0
    total_all = 0
    print(f"HPC expression coverage ({report_path}):")
    for lib in PURE_LIBS:
        rows = by_lib[lib]
        ec = sum(r[1] for r in rows)
        et = sum(r[2] for r in rows)
        pct = (100.0 * ec / et) if et > 0 else 0.0
        total_cov += ec
        total_all += et
        print(f"  {lib:18s} {ec:5d}/{et:5d} ({pct:5.1f}%) across {len(rows)} modules")

    combined = (100.0 * total_cov / total_all) if total_all > 0 else 0.0
    print(f"  {'combined-pure':18s} {total_cov:5d}/{total_all:5d} ({combined:5.1f}%) [threshold {threshold:.1f}%]")

    # Print up to 5 lowest pure modules for visibility.
    low = sorted(
        [(lib, name, ec, et, (100.0 * ec / et) if et > 0 else 0.0)
         for lib in PURE_LIBS
         for (name, ec, et) in by_lib[lib]],
        key=lambda x: x[4],
    )[:5]
    print("Lowest pure modules:")
    for lib, name, ec, et, pct in low:
        print(f"  {pct:5.1f}% ({ec:4d}/{et:4d})  {lib}: {name}")

    if combined < threshold:
        print(f"FAIL: combined pure-core coverage {combined:.1f}% < {threshold:.1f}%", file=sys.stderr)
        return 1
    print("PASS")
    return 0


if __name__ == "__main__":
    sys.exit(main())
