#!/usr/bin/env python3
"""Update the benchmark table in README.md from a tasty-bench CSV artifact
(audit M-18 / §8), recording commit SHA and runner label.

Usage:
  python3 scripts/update-readme-benchmarks.py bench-results.csv \
    --commit "$(git rev-parse --short HEAD)" \
    --runner "ubuntu-latest / GHC 9.10.3"
"""
import argparse
import csv
import re
import sys

START_MARK = "<!-- BENCH:START -->"
END_MARK = "<!-- BENCH:END -->"


def fmt_ps(ps):
    if ps >= 1e9:
        return f"{ps/1e9:.2f} ms"
    if ps >= 1e6:
        return f"{ps/1e6:.2f} μs"
    if ps >= 1e3:
        return f"{ps/1e3:.2f} ns"
    return f"{ps:.0f} ps"


def load_csv(path):
    rows = []
    with open(path, newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        for row in reader:
            name = row.get("Name", "").strip()
            mean = row.get("Mean (ps)", "").strip()
            if name and mean:
                rows.append((name, float(mean)))
    return rows


def build_table(rows, commit, runner):
    lines = [
        START_MARK,
        f"*Generated from `bench-results.csv` on `{runner}` (commit `{commit}`).*",
        "",
        "| Benchmark | Mean |",
        "| --- | --- |",
    ]
    for name, mean_ps in rows:
        lines.append(f"| `{name}` | `{fmt_ps(mean_ps)}` |")
    lines.append(END_MARK)
    return "\n".join(lines)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("csv_path")
    ap.add_argument("--readme", default="README.md")
    ap.add_argument("--commit", required=True)
    ap.add_argument("--runner", required=True)
    args = ap.parse_args()

    rows = load_csv(args.csv_path)
    if not rows:
        print(f"error: no benchmark rows parsed from {args.csv_path}", file=sys.stderr)
        return 1

    with open(args.readme, encoding="utf-8") as f:
        content = f.read()
    pattern = re.compile(re.escape(START_MARK) + r".*?" + re.escape(END_MARK), re.S)
    if not pattern.search(content):
        print(f"error: markers {START_MARK} / {END_MARK} not found in {args.readme}", file=sys.stderr)
        return 1

    updated = pattern.sub(build_table(rows, args.commit, args.runner), content, count=1)
    with open(args.readme, "w", encoding="utf-8") as f:
        f.write(updated)
    print(f"updated {args.readme} with {len(rows)} benchmark row(s)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
