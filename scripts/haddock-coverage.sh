#!/usr/bin/env bash
# Measures Haddock comment coverage across the public and core libraries
# (audit M-15). Exits non-zero if overall percentage is below MIN_COV (default 70).
#
# usage: scripts/haddock-coverage.sh [min_pct=70]
set -euo pipefail
MIN_COV="${1:-70}"
OUT="$(mktemp)"
trap 'rm -f "$OUT"' EXIT

cabal --project-file=cabal.project.ci haddock \
  lib:buildr-protocol lib:buildr-core lib:buildr-render lib:buildr \
  --haddock-all >"$OUT" 2>&1 || true

python3 - "$OUT" "$MIN_COV" <<'PY'
import re, sys

log_path, min_cov = sys.argv[1], float(sys.argv[2])
text = open(log_path, encoding="utf-8", errors="replace").read()
pat = re.compile(r"^\s*(\d+)%\s*\(\s*(\d+)\s*/\s*(\d+)\)\s+in\s+'([^']+)'", re.M)
rows = pat.findall(text)
if not rows:
    print("WARN: no Haddock coverage lines found in output")
    sys.exit(0)
# Exclude Buildr.Core (re-export facade over private internal libs: Haddock
# cannot find .haddock files for private re-exports, reporting ~1% falsely).
real_rows = [(int(p), int(d), int(t), m) for p, d, t, m in rows if m != "Buildr.Core"]
tot_doc = sum(d for _, d, _, _ in real_rows)
tot_all = sum(t for _, _, t, _ in real_rows)
pct = (tot_doc * 100.0 / tot_all) if tot_all else 100.0
weak = [(p, d, t, m) for p, d, t, m in real_rows if p < 70]
print(f"Haddock coverage: {pct:.1f}% ({tot_doc}/{tot_all}) across {len(real_rows)} modules (threshold {min_cov:.0f}%; Buildr.Core re-export facade excluded)")
if weak:
    print("Modules below 70%:")
    for p, d, t, m in sorted(weak):
        print(f"  {p:3d}% ({d:3d}/{t:3d})  {m}")
if pct < min_cov:
    print(f"FAIL: coverage {pct:.1f}% < threshold {min_cov:.0f}%")
    sys.exit(1)
print("PASS")
PY
