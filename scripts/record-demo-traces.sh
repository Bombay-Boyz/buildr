#!/usr/bin/env bash
# Re-records every demo trace under examples/ from real builds of the demo
# projects with the current buildr (2026-11-30: replaced hand-written traces).
# The failure traces come from real compile errors injected for the
# recording and reverted afterwards:
#   single: `JobId (42 :: Int)` in Demo.Types (an Int where Text is expected)
#   multi:  Core.Id stops exporting EntityId, so core-types fails and the five
#           packages that depend on it are not built
# usage: scripts/record-demo-traces.sh   (from a clean git checkout)
set -euo pipefail
cd "$(dirname "$0")/.."
S=examples/demo/single; M=examples/demo/multi
TYPES="$S/src/Demo/Types.hs"
CORE_ID="$M/packages/core-types/src/Core/Id.hs"

# Refuse to run if target files have uncommitted edits (audit F-32).
if ! git diff --quiet -- "$TYPES" "$CORE_ID" || ! git diff --cached --quiet -- "$TYPES" "$CORE_ID"; then
  echo "error: target files have uncommitted edits ($TYPES, $CORE_ID); commit or stash first." >&2
  exit 1
fi

BACKUP_DIR="$(mktemp -d)"
cp "$TYPES" "$BACKUP_DIR/Types.hs"
cp "$CORE_ID" "$BACKUP_DIR/Id.hs"
cleanup() {
  cp "$BACKUP_DIR/Types.hs" "$TYPES" 2>/dev/null || true
  cp "$BACKUP_DIR/Id.hs" "$CORE_ID" 2>/dev/null || true
  rm -rf "$BACKUP_DIR"
}
trap cleanup EXIT INT TERM

B=$(cabal list-bin buildr)
export PATH="$(dirname "$B"):$(dirname "$(cabal list-bin buildr-ghc)"):$PATH"
rec() { # dir target trace
  ( cd "$1" && rm -rf dist-newstyle && rm -f "$3" && buildr build $2 --view plain --record "$3" > "${TMPDIR:-/tmp}/rec-$(basename "$3").out" 2>&1 || true
    rm -rf dist-newstyle )
  echo "$3: $(grep -c . "$1/$3") events | $(grep Modules: "${TMPDIR:-/tmp}/rec-$(basename "$3").out")"
}
rec "$S" "" events/clean-build.jsonl
printf '\n-- demo failure (recorded): an Int where Text is expected\ndefaultJobId :: JobId\ndefaultJobId = JobId (42 :: Int)\n' >> "$TYPES"
rec "$S" "" events/failure-build.jsonl
cp "$BACKUP_DIR/Types.hs" "$TYPES"

rec "$M" all events/multi-clean.jsonl
python3 - "$CORE_ID" <<'PY'
import sys
p = sys.argv[1]
with open(p, "r", encoding="utf-8") as f:
    lines = f.readlines()
out = []
for line in lines:
    if line.rstrip("\n") == "  ( EntityId (..)":
        out.append("  ( mkEntityId\n")
    elif line.rstrip("\n") == "  , mkEntityId":
        continue
    else:
        out.append(line)
with open(p, "w", encoding="utf-8") as f:
    f.writelines(out)
PY
rec "$M" all events/multi-failure.jsonl
cp "$BACKUP_DIR/Id.hs" "$CORE_ID"

cp "$S/events/clean-build.jsonl" examples/demo-project/events/clean-build.jsonl
cp "$S/events/failure-build.jsonl" examples/demo-project/events/failure-build.jsonl
git status --porcelain examples
