#!/usr/bin/env bash
# Re-records every demo trace under examples/ from real builds of the demo
# projects with the current buildr (2026-11-30: replaced hand-written traces).
# The failure traces come from real compile errors injected for the
# recording and reverted afterwards:
#   single: `JobId (42 :: Int)` in Demo.Types (an Int where Text is expected)
#   multi:  Core.Id stops exporting EntityId, so core-types fails and the five
#           packages that depend on it are not built
# usage: scripts/record-demo-traces.sh   (from a clean git checkout)
set -e
cd "$(dirname "$0")/.."
B=$(cabal list-bin buildr); export PATH=$(dirname $B):$(dirname $(cabal list-bin buildr-ghc)):$PATH
rec() { # dir target trace
  ( cd "$1" && rm -rf dist-newstyle && rm -f "$3" && buildr build $2 --view plain --record "$3" > "${TMPDIR:-/tmp}/rec-$(basename $3).out" 2>&1 || true
    rm -rf dist-newstyle )
  echo "$3: $(grep -c . "$1/$3") events | $(grep Modules: "${TMPDIR:-/tmp}/rec-$(basename $3).out")"
}
S=examples/demo/single; M=examples/demo/multi
rec $S "" events/clean-build.jsonl
printf '\n-- demo failure (recorded): an Int where Text is expected\ndefaultJobId :: JobId\ndefaultJobId = JobId (42 :: Int)\n' >> $S/src/Demo/Types.hs
rec $S "" events/failure-build.jsonl
git checkout -- $S/src/Demo/Types.hs
rec $M all events/multi-clean.jsonl
sed -i '/^  ( EntityId (..)$/c\  ( mkEntityId' $M/packages/core-types/src/Core/Id.hs
sed -i '/^  , mkEntityId$/d' $M/packages/core-types/src/Core/Id.hs
rec $M all events/multi-failure.jsonl
git checkout -- $M/packages/core-types/src/Core/Id.hs
cp $S/events/clean-build.jsonl examples/demo-project/events/clean-build.jsonl
cp $S/events/failure-build.jsonl examples/demo-project/events/failure-build.jsonl
git status --porcelain examples
