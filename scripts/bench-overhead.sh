#!/usr/bin/env bash
# Real end-to-end build overhead: `cabal build` vs `buildr build` on the same
# project, clean builds, alternating order, N runs each. Prints raw samples and
# medians so the number in README can be reproduced (audit R-02).
#
# usage: scripts/bench-overhead.sh <project-dir> [runs=5]
set -euo pipefail
proj=${1:?project dir}; runs=${2:-5}
cd "$proj"
now() { date +%s.%N; }
plain=(); wrapped=()
for i in $(seq "$runs"); do
  for mode in plain buildr; do
    rm -rf dist-newstyle
    cabal build --only-dependencies -v0 >/dev/null   # deps are not part of the measurement
    t0=$(now)
    if [ "$mode" = plain ]; then cabal build -v0 >/dev/null; else buildr build --view plain >/dev/null; fi
    t1=$(now)
    d=$(echo "$t1 - $t0" | bc)
    [ "$mode" = plain ] && plain+=("$d") || wrapped+=("$d")
    echo "run $i $mode ${d}s"
  done
done
median() { printf '%s\n' "$@" | sort -n | awk '{a[NR]=$1} END{print (NR%2)?a[(NR+1)/2]:(a[NR/2]+a[NR/2+1])/2}'; }
mp=$(median "${plain[@]}"); mw=$(median "${wrapped[@]}")
echo "---"
echo "ghc: $(ghc --numeric-version)  cabal: $(cabal --numeric-version)  host: $(uname -sm)  runs: $runs"
echo "median plain=${mp}s buildr=${mw}s overhead=$(echo "scale=2; ($mw - $mp) * 100 / $mp" | bc)%"
