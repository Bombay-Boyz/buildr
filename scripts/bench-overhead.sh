#!/usr/bin/env bash
# Real end-to-end overhead: `cabal build` vs `buildr build` on the same project
# (audit R-02). Three scenarios, N runs each, alternating order, raw samples
# printed so every published figure can be reproduced:
#
#   clean        rm -rf dist-newstyle before each build (dependencies prebuilt)
#   noop         nothing changed since the last build
#   edit         one module touched (a comment appended to the last module)
#
# Budget (B2, restated 2026-11-30 from measured worst cases plus margin; it
# keeps -ddump-timings, the source of every per-module phase time):
#   no-op  <= +0.05 s     one-module edit <= +0.10 s     clean <= +8 %
# The script exits 1 if any scenario is over budget.
#
# usage: scripts/bench-overhead.sh <project-dir> [runs=5] [edit-file]
set -euo pipefail
proj=${1:?project dir}; runs=${2:-5}
cd "$proj"
edit=${3:-$(ls src/*.hs 2>/dev/null | sort | tail -1)}
now() { date +%s.%N; }
median() { printf '%s\n' "$@" | sort -n | awk '{a[NR]=$1} END{print (NR%2)?a[(NR+1)/2]:(a[NR/2]+a[NR/2+1])/2}'; }
run_build() { if [ "$1" = plain ]; then cabal build -v0 >/dev/null; else buildr build --view plain >/dev/null; fi; }
cabal build --only-dependencies -v0 >/dev/null
cp "$edit" "$edit.bench-orig"; trap 'mv "$edit.bench-orig" "$edit"' EXIT
echo "ghc: $(ghc --numeric-version)  cabal: $(cabal --numeric-version)  host: $(uname -sm)  runs: $runs  edit: $edit"
over=0
for scenario in clean noop edit; do
  plain=(); wrapped=()
  for i in $(seq "$runs"); do
    for mode in plain buildr; do
      case $scenario in
        clean) rm -rf dist-newstyle ;;
        noop)  run_build "$mode" ;;                    # warm up to a no-op state first
        edit)  run_build "$mode"; echo "-- bench $i $mode" >> "$edit" ;;
      esac
      t0=$(now); run_build "$mode"; t1=$(now)
      d=$(echo "$t1 - $t0" | bc)
      if [ "$mode" = plain ]; then plain+=("$d"); else wrapped+=("$d"); fi
      echo "  $scenario run $i $mode ${d}s"
    done
  done
  mp=$(median "${plain[@]}"); mw=$(median "${wrapped[@]}")
  delta=$(echo "$mw - $mp" | bc); pct=$(echo "scale=1; ($mw - $mp) * 100 / $mp" | bc)
  case $scenario in
    clean) ok=$(echo "$pct <= 8" | bc) ; budget="+8%" ;;
    noop)  ok=$(echo "$delta <= 0.05" | bc) ; budget="+0.05s" ;;
    edit)  ok=$(echo "$delta <= 0.10" | bc) ; budget="+0.10s" ;;
  esac
  verdict=$([ "$ok" = 1 ] && echo within || echo OVER)
  [ "$ok" = 1 ] || over=1
  echo "$scenario: median plain=${mp}s buildr=${mw}s delta=${delta}s overhead=${pct}% budget ${budget}: ${verdict}"
done
exit $over
