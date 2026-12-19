#!/usr/bin/env bash
# Real end-to-end overhead: `cabal build` vs `buildr build` on the same project
# (audit R-02). Three scenarios, N runs each, alternating order, raw samples
# printed so every published figure can be reproduced:
#
#   clean        rm -rf dist-newstyle before each build (external Cabal store deps prebuilt)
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
# Portable monotonic clock (works on macOS and Linux without GNU date +%N).
now() { python3 -c 'import time; print(f"{time.monotonic():.9f}")'; }
sub_num() { python3 -c 'import sys; print(f"{float(sys.argv[1]) - float(sys.argv[2]):.6f}")' "$1" "$2"; }
pct_num() { python3 -c 'import sys; a, b = float(sys.argv[1]), float(sys.argv[2]); print(f"{((a - b) * 100.0 / b) if b > 0 else 0.0:.1f}")' "$1" "$2"; }
le_num() { python3 -c 'import sys; print(1 if float(sys.argv[1]) <= float(sys.argv[2]) else 0)' "$1" "$2"; }
median() { printf '%s\n' "$@" | sort -n | awk '{a[NR]=$1} END{print (NR%2)?a[(NR+1)/2]:(a[NR/2]+a[NR/2+1])/2}'; }
run_build() { if [ "$1" = plain ]; then cabal build -v0 >/dev/null; else buildr build --view plain >/dev/null; fi; }
# Warm the global Cabal store so `clean` (removing local dist-newstyle) measures
# local project rebuild overhead rather than downloading/building store packages.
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
      d=$(sub_num "$t1" "$t0")
      if [ "$mode" = plain ]; then plain+=("$d"); else wrapped+=("$d"); fi
      echo "  $scenario run $i $mode ${d}s"
    done
  done
  mp=$(median "${plain[@]}"); mw=$(median "${wrapped[@]}")
  delta=$(sub_num "$mw" "$mp"); pct=$(pct_num "$mw" "$mp")
  case $scenario in
    clean) ok=$(le_num "$pct" 8) ; budget="+8%" ;;
    noop)  ok=$(le_num "$delta" 0.05) ; budget="+0.05s" ;;
    edit)  ok=$(le_num "$delta" 0.10) ; budget="+0.10s" ;;
  esac
  verdict=$([ "$ok" = 1 ] && echo within || echo OVER)
  [ "$ok" = 1 ] || over=1
  echo "$scenario: median plain=${mp}s buildr=${mw}s delta=${delta}s overhead=${pct}% budget ${budget}: ${verdict}"
done
exit $over
