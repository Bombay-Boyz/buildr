#!/usr/bin/env bash
# Seed-corpus smoke runner and AFL++ launcher for buildr-fuzz (audit M-13 / §6.3).
# Usage:
#   scripts/run-afl-fuzz.sh --smoke                  # run every seed through buildr-fuzz
#   scripts/run-afl-fuzz.sh [--timeout SECS]         # run AFL++ (if installed), else smoke
set -euo pipefail

MODE="auto"
TIMEOUT_SECS=60
CORPUS_DIR=""
OUT_DIR=""

while [[ $# -gt 0 ]]; do
  case "$1" in
    --smoke)
      MODE="smoke"
      shift
      ;;
    --timeout)
      TIMEOUT_SECS="$2"
      shift 2
      ;;
    --corpus)
      CORPUS_DIR="$2"
      shift 2
      ;;
    --out)
      OUT_DIR="$2"
      shift 2
      ;;
    *)
      echo "usage: $0 [--smoke] [--timeout SECS] [--corpus DIR] [--out DIR]" >&2
      exit 2
      ;;
  esac
done

PROJECT_FILE="${BUILDR_PROJECT_FILE:-cabal.project.ci}"
cabal --project-file="$PROJECT_FILE" build exe:buildr-fuzz -ffuzz
FUZZ_BIN="$(cabal --project-file="$PROJECT_FILE" list-bin exe:buildr-fuzz -ffuzz)"

TMP_ROOT=""
cleanup() {
  if [[ -n "$TMP_ROOT" && -d "$TMP_ROOT" ]]; then
    rm -rf "$TMP_ROOT"
  fi
}
trap cleanup EXIT

if [[ -z "$CORPUS_DIR" ]]; then
  TMP_ROOT="$(mktemp -d)"
  CORPUS_DIR="$TMP_ROOT/in"
  OUT_DIR="${OUT_DIR:-$TMP_ROOT/out}"
fi
mkdir -p "$CORPUS_DIR"

# Seed from real GHC fixtures, Event Protocol traces, and adversarial edge cases.
for f in \
  fixtures/ghc/9.10.3/compiling.txt \
  fixtures/ghc/9.10.3/timings.txt \
  fixtures/ghc/9.10.3/diagnostics.jsonl \
  fixtures/ghc/9.14.1/compiling.txt \
  fixtures/ghc/9.14.1/timings.txt \
  fixtures/ghc/9.14.1/diagnostics.jsonl \
  fixtures/dashboard/malformed-stream.jsonl \
  examples/demo/single/events/*.jsonl; do
  if [[ -f "$f" ]]; then
    cp "$f" "$CORPUS_DIR/$(echo "$f" | tr '/' '_')"
  fi
done
printf '' > "$CORPUS_DIR/empty"
printf '{}\n{"v":1,"seq":1,"kind":"BuildDone"}\n' > "$CORPUS_DIR/json-partial"
printf '{"severity":"Future","message":["\x1b]52;c;abcd\x07"]}\n' > "$CORPUS_DIR/ansi-esc"
printf '\xff\xfe\x00\x9b[2Jalloc=abc time=NaN\n' > "$CORPUS_DIR/invalid-utf8-timing"

# Always run the deterministic seed corpus through buildr-fuzz first.
count=0
for seed in "$CORPUS_DIR"/*; do
  "$FUZZ_BIN" < "$seed"
  count=$((count + 1))
done
echo "PASS [fuzz-smoke]: $count seed files processed with 0 crashes"

if [[ "$MODE" == "smoke" ]]; then
  exit 0
fi

if ! command -v afl-fuzz >/dev/null 2>&1; then
  echo "INFO: afl-fuzz not installed; completed seed corpus smoke check only."
  echo "      Install AFL++ (e.g. apt install afl++) and re-run to launch fuzzing."
  exit 0
fi

mkdir -p "$OUT_DIR"
# GHC binaries are non-AFL-instrumented; run in AFL++ non-instrumented (-n) mode
# so AFL++ drives mutational fuzzing without requiring LLVM edge instrumentation.
AFL_SKIP_CPUFREQ=1 AFL_NO_UI=1 afl-fuzz -n -V "$TIMEOUT_SECS" -i "$CORPUS_DIR" -o "$OUT_DIR" -- "$FUZZ_BIN"
echo "PASS [afl-fuzz]: finished ${TIMEOUT_SECS}s campaign in $OUT_DIR"
