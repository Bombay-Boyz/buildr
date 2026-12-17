#!/usr/bin/env bash
# Local CI matrix runner for buildr.
#
# Mirrors .github/workflows/ci.yml on the host machine:
#   Stage 1 (gate): Build & test with the primary GHC (-fdev / -Werror) + E2E smoke test.
#   Stage 2 (runs automatically only if Stage 1 passes):
#     - All installed GHC versions supported by buildr.cabal (base >= 4.20 => GHC 9.10+)
#       targeting the CI series (9.10.x, 9.12.x, plus any newer 9.14.x if installed).
#     - Windows #if defined(mingw32_HOST_OS) branch typecheck via scripts/typecheck-windows.sh.
#     - Linux matrix via Docker containers if Docker daemon is running; otherwise
#       warns and skips Linux cleanly.
#
# Usage:
#   scripts/ci-local.sh [--strict-matrix]
#
# Options:
#   --strict-matrix   Fail if any supported GHC series (9.10, 9.12) or Docker is missing.
set -euo pipefail

cd "$(dirname "$0")/.."
ROOT_DIR=$(pwd)

STRICT_MATRIX=0
for arg in "$@"; do
  case "$arg" in
    --strict-matrix) STRICT_MATRIX=1 ;;
    -h|--help)
      sed -n '2,19p' "$0" | sed 's/^# \{0,1\}//'
      exit 0
      ;;
    *)
      echo "Unknown option: $arg" >&2
      exit 2
      ;;
  esac
done

# Supported GHC series from buildr.cabal (base >= 4.20 => GHC 9.10+) and .github/workflows/ci.yml
SUPPORTED_SERIES=("9.10" "9.12")

RESULTS=()
FAILURES=0
TEMP_DIRS=()

cleanup() {
  for d in "${TEMP_DIRS[@]:-}"; do
    [ -n "$d" ] && [ -d "$d" ] && rm -rf "$d"
  done
}
trap cleanup EXIT INT TERM

record_result() {
  local target="$1" status="$2" detail="$3"
  RESULTS+=("${target}|${status}|${detail}")
  if [ "$status" = "FAIL" ]; then
    FAILURES=$((FAILURES + 1))
  fi
}

find_ghc_for_series() {
  local series="$1"
  local candidates=()
  local dir bin ver

  # Check explicit ghcup binaries and PATH binaries matching ghc-<series>.*
  for dir in "${HOME}/.ghcup/bin" "/opt/homebrew/bin" "/usr/local/bin"; do
    [ -d "$dir" ] || continue
    for bin in "$dir"/ghc-"${series}".*; do
      [ -x "$bin" ] && candidates+=("$bin")
    done
  done

  if command -v ghc >/dev/null 2>&1; then
    candidates+=("$(command -v ghc)")
  fi

  for bin in "${candidates[@]:-}"; do
    [ -x "$bin" ] || continue
    ver=$("$bin" --numeric-version 2>/dev/null || true)
    case "$ver" in
      "${series}".*)
        echo "$bin"
        return 0
        ;;
    esac
  done
  return 1
}

run_smoke_test() {
  local ghc_bin="$1"
  local builddir="$2"
  local buildr_bin wrapper_bin ghc_dir work

  buildr_bin=$(cabal list-bin --builddir="$builddir" buildr)
  wrapper_bin=$(cabal list-bin --builddir="$builddir" buildr-ghc)
  ghc_dir=$(dirname "$ghc_bin")

  work=$(mktemp -d)
  TEMP_DIRS+=("$work")
  mkdir -p "$work/src"

  cat > "$work/demo.cabal" <<'CABAL'
cabal-version: 3.0
name: demo
version: 0.1.0.0
library
  exposed-modules: A B
  hs-source-dirs: src
  build-depends: base
  default-language: Haskell2010
CABAL

  printf 'module A where\na :: Int\na = 1\n' > "$work/src/A.hs"
  printf 'module B where\nimport A\nb :: Int\nb = a + 1\n' > "$work/src/B.hs"

  (
    export PATH="$(dirname "$buildr_bin"):$(dirname "$wrapper_bin"):${ghc_dir}:$PATH"
    cd "$work"

    buildr build --view plain --record trace.jsonl > out.txt 2>&1
    grep -q "Modules: 2 done" out.txt
    ! grep -q "alloc=" out.txt
    tail -1 trace.jsonl | grep -q '"kind":"BuildDone"'

    # Vision B3: no-op build prints exactly 1 line with no terminal escape sequences
    buildr build > noop.txt 2>&1
    [ "$(grep -c . noop.txt)" -eq 1 ]
    grep -q "up to date" noop.txt
    ! grep -q $'\e' noop.txt

    buildr replay trace.jsonl --final > replay.txt

    printf 'module B where\nimport A\nb :: Int\nb = "x"\n' > src/B.hs
    if buildr build --view plain > fail.txt 2>&1; then
      echo "Smoke test expected failure on invalid B.hs, but build succeeded" >&2
      return 1
    fi
    grep -q "1 failed" fail.txt

    for v in graph zen mosaic plain linear; do
      LANG=C LC_ALL=C buildr replay trace.jsonl --view "$v" --final > /dev/null
    done
    LANG=C LC_ALL=C buildr build --view plain > c-locale.txt 2>&1 || true
    ! grep -q "cannot encode" c-locale.txt
  )
}

run_local_ghc() {
  local label="$1"
  local ghc_bin="$2"
  local builddir="$3"
  local ghc_ver

  ghc_ver=$("$ghc_bin" --numeric-version)
  echo ""
  echo "=== [${label}] GHC ${ghc_ver} (${ghc_bin}) ==="

  if ! cabal build all --enable-tests -fdev -w "$ghc_bin" --builddir="$builddir"; then
    record_result "${label} (GHC ${ghc_ver})" "FAIL" "cabal build failed"
    return 1
  fi

  if ! cabal test --test-show-details=direct -fdev -w "$ghc_bin" --builddir="$builddir"; then
    record_result "${label} (GHC ${ghc_ver})" "FAIL" "cabal test failed"
    return 1
  fi

  if ! run_smoke_test "$ghc_bin" "$builddir"; then
    record_result "${label} (GHC ${ghc_ver})" "FAIL" "E2E smoke test failed"
    return 1
  fi

  record_result "${label} (GHC ${ghc_ver})" "PASS" "build (-fdev) + tests + smoke OK"
  return 0
}

# ---------------------------------------------------------------------------
# Stage 1: Primary host GHC gate (must succeed before running matrix)
# ---------------------------------------------------------------------------
if ! command -v cabal >/dev/null 2>&1 || ! command -v ghc >/dev/null 2>&1; then
  echo "ERROR: ghc and cabal must be on PATH." >&2
  exit 1
fi

HOST_OS=$(uname -s)
HOST_ARCH=$(uname -m)
PRIMARY_GHC=$(command -v ghc)
PRIMARY_VER=$("$PRIMARY_GHC" --numeric-version)
PRIMARY_SERIES="${PRIMARY_VER%.*}"

echo "========================================================================"
echo "buildr local CI matrix (${HOST_OS}/${HOST_ARCH}, primary GHC ${PRIMARY_VER})"
echo "========================================================================"
echo "Stage 1: Running primary build, tests (-fdev), and E2E smoke test..."

if ! run_local_ghc "Host primary (${HOST_OS}/${HOST_ARCH})" "$PRIMARY_GHC" "dist-newstyle"; then
  echo ""
  echo "Stage 1 FAILED — aborting remaining CI matrix checks." >&2
  exit 1
fi

echo ""
echo "Stage 1 PASSED. Continuing automatically to remaining CI matrix checks..."

# ---------------------------------------------------------------------------
# Stage 2a: Remaining supported GHC versions on host (from buildr.cabal / ci.yml)
# ---------------------------------------------------------------------------
for series in "${SUPPORTED_SERIES[@]}"; do
  if [ "$series" = "$PRIMARY_SERIES" ]; then
    continue
  fi
  if ghc_bin=$(find_ghc_for_series "$series"); then
    ver=$("$ghc_bin" --numeric-version)
    run_local_ghc "Host matrix (${HOST_OS}/${HOST_ARCH})" "$ghc_bin" "dist-newstyle/ci-ghc-${ver}" || true
  else
    echo ""
    echo "=== [Host matrix (${HOST_OS}/${HOST_ARCH})] GHC ${series}.x ==="
    echo "WARNING: No GHC ${series}.x binary found on PATH or ~/.ghcup/bin; skipping." >&2
    if [ "$STRICT_MATRIX" -eq 1 ]; then
      record_result "Host matrix (${HOST_OS}/${HOST_ARCH}, GHC ${series}.x)" "FAIL" "GHC ${series}.x not installed (--strict-matrix)"
    else
      record_result "Host matrix (${HOST_OS}/${HOST_ARCH}, GHC ${series}.x)" "SKIP" "not installed locally (install via: ghcup install ghc ${series})"
    fi
  fi
done

# ---------------------------------------------------------------------------
# Stage 2b: Windows branch typecheck (stubs) & runtime note
# ---------------------------------------------------------------------------
echo ""
echo "=== [Windows] Type-check mingw32_HOST_OS branches ==="
if scripts/typecheck-windows.sh src/Buildr/Core.hs wrapper/Main.hs app/Main.hs app/CabalMain.hs; then
  record_result "Windows typecheck (Win32 stubs)" "PASS" "scripts/typecheck-windows.sh (-Werror)"
else
  record_result "Windows typecheck (Win32 stubs)" "FAIL" "scripts/typecheck-windows.sh failed"
fi

if [[ "$HOST_OS" == MINGW* || "$HOST_OS" == MSYS* || "$HOST_OS" == CYGWIN* ]]; then
  record_result "Windows runtime" "INFO" "running natively as host"
else
  echo "WARNING: Cannot execute Windows binaries/Named Pipes natively on ${HOST_OS}; Windows runtime tests require Windows CI." >&2
  record_result "Windows runtime" "SKIP" "requires native Windows / GitHub Actions (windows-latest)"
fi

# ---------------------------------------------------------------------------
# Stage 2c: Linux matrix (Docker if daemon is running; otherwise warn & skip)
# ---------------------------------------------------------------------------
echo ""
echo "=== [Linux] Container CI matrix ==="
if [ "$HOST_OS" = "Linux" ]; then
  record_result "Linux matrix" "INFO" "already covered by host run"
elif command -v docker >/dev/null 2>&1 && docker info >/dev/null 2>&1; then
  for series in "${SUPPORTED_SERIES[@]}"; do
    img="haskell:${series}"
    echo "Running Linux container test on ${img}..."
    if docker run --rm -v "${ROOT_DIR}:/workspace" -w /workspace "$img" bash -lc \
      "cabal update && cabal build all --enable-tests -fdev --builddir=dist-newstyle/ci-linux-${series} && cabal test --test-show-details=direct -fdev --builddir=dist-newstyle/ci-linux-${series}"; then
      record_result "Linux Docker (${img})" "PASS" "cabal build + test (-fdev)"
    else
      record_result "Linux Docker (${img})" "FAIL" "container build/test failed"
    fi
  done
else
  echo "WARNING: Docker is not installed or the Docker daemon is not running; skipping Linux CI matrix (GHC ${SUPPORTED_SERIES[*]})." >&2
  if [ "$STRICT_MATRIX" -eq 1 ]; then
    record_result "Linux CI matrix" "FAIL" "Docker daemon unavailable (--strict-matrix)"
  else
    record_result "Linux CI matrix" "SKIP" "Docker daemon not running (skipped with warning)"
  fi
fi

# ---------------------------------------------------------------------------
# Summary
# ---------------------------------------------------------------------------
echo ""
echo "========================================================================"
echo "Local CI Matrix Summary"
echo "========================================================================"
for row in "${RESULTS[@]}"; do
  IFS='|' read -r target status detail <<< "$row"
  printf '  %-42s %-6s %s\n' "$target" "$status" "$detail"
done
echo "========================================================================"

if [ "$FAILURES" -gt 0 ]; then
  echo "RESULT: FAIL (${FAILURES} failure(s))" >&2
  exit 1
fi

echo "RESULT: PASS (all executed checks passed)"
exit 0
