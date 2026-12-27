#!/usr/bin/env bash
# Linux-only fault-injection tests for buildr (audit M-13 / §6.3):
#   1. /dev/full (ENOSPC) on --record trace output.
#   2. LD_PRELOAD fsync()-failure shim (EIO) proving atomic persistence keeps
#      pre-existing valid cache files byte-identical.
#
# Safely skips (exit 0) on non-Linux hosts.
set -euo pipefail

if [[ "$(uname -s)" != "Linux" ]]; then
  echo "SKIP [linux-faults]: host OS is $(uname -s), not Linux"
  exit 0
fi

TMP="$(mktemp -d -t buildr-linux-faults-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT

# Tiny fake cabal that exits 0 immediately so we isolate buildr's I/O paths.
mkdir -p "$TMP/fake-bin"
cat >"$TMP/fake-bin/cabal" <<'EOF'
#!/usr/bin/env bash
exit 0
EOF
chmod +x "$TMP/fake-bin/cabal"

# 1. /dev/full (ENOSPC) on --record
set +e
OUT="$(PATH="$TMP/fake-bin:$PATH" buildr build --view plain --record /dev/full 2>&1)"
RC=$?
set -e
if [[ "$RC" -eq 0 ]]; then
  # Some environments may skip writing if no events failed; verify stderr or non-zero.
  echo "FAIL [dev-full]: expected non-zero rc writing --record /dev/full, got 0"
  echo "$OUT"
  exit 1
fi
echo "PASS [dev-full]: buildr --record /dev/full failed cleanly (rc=$RC)"

# 2. LD_PRELOAD fsync-failure shim (EIO)
cat >"$TMP/fail_fsync.c" <<'EOF'
#include <errno.h>
int fsync(int fd) {
    (void)fd;
    errno = EIO;
    return -1;
}
EOF
cc -shared -fPIC -O2 "$TMP/fail_fsync.c" -o "$TMP/fail_fsync.so"

XDG_CACHE="$TMP/cache"
mkdir -p "$XDG_CACHE/buildr"
HIST="$XDG_CACHE/buildr/history.json"
SUMM="$XDG_CACHE/buildr/summary.json"
printf '%s\n' '{"hcFormat":1,"hcEntries":{}}' >"$HIST"
printf '%s\n' '{}' >"$SUMM"
cp "$HIST" "$TMP/hist.before"
cp "$SUMM" "$TMP/summ.before"

set +e
XDG_CACHE_HOME="$XDG_CACHE" LD_PRELOAD="$TMP/fail_fsync.so" \
  PATH="$TMP/fake-bin:$PATH" \
  buildr build --view plain >"$TMP/fsync.out" 2>&1
RC_FSYNC=$?
set -e

cmp -s "$HIST" "$TMP/hist.before" || {
  echo "FAIL [fsync-eio]: history.json was mutated/corrupted under fsync EIO"
  exit 1
}
cmp -s "$SUMM" "$TMP/summ.before" || {
  echo "FAIL [fsync-eio]: summary.json was mutated/corrupted under fsync EIO"
  exit 1
}
echo "PASS [fsync-eio]: pre-existing valid cache files remained byte-identical (rc=$RC_FSYNC)"
