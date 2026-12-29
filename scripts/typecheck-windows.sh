#!/usr/bin/env bash
# Type-checks the Windows (#if mingw32_HOST_OS) branches on Linux/macOS against
# type-only stubs of Win32 (scripts/win32-stub, signatures copied from the
# Win32-2.14 docs), with the project's own -Werror flags. Catches API and
# type errors; it does not link or run anything. Real check: Windows CI.
# usage: scripts/typecheck-windows.sh src/Buildr/Core.hs wrapper/Main.hs app/Main.hs
set -euo pipefail
cd "$(dirname "$0")/.."
WFLAGS=()
while IFS= read -r fl; do
  [ -n "$fl" ] && WFLAGS+=("$fl")
done < <(sed -n '/^common warnings/,/default-language/p' buildr.cabal | grep -o '\-W[A-Za-z=-]*' | grep -vE '^-(Wmissing-home-modules|Wunused-packages)$')
# one file per invocation: the executables all define module Main
for f in "$@"; do
  echo "type-checking $f as Windows"
  cabal --project-file=cabal.project.ci exec -- ghc -fno-code -fforce-recomp -XGHC2021 -XDerivingStrategies -XStrictData -XBangPatterns -XLambdaCase -XOverloadedStrings "${WFLAGS[@]}" \
    -Dmingw32_HOST_OS=1 -package toml-reader -package random -iscripts/win32-stub -isrc-protocol -isrc-core -isrc-render -isrc-ipc -isrc-windows -isrc-cli -isrc -outputdir dist-newstyle/wincheck "$f"
done
echo "Windows type-check: OK"
