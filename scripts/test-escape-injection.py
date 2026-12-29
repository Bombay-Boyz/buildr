#!/usr/bin/env python3
"""End-to-end terminal escape-sequence injection test.

Compiles a temporary Haskell project whose {-# WARNING #-} pragma embeds:
  * OSC 52 clipboard write (ESC ] 52 ; c ; ... BEL)
  * OSC 0 window title change (ESC ] 0 ; pwned BEL)
  * CSI clear-screen and cursor-up (ESC [ 2 J, ESC [ 1 A)

Asserts none of those raw dangerous sequences survive on stdout or stderr when
forwarded through `buildr build`, while the build itself completes cleanly.

Usage: python3 scripts/test-escape-injection.py
Requires `buildr`, `buildr-ghc`, `cabal`, and `ghc` on PATH.
"""
import json
import os
import shutil
import subprocess
import sys
import tempfile


def main():
    work = tempfile.mkdtemp(prefix="buildr-esc-inj-")
    try:
        src_dir = os.path.join(work, "src")
        os.makedirs(src_dir, exist_ok=True)
        with open(os.path.join(work, "esc-inj.cabal"), "w", encoding="utf-8") as f:
            f.write(
                """cabal-version: 3.0
name: esc-inj
version: 0.1.0.0
library
  exposed-modules: Evil Use
  hs-source-dirs: src
  build-depends: base
  default-language: Haskell2010
"""
            )
        # Embed real ESC/BEL, UTF-8 C1 (U+009B, U+009C), and bidi override (U+202E)
        # inside a GHC WARNING pragma triggered by Use importing Evil (R-H23).
        evil_src = (
            "module Evil (val) where\n"
            "{-# WARNING val \"hello \\x1b]52;c;ZXZpbA==\\x07 \\x1b]0;pwned\\x07 \\x1b[2J \\x1b[1A \\x9b\\&2J \\x9c \\x202E world\" #-}\n"
            "val :: Int\n"
            "val = 42\n"
        )
        use_src = "module Use (used) where\nimport Evil (val)\nused :: Int\nused = val\n"
        with open(os.path.join(src_dir, "Evil.hs"), "w", encoding="utf-8") as f:
            f.write(evil_src)
        with open(os.path.join(src_dir, "Use.hs"), "w", encoding="utf-8") as f:
            f.write(use_src)

        trace = os.path.join(work, "trace.jsonl")
        env = dict(os.environ)
        env["NO_COLOR"] = "1"
        res = subprocess.run(
            ["buildr", "build", "--no-wait", "--view", "plain", "--record", trace],
            cwd=work,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            env=env,
            timeout=120,
        )
        combined = res.stdout + res.stderr
        forbidden = [
            b"\x1b]52",
            b"\x1b]0;",
            b"\x1b[2J",
            b"\x1b[1A",
            b"\x9b",
            b"\xc2\x9b",
            b"\xc2\x9c",
            b"\xe2\x80\xae",
        ]
        leaked = [seq for seq in forbidden if seq in combined]
        if res.returncode != 0:
            print(f"FAIL: buildr build exited {res.returncode}")
            print(res.stderr.decode("utf-8", errors="replace")[:500])
            return 1
        if leaked:
            print(f"FAIL: dangerous escape sequences leaked: {leaked!r}")
            return 1
        with open(trace, encoding="utf-8") as f:
            lines = [json.loads(l) for l in f if l.strip()]
        diag_count = sum(1 for ev in lines if ev.get("kind") == "Diagnostic")
        if diag_count < 1:
            print(f"FAIL: expected >= 1 Diagnostic event so warning actually ran, got {diag_count}")
            return 1
        if not lines or lines[-1].get("kind") != "BuildDone" or lines[-1].get("outcome") != "BuildSuccess":
            print(f"FAIL: unexpected trace ending: {lines[-1] if lines else 'empty'}")
            return 1
        print(f"PASS: escape-sequence injection blocked (0/{len(forbidden)} sequences leaked; {diag_count} diag(s); {len(lines)} events)")
        return 0
    finally:
        shutil.rmtree(work, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
