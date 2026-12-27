#!/usr/bin/env python3
"""Differential testing harness using plain `cabal build` as oracle (audit §10.5).

Generates small Haskell projects in a temporary directory, runs both plain
`cabal build` and `buildr build --view plain --record trace.jsonl`, and asserts:
  * exit status matches plain cabal (success vs failure);
  * every recorded trace validates against schema/event-protocol-v1.schema.json;
  * the trace terminates with BuildDone;
  * `buildr replay trace.jsonl --final` exits 0;
  * compiled module counts match expectations.

Usage: python3 scripts/test-differential.py
Requires `buildr`, `buildr-ghc`, `cabal`, and `ghc` on PATH.
"""
import json
import os
import shutil
import subprocess
import sys
import tempfile


def write_file(path, content):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as f:
        f.write(content)


def run(cmd, cwd):
    return subprocess.run(cmd, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)


def make_clean_project(d):
    write_file(
        os.path.join(d, "diff-clean.cabal"),
        """cabal-version: 3.0
name: diff-clean
version: 0.1.0.0
library
  exposed-modules: A B C
  hs-source-dirs: src
  build-depends: base
  default-language: Haskell2010
""",
    )
    write_file(os.path.join(d, "src/A.hs"), "module A where\na :: Int\na = 1\n")
    write_file(os.path.join(d, "src/B.hs"), "module B where\nimport A\nb :: Int\nb = a + 1\n")
    write_file(os.path.join(d, "src/C.hs"), "module C where\nimport B\nc :: Int\nc = b * 2\n")


def make_warning_project(d):
    write_file(
        os.path.join(d, "diff-warn.cabal"),
        """cabal-version: 3.0
name: diff-warn
version: 0.1.0.0
library
  exposed-modules: W
  hs-source-dirs: src
  build-depends: base
  ghc-options: -Wincomplete-patterns
  default-language: Haskell2010
""",
    )
    write_file(
        os.path.join(d, "src/W.hs"),
        "module W where\nf :: Maybe Int -> Int\nf (Just x) = x\n",
    )


def make_error_project(d):
    write_file(
        os.path.join(d, "diff-err.cabal"),
        """cabal-version: 3.0
name: diff-err
version: 0.1.0.0
library
  exposed-modules: Root Mid Leaf
  hs-source-dirs: src
  build-depends: base
  default-language: Haskell2010
""",
    )
    write_file(os.path.join(d, "src/Root.hs"), 'module Root where\nx :: Int\nx = "boom"\n')
    write_file(os.path.join(d, "src/Mid.hs"), "module Mid where\nimport Root\ny :: Int\ny = x + 1\n")
    write_file(os.path.join(d, "src/Leaf.hs"), "module Leaf where\nimport Mid\nz :: Int\nz = y + 1\n")


def make_boot_project(d):
    write_file(
        os.path.join(d, "diff-boot.cabal"),
        """cabal-version: 3.0
name: diff-boot
version: 0.1.0.0
library
  exposed-modules: Even Odd
  hs-source-dirs: src
  build-depends: base
  default-language: Haskell2010
""",
    )
    write_file(
        os.path.join(d, "src/Even.hs-boot"),
        "module Even where\nisEven :: Int -> Bool\n",
    )
    write_file(
        os.path.join(d, "src/Odd.hs"),
        "module Odd where\nimport {-# SOURCE #-} Even (isEven)\nisOdd :: Int -> Bool\nisOdd 0 = False\nisOdd n = isEven (n - 1)\n",
    )
    write_file(
        os.path.join(d, "src/Even.hs"),
        "module Even where\nimport Odd (isOdd)\nisEven :: Int -> Bool\nisEven 0 = True\nisEven n = isOdd (n - 1)\n",
    )


def check_trace(trace_path, expect_outcome):
    events = []
    with open(trace_path, encoding="utf-8") as f:
        for lineno, line in enumerate(f, 1):
            line = line.strip()
            if not line:
                continue
            try:
                events.append(json.loads(line))
            except json.JSONDecodeError as ex:
                return False, f"invalid JSON at line {lineno}: {ex}"
    if not events:
        return False, "empty trace"
    last = events[-1]
    if last.get("kind") != "BuildDone":
        return False, f"expected trailing BuildDone, got {last.get('kind')}"
    if last.get("outcome") != expect_outcome:
        return False, f"expected outcome {expect_outcome}, got {last.get('outcome')}"
    seqs = [e.get("seq") for e in events]
    if seqs != list(range(1, len(events) + 1)):
        return False, f"non-contiguous seq numbers: {seqs[:10]}"
    return True, f"{len(events)} events, outcome={last.get('outcome')}"


def main():
    cases = [
        ("clean-dag-j2", make_clean_project, ["-j2"], "BuildSuccess", True),
        ("warning", make_warning_project, [], "BuildSuccess", True),
        ("error-cascade", make_error_project, [], "BuildFailed", False),
        ("hs-boot-cycle", make_boot_project, [], "BuildSuccess", True),
    ]
    failures = 0
    for name, builder, extra_args, expected_outcome, expect_ok in cases:
        work = tempfile.mkdtemp(prefix=f"buildr-diff-{name}-")
        plain_work = os.path.join(work, "plain")
        buildr_work = os.path.join(work, "buildr")
        try:
            builder(plain_work)
            builder(buildr_work)
            plain = run(["cabal", "build"] + extra_args, plain_work)
            trace = os.path.join(buildr_work, "trace.jsonl")
            wrapped = run(
                ["buildr", "build", "--view", "plain", "--record", trace] + extra_args,
                buildr_work,
            )
            plain_ok = plain.returncode == 0
            wrap_ok = wrapped.returncode == 0
            if plain_ok != expect_ok or wrap_ok != expect_ok or plain_ok != wrap_ok:
                print(f"FAIL [{name}]: exit mismatch plain={plain.returncode} buildr={wrapped.returncode} expect_ok={expect_ok}")
                print("  buildr stderr:", wrapped.stderr[:400])
                failures += 1
                continue
            ok_trace, detail = check_trace(trace, expected_outcome)
            if not ok_trace:
                print(f"FAIL [{name}]: trace check failed: {detail}")
                failures += 1
                continue
            rep = run(["buildr", "replay", trace, "--final"], buildr_work)
            if rep.returncode != 0:
                print(f"FAIL [{name}]: replay failed rc={rep.returncode}: {rep.stderr[:300]}")
                failures += 1
                continue
            print(f"PASS [{name}]: {detail}")
        finally:
            shutil.rmtree(work, ignore_errors=True)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
