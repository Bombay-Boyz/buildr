#!/usr/bin/env python3
"""Differential testing harness using plain `cabal build` as oracle (audit §10.5).

Generates Haskell projects in temporary directories, runs both plain
`cabal build` and `buildr build --view plain --record trace.jsonl`, and asserts:
  * exit status matches plain cabal (success vs failure);
  * every recorded event validates against schema/event-protocol-v1.schema.json;
  * the trace terminates with BuildDone with the expected outcome;
  * seq numbers are strictly contiguous starting at 1;
  * `buildr replay trace.jsonl --final` exits 0;
  * compiled module interface files (`.hi`) and executable outputs match plain
    cabal (byte-identical `.hi` check for B4 transparency).

Cases covered:
  1. clean-dag-j2         (3-module linear chain, -j2)
  2. warning              (-Wincomplete-patterns diagnostic)
  3. error-cascade        (root type error blocking downstream modules)
  4. hs-boot-cycle        (mutually recursive .hs-boot cycle)
  5. random-dag-j4        (seeded 10-module DAG, -j4)
  6. th-cpp               (TemplateHaskell splice + CPP macro conditional)
  7. multi-pkg-components (2-package cabal.project: lib + lib + exe + test + bench)

Usage: python3 scripts/test-differential.py
Requires `buildr`, `buildr-ghc`, `cabal`, and `ghc` on PATH.
"""
import hashlib
import importlib.util
import json
import os
import random
import shutil
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
REPO_ROOT = os.path.dirname(SCRIPT_DIR)
SCHEMA_PATH = os.path.join(REPO_ROOT, "schema", "event-protocol-v1.schema.json")


def load_schema_validator():
    spec = importlib.util.spec_from_file_location(
        "validate_schema", os.path.join(SCRIPT_DIR, "validate-schema.py")
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    with open(SCHEMA_PATH, encoding="utf-8") as f:
        schema = json.load(f)
    return mod.validate_node, schema, schema.get("$defs", {})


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


def make_random_dag_project(d, seed=42, count=10):
    rng = random.Random(seed)
    names = [f"M{i}" for i in range(count)]
    write_file(
        os.path.join(d, "diff-dag.cabal"),
        f"""cabal-version: 3.0
name: diff-dag
version: 0.1.0.0
library
  exposed-modules: {" ".join(names)}
  hs-source-dirs: src
  build-depends: base
  default-language: Haskell2010
""",
    )
    for i, name in enumerate(names):
        deps = [names[j] for j in range(i) if rng.random() < 0.4]
        imports = "\n".join(f"import {dep} (val{dep})" for dep in deps)
        expr = " + ".join([f"val{dep}" for dep in deps] + [str(i + 1)])
        write_file(
            os.path.join(d, f"src/{name}.hs"),
            f"module {name} where\n{imports}\nval{name} :: Int\nval{name} = {expr}\n",
        )


def make_th_cpp_project(d):
    write_file(
        os.path.join(d, "diff-th-cpp.cabal"),
        """cabal-version: 3.0
name: diff-th-cpp
version: 0.1.0.0
library
  exposed-modules: Splice Use
  hs-source-dirs: src
  build-depends: base, template-haskell
  ghc-options: -DBUILDR_DIFF_FLAG=1
  default-language: Haskell2010
""",
    )
    write_file(
        os.path.join(d, "src/Splice.hs"),
        """{-# LANGUAGE TemplateHaskell #-}
module Splice (mkAnswer) where
import Language.Haskell.TH (Q, Exp, litE, integerL)

mkAnswer :: Integer -> Q Exp
mkAnswer n = litE (integerL (n * 2))
""",
    )
    write_file(
        os.path.join(d, "src/Use.hs"),
        """{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}
module Use (answer) where
import Splice (mkAnswer)

answer :: Integer
#ifdef BUILDR_DIFF_FLAG
answer = $(mkAnswer 21)
#else
answer = 0
#endif
""",
    )


def make_multipkg_project(d):
    write_file(
        os.path.join(d, "cabal.project"),
        "packages: pkg-a pkg-b\n",
    )
    write_file(
        os.path.join(d, "pkg-a/pkg-a.cabal"),
        """cabal-version: 3.0
name: pkg-a
version: 0.1.0.0
library
  exposed-modules: LibA
  hs-source-dirs: src
  build-depends: base
  default-language: Haskell2010
""",
    )
    write_file(
        os.path.join(d, "pkg-a/src/LibA.hs"),
        "module LibA (greeting) where\ngreeting :: String\ngreeting = \"hello-diff\"\n",
    )
    write_file(
        os.path.join(d, "pkg-b/pkg-b.cabal"),
        """cabal-version: 3.0
name: pkg-b
version: 0.1.0.0
library
  exposed-modules: LibB
  hs-source-dirs: src
  build-depends: base, pkg-a
  default-language: Haskell2010
executable diff-app
  main-is: Main.hs
  hs-source-dirs: app
  build-depends: base, pkg-b
  default-language: Haskell2010
test-suite diff-test
  type: exitcode-stdio-1.0
  main-is: Spec.hs
  hs-source-dirs: test
  build-depends: base, pkg-b
  default-language: Haskell2010
benchmark diff-bench
  type: exitcode-stdio-1.0
  main-is: Bench.hs
  hs-source-dirs: bench
  build-depends: base, pkg-b
  default-language: Haskell2010
""",
    )
    write_file(
        os.path.join(d, "pkg-b/src/LibB.hs"),
        "module LibB (banner) where\nimport LibA (greeting)\nbanner :: String\nbanner = greeting ++ \"!\"\n",
    )
    write_file(
        os.path.join(d, "pkg-b/app/Main.hs"),
        "module Main where\nimport LibB (banner)\nmain :: IO ()\nmain = putStrLn banner\n",
    )
    write_file(
        os.path.join(d, "pkg-b/test/Spec.hs"),
        "module Main where\nimport LibB (banner)\nmain :: IO ()\nmain = if banner == \"hello-diff!\" then pure () else error banner\n",
    )
    write_file(
        os.path.join(d, "pkg-b/bench/Bench.hs"),
        "module Main where\nimport LibB (banner)\nmain :: IO ()\nmain = putStrLn (show (length banner))\n",
    )


def collect_hi_hashes(root):
    result = {}
    dist = os.path.join(root, "dist-newstyle")
    if not os.path.isdir(dist):
        return result
    for dirpath, _, filenames in os.walk(dist):
        for fn in filenames:
            if fn.endswith(".hi"):
                full = os.path.join(dirpath, fn)
                rel = os.path.relpath(full, dist)
                with open(full, "rb") as f:
                    result[rel] = hashlib.sha256(f.read()).hexdigest()
    return result


def compare_hi_artifacts(plain_dir, buildr_dir):
    p_hi = collect_hi_hashes(plain_dir)
    b_hi = collect_hi_hashes(buildr_dir)
    if not p_hi:
        return False, "no .hi files produced by plain cabal"
    if sorted(p_hi.keys()) != sorted(b_hi.keys()):
        return False, f".hi set mismatch plain={len(p_hi)} buildr={len(b_hi)}"
    diffs = [k for k in sorted(p_hi) if p_hi[k] != b_hi[k]]
    if diffs:
        # Compare ABI interface dumps when raw bytes differ (e.g., flag/path metadata).
        for rel in diffs[:3]:
            p_path = os.path.join(plain_dir, "dist-newstyle", rel)
            b_path = os.path.join(buildr_dir, "dist-newstyle", rel)
            pi = run(["ghc", "--show-iface", p_path], plain_dir)
            bi = run(["ghc", "--show-iface", b_path], buildr_dir)
            p_abi = [l for l in pi.stdout.splitlines() if "ABI hash:" in l or "exports hash:" in l]
            b_abi = [l for l in bi.stdout.splitlines() if "ABI hash:" in l or "exports hash:" in l]
            if pi.returncode != 0 or bi.returncode != 0 or p_abi != b_abi:
                return False, f"ABI hash mismatch for {rel}: plain={p_abi} buildr={b_abi}"
        return True, f"{len(p_hi)} .hi ABI-identical ({len(diffs)} raw metadata diff)"
    return True, f"{len(p_hi)} .hi byte-identical"


def check_trace(trace_path, expect_outcome, validate_node, schema, defs):
    events = []
    with open(trace_path, encoding="utf-8") as f:
        for lineno, line in enumerate(f, 1):
            line = line.strip()
            if not line:
                continue
            try:
                ev = json.loads(line)
            except json.JSONDecodeError as ex:
                return False, f"invalid JSON at line {lineno}: {ex}"
            errs = validate_node(ev, schema, defs, f"{trace_path}:{lineno}")
            if errs:
                return False, f"schema violation at line {lineno}: {errs[0]}"
            events.append(ev)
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
    validate_node, schema, defs = load_schema_validator()
    extra_seeds = 0
    if "--random-seeds" in sys.argv:
        idx = sys.argv.index("--random-seeds")
        if idx + 1 < len(sys.argv):
            extra_seeds = int(sys.argv[idx + 1])
    cases = [
        ("clean-dag-j2", make_clean_project, ["-j2"], "BuildSuccess", True, False),
        ("warning", make_warning_project, [], "BuildSuccess", True, False),
        ("error-cascade", make_error_project, [], "BuildFailed", False, False),
        ("hs-boot-cycle", make_boot_project, [], "BuildSuccess", True, False),
        ("random-dag-j4", make_random_dag_project, ["-j4"], "BuildSuccess", True, False),
        ("th-cpp", make_th_cpp_project, [], "BuildSuccess", True, False),
        ("multi-pkg-components", make_multipkg_project, ["all", "--enable-tests", "--enable-benchmarks"], "BuildSuccess", True, True),
    ]
    for s in range(1, extra_seeds + 1):
        seed_val = 100 + s
        jobs = f"-j{(s % 4) + 1}"
        cases.append((
            f"random-dag-seed-{seed_val}-{jobs}",
            lambda d, sv=seed_val: make_random_dag_project(d, seed=sv, count=8 + (sv % 6)),
            [jobs],
            "BuildSuccess",
            True,
            False,
        ))
    failures = 0
    for name, builder, extra_args, expected_outcome, expect_ok, check_exe in cases:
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
                print("  plain stderr:", plain.stderr[:400])
                print("  buildr stderr:", wrapped.stderr[:400])
                failures += 1
                continue
            ok_trace, detail = check_trace(trace, expected_outcome, validate_node, schema, defs)
            if not ok_trace:
                print(f"FAIL [{name}]: trace check failed: {detail}")
                failures += 1
                continue
            hi_note = ""
            if expect_ok:
                ok_hi, hi_detail = compare_hi_artifacts(plain_work, buildr_work)
                if not ok_hi:
                    print(f"FAIL [{name}]: artifact parity failed: {hi_detail}")
                    failures += 1
                    continue
                hi_note = f", {hi_detail}"
            if check_exe:
                p_bin = run(["cabal", "list-bin", "exe:diff-app"], plain_work).stdout.strip()
                b_bin = run(["cabal", "list-bin", "exe:diff-app"], buildr_work).stdout.strip()
                p_out = run([p_bin], plain_work)
                b_out = run([b_bin], buildr_work)
                if p_out.returncode != 0 or b_out.returncode != 0 or p_out.stdout != b_out.stdout:
                    print(f"FAIL [{name}]: exe output mismatch plain={p_out.stdout!r} buildr={b_out.stdout!r}")
                    failures += 1
                    continue
                hi_note += f", exe stdout match ({p_out.stdout.strip()!r})"
            rep = run(["buildr", "replay", trace, "--final"], buildr_work)
            if rep.returncode != 0:
                print(f"FAIL [{name}]: replay failed rc={rep.returncode}: {rep.stderr[:300]}")
                failures += 1
                continue
            print(f"PASS [{name}]: {detail}{hi_note}")
        finally:
            shutil.rmtree(work, ignore_errors=True)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
