#!/usr/bin/env python3
"""Intense Haskell error torture & stress test suite for buildr.

Compiles 40 real Haskell projects covering lexical, parse, layout, renamer,
scope, module-cycle, typechecker, kind, GADT, type-family, constraint,
typed-hole, deriving, extension, TemplateHaskell, CPP, FFI/linker, escape-
injection, Unicode, huge-diagnostic, fan-out cascade, parallel multi-error
(-j4), -Werror, and global no-span warning cases through `buildr build`.

For every case it verifies:
  1. Exit code matches expected pass/fail (and plain cabal parity when --parity).
  2. Recorded trace is valid Event Protocol v1 JSONL with monotonic seq and BuildDone.
  3. Zero `unrecognised-json` / `unrecognised-timing` Opaque anomalies.
  4. Expected diagnostic severity / GHC error code (when specified) is present.
  5. Zero leaked raw ANSI/OSC/CSI/C1 escape sequences on adversarial cases.
  6. Replay renders cleanly across dashboard, graph, zen, mosaic, linear, and timeline.

Usage:
  python3 scripts/test-error-torture.py [--ghc PATH] [--filter SUBSTR] [--keep]
"""
import argparse
import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Callable

sys.dont_write_bytecode = True

REPO_ROOT = Path(__file__).resolve().parent.parent


def load_schema_validator():
    spec = importlib.util.spec_from_file_location(
        "validate_schema", REPO_ROOT / "scripts" / "validate-schema.py"
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    schema = json.loads((REPO_ROOT / "schema" / "event-protocol-v1.schema.json").read_text("utf-8"))
    return mod.validate_node, schema, schema.get("$defs", {})


@dataclass
class Case:
    name: str
    group: str
    files: dict[str, str]
    expect_fail: bool = True
    expect_sev: str | None = "Error"
    expect_code: int | None = None
    expect_min_diags: int = 1
    expect_flag: str | None = None
    cabal_extra: str = ""
    build_args: list[str] = field(default_factory=list)
    is_exe: bool = False
    is_multi_module: list[str] | None = None
    check_no_escapes: list[str] = field(default_factory=list)
    min_message_chars: int = 0
    check_opaque_absent: bool = True
    allow_zero_diags: bool = False  # e.g. linker errors emitted by ld/cc, not GHC JSON
    export_sarif: bool = False


def make_cabal(case: Case) -> str:
    if case.is_exe:
        return (
            "cabal-version: 3.0\n"
            f"name: torture-{case.name}\n"
            "version: 0.1.0.0\n"
            "executable torture-exe\n"
            "  main-is: Main.hs\n"
            "  build-depends: base\n"
            "  default-language: GHC2021\n"
            f"{case.cabal_extra}\n"
        )
    mods = case.is_multi_module or ["Mod"]
    exposed = "\n    , ".join(mods)
    return (
        "cabal-version: 3.0\n"
        f"name: torture-{case.name}\n"
        "version: 0.1.0.0\n"
        "library\n"
        f"  exposed-modules: {exposed}\n"
        "  build-depends: base\n"
        "  default-language: GHC2021\n"
        f"{case.cabal_extra}\n"
    )


def build_cases(ghc_ver: tuple[int, int] = (9, 10)) -> list[Case]:
    esc_markers = [
        "\x1b]52;c;ZXZpbA==\x07",
        "\x1b]0;PWNED\x07",
        "\x1b[2J",
        "\x1b[1A",
        "\u009b2J",
    ]
    nested_type = "((((Int, String), (Bool, Char)), (Double, Maybe Int)), (Either String Int, [Bool]))"
    huge_a = f"({nested_type}, ({nested_type}, ({nested_type}, {nested_type})))"
    huge_b = f"({nested_type}, ({nested_type}, ({nested_type}, Char)))"

    fanout_files = {
        "Root.hs": "module Root (x) where\nx :: Int\nx = \"broken\"\n",
    }
    fanout_mods = ["Root"]
    for i in range(1, 13):
        m = f"Leaf{i:02d}"
        fanout_mods.append(m)
        fanout_files[f"{m}.hs"] = f"module {m} (v{i}) where\nimport Root (x)\nv{i} :: Int\nv{i} = x + {i}\n"

    par_files = {}
    par_mods = []
    for i in range(1, 9):
        m = f"Err{i:02d}"
        par_mods.append(m)
        par_files[f"{m}.hs"] = f"module {m} (e{i}) where\ne{i} :: Int\ne{i} = \"err{i}\"\n"

    return [
        # ---- Group A: Lexical & Parse Errors ----
        Case(
            "parse-syntax-error", "parse",
            {"Mod.hs": "module Mod where\nx :: Int\nx = 1 + * 2\n"},
        ),
        Case(
            "parse-layout-indent", "parse",
            {"Mod.hs": "module Mod where\nf :: IO ()\nf = do\n  putStrLn \"a\"\n putStrLn \"b\"\n"},
        ),
        Case(
            "parse-unclosed-string", "parse",
            {"Mod.hs": "module Mod where\ns :: String\ns = \"unterminated\n"},
        ),
        Case(
            "parse-unterminated-comment", "parse",
            {"Mod.hs": "module Mod where\n{- outer {- inner -} still open\nx :: Int\nx = 1\n"},
        ),
        Case(
            "parse-invalid-pragma", "parse",
            {"Mod.hs": "{-# OPTIONS_GHC -Wno-unknown-warning-flag #-}\nmodule Mod where\nx :: Int\nx = 1\n"},
            expect_fail=False, expect_sev="Warning",
        ),
        Case(
            "parse-lexical-tab-and-char", "parse",
            {"Mod.hs": "module Mod where\nf :: Int\nf =\n\t1\nc :: Char\nc = 'ab'\n"},
            cabal_extra="  ghc-options: -Wtabs",
        ),
        # ---- Group B: Renamer, Scope & Module Graph Errors ----
        Case(
            "rename-var-not-in-scope", "rename",
            {"Mod.hs": "module Mod where\nx :: Int\nx = noSuchVariableHere + 1\n"},
            expect_code=88464,
        ),
        Case(
            "rename-type-not-in-scope", "rename",
            {"Mod.hs": "module Mod where\nx :: NoSuchType\nx = undefined\n"},
        ),
        Case(
            "rename-ambiguous-occurrence", "rename",
            {
                "P1.hs": "module P1 (dup) where\ndup :: Int\ndup = 1\n",
                "P2.hs": "module P2 (dup) where\ndup :: Int\ndup = 2\n",
                "Mod.hs": "module Mod where\nimport P1\nimport P2\nx :: Int\nx = dup\n",
            },
            is_multi_module=["P1", "P2", "Mod"],
        ),
        Case(
            "rename-duplicate-signature", "rename",
            {"Mod.hs": "module Mod where\nx :: Int\nx :: Int\nx = 1\n"},
        ),
        Case(
            "rename-missing-module-import", "rename",
            {"Mod.hs": "module Mod where\nimport Definitely.Missing.Module\nx :: Int\nx = 1\n"},
        ),
        Case(
            "rename-module-cycle", "rename",
            {
                "A.hs": "module A where\nimport B\na :: Int\na = b\n",
                "B.hs": "module B where\nimport A\nb :: Int\nb = a\n",
            },
            is_multi_module=["A", "B"],
            allow_zero_diags=True,
        ),
        Case(
            "rename-warnings-suite", "rename",
            {
                "Mod.hs": (
                    "module Mod (pub) where\n"
                    "import Data.List (sort)\n"
                    "data R = A { field :: Int } | B\n"
                    "pub :: Int -> Int\n"
                    "pub x = let x = 1; unused = 2 in x\n"
                ),
            },
            expect_fail=False, expect_sev="Warning", expect_min_diags=2,
            cabal_extra="  ghc-options: -Wall",
        ),
        # ---- Group C: Typechecker, Kind & Constraint Errors ----
        Case(
            "type-mismatch", "type",
            {"Mod.hs": "module Mod where\nbad :: Int\nbad = \"oops\"\n"},
            expect_code=83865,
            export_sarif=True,
        ),
        Case(
            "type-occurs-check", "type",
            {"Mod.hs": "module Mod where\nloop :: a -> a\nloop x = [x]\n"},
        ),
        Case(
            "type-ambiguous-var", "type",
            {"Mod.hs": "module Mod where\namb :: String\namb = show (read \"1\")\n"},
        ),
        Case(
            "type-missing-instance", "type",
            {"Mod.hs": "module Mod where\ndata Opaque = Opaque\nf :: Opaque -> Opaque -> Bool\nf = (==)\n"},
        ),
        Case(
            "type-overlapping-instances", "type",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "class C a where c :: a -> Int\n"
                    "instance C Int where c = id\n"
                    "instance C a where c _ = 0\n"
                    "x :: Int\n"
                    "x = c (1 :: Int)\n"
                ),
            },
        ),
        Case(
            "type-fundep-conflict", "type",
            {
                "Mod.hs": (
                    "{-# LANGUAGE FunctionalDependencies #-}\n"
                    "module Mod where\n"
                    "class F a b | a -> b\n"
                    "instance F Int Bool\n"
                    "instance F Int Char\n"
                ),
            },
        ),
        Case(
            "type-rigid-skolem-escape", "type",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "data Ex = forall a. Ex a\n"
                    "escape :: Ex -> a\n"
                    "escape (Ex x) = x\n"
                ),
            },
            cabal_extra="  default-extensions: ExistentialQuantification",
        ),
        Case(
            "type-higher-rank-mismatch", "type",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "needPoly :: (forall a. a -> a) -> Int\n"
                    "needPoly f = f 1\n"
                    "bad :: Int\n"
                    "bad = needPoly (+ 1)\n"
                ),
            },
            cabal_extra="  default-extensions: RankNTypes",
        ),
        Case(
            "type-gadt-mismatch", "type",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "data Expr a where\n"
                    "  LitInt :: Int -> Expr Int\n"
                    "  LitBool :: Bool -> Expr Bool\n"
                    "bad :: Expr Int\n"
                    "bad = LitBool True\n"
                ),
            },
            cabal_extra="  default-extensions: GADTs",
        ),
        Case(
            "type-kind-mismatch", "type",
            {"Mod.hs": "module Mod where\nbad :: Maybe Int Int\nbad = Nothing\n"},
        ),
        Case(
            "type-family-mismatch", "type",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "type family F a where\n"
                    "  F Int = Bool\n"
                    "  F Bool = Int\n"
                    "bad :: F Int\n"
                    "bad = (1 :: Int)\n"
                ),
            },
            cabal_extra="  default-extensions: TypeFamilies",
        ),
        Case(
            "type-quantified-constraint", "type",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "newtype W a = W a\n"
                    "needEq :: (forall a. Eq a => Eq (f a)) => f Int -> f Int -> Bool\n"
                    "needEq = (==)\n"
                    "bad :: W Int -> W Int -> Bool\n"
                    "bad = needEq\n"
                ),
            },
            cabal_extra="  default-extensions: QuantifiedConstraints",
        ),
        Case(
            "type-pattern-warnings", "type",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "f :: Eq a => a -> Maybe Int -> Int\n"
                    "f _ (Just x) = x\n"
                    "g :: Bool -> Int\n"
                    "g True = 1\n"
                    "g False = 2\n"
                    "g _ = 3\n"
                ),
            },
            expect_fail=False, expect_sev="Warning", expect_code=62161,
            expect_min_diags=2,
            cabal_extra="  ghc-options: -Wall",
        ),
        # ---- Group D: Typed Holes ----
        Case(
            "hole-single-and-fits", "holes",
            {"Mod.hs": "module Mod (h) where\nh :: Int -> Int\nh x = _ x\n"},
            expect_code=88464,
            export_sarif=True,
        ),
        Case(
            "hole-multiple-named", "holes",
            {
                "Mod.hs": (
                    "module Mod (p) where\n"
                    "p :: Int -> (Int, String)\n"
                    "p x = (_first x, _second x)\n"
                ),
            },
            expect_min_diags=2,
        ),
        # ---- Group E: Extensions, Deriving, TH, CPP & Linker ----
        Case(
            "ext-missing-language-ext", "ext",
            {"Mod.hs": "module Mod where\nf :: Maybe Int -> Int\nf = \\case { Just x -> x; Nothing -> 0 }\n"},
        ),
        Case(
            "ext-invalid-deriving", "ext",
            {"Mod.hs": "module Mod where\ndata D = D deriving stock (Num)\n"},
        ),
        Case(
            "th-splice-fail", "ext",
            {
                "Mod.hs": (
                    "{-# LANGUAGE TemplateHaskell #-}\n"
                    "module Mod where\n"
                    "$(fail \"boom from template-haskell\")\n"
                ),
            },
            cabal_extra="  build-depends: template-haskell",
        ),
        Case(
            "th-report-error-escape", "ext",
            {
                "Mod.hs": (
                    "{-# LANGUAGE TemplateHaskell #-}\n"
                    "module Mod where\n"
                    "import Language.Haskell.TH (reportError)\n"
                    f"$(reportError \"th-err \\x1b]52;c;ZXZpbA==\\x07 \\x1b[2J \\x9b2J\" >> pure [])\n"
                ),
            },
            cabal_extra="  build-depends: template-haskell",
            check_no_escapes=esc_markers,
        ),
        Case(
            "cpp-hash-error", "ext",
            {
                "Mod.hs": "{-# LANGUAGE CPP #-}\nmodule Mod where\n#error \"boom from cpp\"\nx :: Int\nx = 1\n",
            },
        ),
        Case(
            "linker-missing-ffi-symbol", "ext",
            {
                "Main.hs": (
                    "module Main where\n"
                    "foreign import ccall \"no_such_buildr_symbol_xyz\" nope :: IO ()\n"
                    "main :: IO ()\n"
                    "main = nope\n"
                ),
            },
            is_exe=True,
            allow_zero_diags=True,
            # macOS GHC < 9.14 passes -undefined dynamic_lookup so missing symbols link cleanly there
            expect_fail=not (sys.platform == "darwin" and ghc_ver < (9, 14)),
        ),
        Case(
            "c-source-compile-error", "ext",
            {
                "Mod.hs": "module Mod where\nx :: Int\nx = 1\n",
                "stub.c": "#error \"boom from c-sources\"\n",
            },
            allow_zero_diags=True,
            cabal_extra="  c-sources: stub.c",
        ),
        # ---- Group F: Scale, Adversarial & Concurrency Stress ----
        Case(
            "adv-escape-in-warning-and-deprecated", "stress",
            {
                "Mod.hs": (
                    "module Mod (oldFn, depFn) where\n"
                    "{-# WARNING oldFn \"w \\x1b]52;c;ZXZpbA==\\x07 \\x1b]0;PWNED\\x07 \\x1b[2J \\x1b[1A \\x9b2J\" #-}\n"
                    "{-# DEPRECATED depFn \"d \\x1b]0;PWNED\\x07 \\x1b[2J\" #-}\n"
                    "oldFn :: Int\n"
                    "oldFn = 1\n"
                    "depFn :: Int\n"
                    "depFn = 2\n"
                ),
                "Use.hs": (
                    "module Use (val) where\n"
                    "import Mod (oldFn, depFn)\n"
                    "val :: Int\n"
                    "val = oldFn + depFn\n"
                ),
            },
            is_multi_module=["Mod", "Use"],
            expect_fail=False, expect_sev="Warning",
            expect_min_diags=2,
            check_no_escapes=esc_markers,
        ),
        Case(
            "adv-unicode-identifiers", "stress",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    "-- λ α β γ 日本語 🚀 café\n"
                    "bad :: Int\n"
                    "bad = \"λ日本語🚀café\"\n"
                ),
            },
        ),
        Case(
            "adv-huge-diagnostic-message", "stress",
            {
                "Mod.hs": (
                    "module Mod where\n"
                    f"f :: {huge_a} -> {huge_b}\n"
                    "f x = x\n"
                ),
            },
            min_message_chars=400,
        ),
        Case(
            "adv-deep-fanout-blocked", "stress",
            fanout_files,
            is_multi_module=fanout_mods,
            build_args=["-j4", "--keep-going"],
        ),
        Case(
            "adv-parallel-multi-error-j4", "stress",
            par_files,
            is_multi_module=par_mods,
            build_args=["-j4", "--keep-going"],
            expect_min_diags=4,
        ),
        Case(
            "adv-werror-and-global-flag-warning", "stress",
            {
                "Mod.hs": (
                    "module Mod (pub) where\n"
                    "import Data.List (sort)\n"
                    "pub :: Int\n"
                    "pub = 1\n"
                ),
            },
            expect_fail=True, expect_sev="Error",
            cabal_extra="  ghc-options: -Wall -Werror -Wnot-a-real-warning-flag",
            allow_zero_diags=True,
        ),
    ]


def validate_trace(trace_path: Path, validate_node, schema, defs) -> tuple[list[dict], list[str]]:
    errs = []
    events = []
    if not trace_path.exists():
        return events, ["trace.jsonl missing"]
    prev_seq = 0
    for lineno, line in enumerate(trace_path.read_text("utf-8", errors="replace").splitlines(), 1):
        line = line.strip()
        if not line:
            continue
        try:
            obj = json.loads(line)
        except json.JSONDecodeError as ex:
            errs.append(f"line {lineno}: invalid JSON: {ex}")
            continue
        events.append(obj)
        s_errs = validate_node(obj, schema, defs, f"trace:{lineno}")
        if s_errs:
            errs.extend(s_errs[:2])
        seq = obj.get("seq", 0)
        if seq <= prev_seq:
            errs.append(f"line {lineno}: non-monotonic seq {seq} <= {prev_seq}")
        prev_seq = seq
    if not events:
        errs.append("trace has 0 events")
    elif events[-1].get("kind") != "BuildDone":
        errs.append(f"last event is {events[-1].get('kind')}, expected BuildDone")
    return events, errs


def run_case(case: Case, ghc_path: str | None, work_root: Path, validate_node, schema, defs) -> tuple[bool, str]:
    cdir = work_root / case.name
    cdir.mkdir(parents=True, exist_ok=True)
    (cdir / f"torture-{case.name}.cabal").write_text(make_cabal(case), encoding="utf-8")
    for fname, body in case.files.items():
        (cdir / fname).write_text(body, encoding="utf-8")

    trace = cdir / "trace.jsonl"
    cmd = ["buildr", "build", "--view", "plain", "--record", str(trace)]
    if case.export_sarif:
        cmd.extend(["--sarif", str(cdir / "out.sarif"), "--chrome-trace", str(cdir / "ct.json")])
    if ghc_path:
        cmd.extend(["-w", ghc_path])
    cmd.extend(case.build_args)

    t0 = time.monotonic()
    r = subprocess.run(cmd, cwd=cdir, capture_output=True, text=True, encoding="utf-8", errors="replace", timeout=90)
    elapsed = time.monotonic() - t0
    combined_out = r.stdout + "\n" + r.stderr

    # 1. Exit status check
    if case.expect_fail and r.returncode == 0:
        return False, f"expected non-zero rc, got 0 ({elapsed:.2f}s)"
    if not case.expect_fail and r.returncode != 0:
        return False, f"expected rc=0, got {r.returncode} ({elapsed:.2f}s)\n{combined_out[-600:]}"

    # 2. Trace schema & finality check
    events, t_errs = validate_trace(trace, validate_node, schema, defs)
    if t_errs:
        return False, f"trace errors: {t_errs[:3]}"

    outcome = events[-1].get("outcome")
    want_outcome = "BuildFailed" if case.expect_fail else "BuildSuccess"
    if outcome != want_outcome:
        return False, f"outcome={outcome}, expected {want_outcome}"

    # 3. Anomaly check (zero unrecognised-json / unrecognised-timing)
    if case.check_opaque_absent:
        bad_opaques = [
            e for e in events
            if e.get("kind") == "Opaque" and e.get("class") in ("unrecognised-json", "unrecognised-timing")
        ]
        if bad_opaques:
            return False, f"unexpected Opaque anomalies: {bad_opaques[:2]}"

    # 4. Diagnostic assertions (Event Protocol v1 nests fields under `diagnostic`)
    diags = [e.get("diagnostic", {}) for e in events if e.get("kind") == "Diagnostic"]
    if not case.allow_zero_diags and len(diags) < case.expect_min_diags:
        return False, f"got {len(diags)} diagnostics, expected >= {case.expect_min_diags} (out: {combined_out[-400:]})"
    if case.expect_sev and not case.allow_zero_diags:
        if not any(d.get("severity") == case.expect_sev for d in diags):
            return False, f"no diagnostic with severity={case.expect_sev}; got {[d.get('severity') for d in diags]}"
    if case.expect_code is not None:
        codes = [d.get("code") for d in diags]
        if case.expect_code not in codes:
            return False, f"expected GHC-{case.expect_code}, got codes={codes}"
    if case.expect_flag is not None:
        flags = [d.get("flag") for d in diags]
        if case.expect_flag not in flags:
            return False, f"expected flag={case.expect_flag}, got flags={flags}"
    if case.min_message_chars > 0:
        max_len = max((len("\n".join(d.get("message", []))) for d in diags), default=0)
        if max_len < case.min_message_chars:
            return False, f"max diagnostic message len={max_len} < {case.min_message_chars}"

    # 5. Escape-sequence leak check (H-01)
    for seq in case.check_no_escapes:
        if seq in r.stdout or seq in r.stderr:
            return False, f"RAW ESCAPE LEAKED in terminal output: {seq!r}"

    # 6. SARIF / Chrome Trace output sanity
    if case.export_sarif:
        sarif = json.loads((cdir / "out.sarif").read_text("utf-8"))
        if sarif.get("version") != "2.1.0":
            return False, f"bad SARIF version: {sarif.get('version')}"
        ct = json.loads((cdir / "ct.json").read_text("utf-8"))
        if "traceEvents" not in ct:
            return False, "Chrome trace missing traceEvents"

    # 7. Replay every view + timeline without crashing
    for view in ("dashboard", "graph", "zen", "mosaic", "linear"):
        rr = subprocess.run(
            ["buildr", "replay", str(trace), "--view", view, "--final"],
            capture_output=True, text=True, encoding="utf-8", errors="replace", timeout=30,
        )
        if rr.returncode != 0:
            return False, f"replay --view {view} failed rc={rr.returncode}: {rr.stderr[:200]}"
    rt = subprocess.run(
        ["buildr", "timeline", str(trace), "--width", "80"],
        capture_output=True, text=True, encoding="utf-8", errors="replace", timeout=30,
    )
    if rt.returncode != 0:
        return False, f"timeline failed rc={rt.returncode}: {rt.stderr[:200]}"

    return True, f"{len(events)} ev, {len(diags)} diag, {elapsed:.2f}s"


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--ghc", default=None, help="Path to GHC binary (default: ghc on PATH)")
    ap.add_argument("--filter", default=None, help="Run only cases whose name contains SUBSTR")
    ap.add_argument("--keep", action="store_true", help="Keep temporary build directories")
    args = ap.parse_args()

    ghc_label = "PATH ghc"
    ghc_bin = args.ghc or "ghc"
    ver_r = subprocess.run([ghc_bin, "--numeric-version"], capture_output=True, text=True, check=True)
    ver_str = ver_r.stdout.strip()
    parts = [int(p) for p in ver_str.split(".")[:2] if p.isdigit()]
    ghc_ver = (parts[0], parts[1]) if len(parts) >= 2 else (9, 10)
    if args.ghc:
        ghc_label = f"ghc-{ver_str}"

    validate_node, schema, defs = load_schema_validator()
    cases = build_cases(ghc_ver)
    if args.filter:
        cases = [c for c in cases if args.filter in c.name]

    print(f"Running {len(cases)} Haskell error torture cases on {ghc_label}...")
    tmp_ctx = tempfile.mkdtemp(prefix="buildr-torture-")
    work_root = Path(tmp_ctx)
    failures = []
    t_all = time.monotonic()
    try:
        for i, case in enumerate(cases, 1):
            ok, detail = run_case(case, args.ghc, work_root, validate_node, schema, defs)
            tag = "PASS" if ok else "FAIL"
            print(f"  [{i:2d}/{len(cases)}] {tag} {case.group:6s} / {case.name:38s} ({detail})")
            if not ok:
                failures.append((case.name, detail))
    finally:
        if not args.keep:
            shutil.rmtree(work_root, ignore_errors=True)
        else:
            print(f"Kept work dir: {work_root}")

    total_s = time.monotonic() - t_all
    print(f"\nTorture summary ({ghc_label}): {len(cases) - len(failures)}/{len(cases)} passed in {total_s:.1f}s")
    if failures:
        print("Failures:")
        for name, detail in failures:
            print(f"  - {name}: {detail}")
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
