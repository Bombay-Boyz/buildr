#!/usr/bin/env python3
"""Cross-platform end-to-end smoke test for buildr (Linux, macOS, Windows; M-07 / M-17).

Exercises:
  1. Clean 2-module `buildr build --view plain --record trace.jsonl`
     (verifies module counts, no leaked `-ddump-timings` `alloc=`, trailing BuildDone).
  2. No-op second build emits exactly 1 line containing `up to date` and no ESC bytes.
  3. `buildr replay trace.jsonl --view <v> --final` across all views + `lanes`
     under strict ASCII locale (`LANG=C`, `LC_ALL=C`).
  4. Failing build returns non-zero and prints `1 failed`.
  5. `--sarif` and `--chrome-trace` outputs are produced and non-empty.

Usage: python3 scripts/test-e2e-smoke.py
Requires `buildr`, `buildr-ghc`, `cabal`, and `ghc` on PATH.
"""
import json
import os
import subprocess
import sys
import tempfile


def write_file(path, content):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as f:
        f.write(content)


def run(cmd, cwd, env=None):
    return subprocess.run(
        cmd,
        cwd=cwd,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        encoding="utf-8",
        errors="replace",
        timeout=120,
    )


def main():
    with tempfile.TemporaryDirectory(prefix="buildr-e2e-") as work:
        write_file(
            os.path.join(work, "demo.cabal"),
            "cabal-version: 3.0\n"
            "name: demo\n"
            "version: 0.1.0.0\n"
            "library\n"
            "  exposed-modules: A B\n"
            "  hs-source-dirs: src\n"
            "  build-depends: base\n"
            "  default-language: Haskell2010\n",
        )
        write_file(os.path.join(work, "src", "A.hs"), "module A where\na :: Int\na = 1\n")
        write_file(os.path.join(work, "src", "B.hs"), "module B where\nimport A\nb :: Int\nb = a + 1\n")

        trace = os.path.join(work, "trace.jsonl")
        sarif = os.path.join(work, "out.sarif")
        chrome = os.path.join(work, "out.chrome.json")

        # 1. Clean build
        r1 = run(
            ["buildr", "build", "--view", "plain", "--record", trace, "--sarif", sarif, "--chrome-trace", chrome],
            work,
        )
        assert r1.returncode == 0, f"clean build failed rc={r1.returncode}:\n{r1.stdout}\n{r1.stderr}"
        assert "2 compiled" in r1.stdout, f"expected '2 compiled' in:\n{r1.stdout}"
        assert "alloc=" not in r1.stdout, "leaked -ddump-timings alloc= to stdout"
        with open(trace, encoding="utf-8") as f:
            lines = [ln.strip() for ln in f if ln.strip()]
        assert lines, "empty trace"
        last = json.loads(lines[-1])
        assert last.get("kind") == "BuildDone" and last.get("outcome") == "BuildSuccess", f"bad last event: {last}"
        assert os.path.getsize(sarif) > 0 and os.path.getsize(chrome) > 0, "missing exporter outputs"
        print(f"PASS [clean-build]: {len(lines)} events")

        # 2. No-op build (B3: exactly one line, no escape sequences)
        r2 = run(["buildr", "build"], work)
        assert r2.returncode == 0, f"no-op build failed rc={r2.returncode}: {r2.stderr}"
        combined = r2.stdout + r2.stderr
        non_empty = [ln for ln in combined.splitlines() if ln.strip()]
        assert len(non_empty) == 1, f"expected 1 no-op line, got {non_empty}"
        assert "up to date" in non_empty[0], f"expected 'up to date', got {non_empty[0]!r}"
        assert "\x1b" not in combined, f"unexpected ANSI escape in non-TTY no-op: {combined!r}"
        print(f"PASS [noop-build]: {non_empty[0]}")

        # 3. Replay every view + lanes under ASCII locale
        c_env = os.environ.copy()
        c_env["LANG"] = "C"
        c_env["LC_ALL"] = "C"
        for view in ("dashboard", "graph", "zen", "mosaic", "plain", "linear", "lanes"):
            rv = run(["buildr", "replay", trace, "--view", view, "--final"], work, env=c_env)
            assert rv.returncode == 0, f"replay --view {view} failed rc={rv.returncode}: {rv.stderr}"
            assert "cannot encode" not in rv.stderr.lower(), f"encoding error in view {view}"
        print("PASS [replay-all-views-ascii]: 7 views")

        # 4. Failing build
        write_file(os.path.join(work, "src", "B.hs"), 'module B where\nimport A\nb :: Int\nb = "x"\n')
        r4 = run(["buildr", "build", "--view", "plain"], work)
        assert r4.returncode != 0, "expected failing build to return non-zero"
        out4 = r4.stdout + r4.stderr
        assert "FAILED" in out4 and ("1 failed" in out4 or "1 interrupted" in out4), f"expected failure summary in:\n{out4}"
        print(f"PASS [failing-build]: rc={r4.returncode}")

    print("All cross-platform E2E smoke checks passed.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
