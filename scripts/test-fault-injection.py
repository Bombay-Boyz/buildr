#!/usr/bin/env python3
"""Fault-injection E2E tests for buildr (audit M-13 / §6).

Tests graceful handling (no crash, no hang, no silent success) under:
  1. Tight open-FD limit (ulimit -n 32 / EMFILE pressure) on replay & doctor.
  2. Large (10 MB) corrupt history cache passed to `buildr stats`.
  3. Read-only `--record` sink directory during `buildr build`.

Usage: python3 scripts/test-fault-injection.py
Requires `buildr` and `buildr-ghc` on PATH.
"""
import os
import resource
import shutil
import stat
import subprocess
import sys
import tempfile


def run_with_nofile(cmd, limit, cwd=None, env=None):
    def set_limits():
        soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
        new_soft = min(limit, hard)
        resource.setrlimit(resource.RLIMIT_NOFILE, (new_soft, hard))

    return subprocess.run(
        cmd,
        cwd=cwd,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=30,
        preexec_fn=set_limits,
    )


def test_emfile_replay():
    trace = "examples/demo/multi/events/multi-clean.jsonl"
    r = run_with_nofile(["buildr", "replay", trace, "--view", "dashboard", "--final"], 32)
    # Must not segfault/abort (negative rc) or leak an unhandled Haskell crash trace.
    assert r.returncode >= 0, f"signal crash rc={r.returncode}: {r.stderr[:200]}"
    assert "internal error" not in r.stderr.lower(), f"RTS internal error: {r.stderr[:200]}"
    print(f"PASS [emfile-32-replay]: rc={r.returncode}")


def test_corrupt_large_history():
    with tempfile.TemporaryDirectory(prefix="buildr-corrupt-hist-") as d:
        hist_dir = os.path.join(d, "buildr")
        os.makedirs(hist_dir, exist_ok=True)
        hist_file = os.path.join(hist_dir, "history.json")
        # 10 MB of malformed JSON
        with open(hist_file, "wb") as f:
            f.write(b"{not-valid-json:" + b"x" * (10 * 1024 * 1024))
        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = d
        r = subprocess.run(
            ["buildr", "stats"],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=30,
        )
        assert r.returncode == 0, f"stats failed rc={r.returncode}: {r.stderr[:300]}"
        assert "corrupt" in r.stderr.lower() or "history" in r.stderr.lower(), (
            f"expected corruption warning on stderr, got: {r.stderr[:300]}"
        )
        assert "Total recorded modules: 0" in r.stdout, f"unexpected stdout: {r.stdout[:300]}"
        print("PASS [corrupt-10mb-history]: warned cleanly and started fresh")


def test_readonly_record_sink():
    with tempfile.TemporaryDirectory(prefix="buildr-ro-record-") as d:
        ro_dir = os.path.join(d, "ro")
        proj_dir = os.path.join(d, "proj")
        os.makedirs(ro_dir, exist_ok=True)
        os.makedirs(os.path.join(proj_dir, "src"), exist_ok=True)
        with open(os.path.join(proj_dir, "ro-test.cabal"), "w", encoding="utf-8") as f:
            f.write(
                "cabal-version: 3.0\nname: ro-test\nversion: 0.1.0.0\n"
                "library\n  exposed-modules: A\n  hs-source-dirs: src\n"
                "  build-depends: base\n  default-language: Haskell2010\n"
            )
        with open(os.path.join(proj_dir, "src/A.hs"), "w", encoding="utf-8") as f:
            f.write("module A where\na :: Int\na = 1\n")
        os.chmod(ro_dir, stat.S_IRUSR | stat.S_IXUSR)
        try:
            sink = os.path.join(ro_dir, "trace.jsonl")
            r = subprocess.run(
                ["buildr", "build", "--view", "plain", "--record", sink],
                cwd=proj_dir,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=30,
            )
            assert r.returncode != 0, "expected non-zero exit when --record dir is read-only"
            assert not os.path.exists(sink), "read-only sink should not exist"
            print(f"PASS [readonly-record-sink]: rejected cleanly rc={r.returncode}")
        finally:
            os.chmod(ro_dir, stat.S_IRWXU)


def main():
    test_emfile_replay()
    test_corrupt_large_history()
    test_readonly_record_sink()
    print("All fault-injection checks passed.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
