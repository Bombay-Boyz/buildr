#!/usr/bin/env python3
"""Validate `buildr --sarif` (SARIF 2.1.0 core contract) and
`buildr --chrome-trace` (Perfetto / Chrome Trace Event JSON) outputs
against canonical specifications.

Usage:
  python3 scripts/validate-sarif.py [trace.jsonl ...]
Requires `buildr` on PATH.
"""
import json
import os
import subprocess
import sys
import tempfile

VALID_LEVELS = {"error", "warning", "note", "none"}
VALID_PHASES = {"B", "E", "X", "i", "I", "C", "M", "s", "t", "f"}


def validate_sarif_doc(doc):
    assert doc.get("version") == "2.1.0", f"expected SARIF 2.1.0, got {doc.get('version')!r}"
    assert isinstance(doc.get("$schema"), str) and "sarif-2.1.0" in doc["$schema"], "missing SARIF 2.1.0 $schema"
    runs = doc.get("runs")
    assert isinstance(runs, list) and len(runs) >= 1, "expected non-empty runs[]"
    total_results = 0
    for r_idx, run in enumerate(runs):
        driver = run.get("tool", {}).get("driver", {})
        assert isinstance(driver.get("name"), str) and driver["name"], f"runs[{r_idx}] missing tool.driver.name"
        assert isinstance(driver.get("version"), str) and driver["version"], f"runs[{r_idx}] missing tool.driver.version"
        results = run.get("results")
        assert isinstance(results, list), f"runs[{r_idx}] missing results[]"
        for i, res in enumerate(results):
            total_results += 1
            assert isinstance(res.get("ruleId"), str) and res["ruleId"], f"result[{i}] missing ruleId"
            assert res.get("level") in VALID_LEVELS, f"result[{i}] invalid level: {res.get('level')!r}"
            msg = res.get("message", {})
            assert isinstance(msg.get("text"), str), f"result[{i}] missing message.text"
            for loc in res.get("locations", []):
                phys = loc.get("physicalLocation", {})
                uri = phys.get("artifactLocation", {}).get("uri")
                assert isinstance(uri, str) and uri, f"result[{i}] missing artifactLocation.uri"
                reg = phys.get("region", {})
                assert isinstance(reg.get("startLine"), int) and not isinstance(reg.get("startLine"), bool) and reg["startLine"] >= 1, f"result[{i}] bad startLine"
                assert isinstance(reg.get("startColumn"), int) and not isinstance(reg.get("startColumn"), bool) and reg["startColumn"] >= 1, f"result[{i}] bad startColumn"
    return total_results


def validate_chrome_trace_doc(doc):
    events = doc.get("traceEvents")
    assert isinstance(events, list), "missing traceEvents[]"
    for i, ev in enumerate(events):
        assert isinstance(ev.get("name"), str) and ev["name"], f"event[{i}] missing name"
        assert isinstance(ev.get("cat"), str), f"event[{i}] missing cat"
        assert ev.get("ph") in VALID_PHASES, f"event[{i}] invalid ph: {ev.get('ph')!r}"
        assert isinstance(ev.get("ts"), (int, float)) and not isinstance(ev.get("ts"), bool) and ev["ts"] >= 0, f"event[{i}] invalid ts"
        assert "pid" in ev and "tid" in ev, f"event[{i}] missing pid/tid"
        if ev["ph"] == "X":
            assert isinstance(ev.get("dur"), (int, float)) and not isinstance(ev.get("dur"), bool) and ev["dur"] >= 0, f"event[{i}] invalid dur"
    return len(events)


def main():
    traces = sys.argv[1:] or [
        "examples/demo/multi/events/multi-clean.jsonl",
        "fixtures/dashboard/failure-keep-going.jsonl",
        "fixtures/dashboard/partial-warnings.jsonl",
    ]
    with tempfile.TemporaryDirectory(prefix="buildr-export-check-") as d:
        for idx, trace in enumerate(traces):
            sarif_p = os.path.join(d, f"out-{idx}.sarif")
            chrome_p = os.path.join(d, f"out-{idx}.chrome.json")
            r = subprocess.run(
                ["buildr", "replay", trace, "--final", "--sarif", sarif_p, "--chrome-trace", chrome_p],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.PIPE,
                text=True,
                timeout=30,
            )
            assert r.returncode == 0, f"replay failed on {trace}: rc={r.returncode} {r.stderr[:200]}"
            with open(sarif_p, encoding="utf-8") as f:
                n_res = validate_sarif_doc(json.load(f))
            with open(chrome_p, encoding="utf-8") as f:
                n_evs = validate_chrome_trace_doc(json.load(f))
            print(f"PASS [{trace}]: SARIF 2.1.0 ({n_res} results), ChromeTrace ({n_evs} events)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
