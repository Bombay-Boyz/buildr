#!/usr/bin/env python3
"""Validate all shipped Event Protocol v1 JSONL fixtures against
schema/event-protocol-v1.schema.json (zero external dependencies).
"""
import glob
import json
import re
import sys

SCHEMA_PATH = "schema/event-protocol-v1.schema.json"
SPEC_PATH = "docs/event-protocol-v1.md"
MALFORMED_FIXTURES = {"fixtures/dashboard/malformed-stream.jsonl"}


def check_type(val, spec):
    t = spec.get("type")
    if isinstance(t, list):
        return any(check_type(val, {"type": x}) for x in t)
    if t == "object":
        return isinstance(val, dict)
    if t == "array":
        return isinstance(val, list)
    if t == "string":
        return isinstance(val, str)
    if t == "integer":
        return isinstance(val, int) and not isinstance(val, bool)
    if t == "boolean":
        return isinstance(val, bool)
    if t == "null":
        return val is None
    return True


def validate_node(val, spec, defs, path):
    if "$ref" in spec:
        ref = spec["$ref"]
        assert ref.startswith("#/$defs/"), f"unsupported ref: {ref}"
        return validate_node(val, defs[ref[len("#/$defs/"):]], defs, path)
    errs = []
    if not check_type(val, spec):
        return [f"{path}: expected type {spec.get('type')}, got {type(val).__name__}"]
    if "const" in spec and val != spec["const"]:
        errs.append(f"{path}: expected const {spec['const']!r}, got {val!r}")
    if "enum" in spec and val not in spec["enum"]:
        errs.append(f"{path}: value {val!r} not in enum {spec['enum']}")
    if isinstance(val, int) and not isinstance(val, bool) and "minimum" in spec and val < spec["minimum"]:
        errs.append(f"{path}: {val} < minimum {spec['minimum']}")
    if isinstance(val, str) and "minLength" in spec and len(val) < spec["minLength"]:
        errs.append(f"{path}: len({val!r}) < minLength {spec['minLength']}")
    if isinstance(val, dict):
        for req in spec.get("required", []):
            if req not in val:
                errs.append(f"{path}: missing required key {req!r}")
        for k, sub in spec.get("properties", {}).items():
            if k in val:
                errs.extend(validate_node(val[k], sub, defs, f"{path}.{k}"))
        for rule in spec.get("allOf", []):
            cond = rule.get("if", {})
            then = rule.get("then", {})
            if cond and not validate_node(val, cond, defs, path):
                errs.extend(validate_node(val, then, defs, path))
    if isinstance(val, list) and "items" in spec:
        for i, item in enumerate(val):
            errs.extend(validate_node(item, spec["items"], defs, f"{path}[{i}]"))
    return errs


def main():
    with open(SCHEMA_PATH, encoding="utf-8") as f:
        schema = json.load(f)
    defs = schema.get("$defs", {})
    files = sorted(
        set(
            glob.glob("fixtures/**/*.jsonl", recursive=True)
            + glob.glob("examples/**/events/*.jsonl", recursive=True)
        )
    )
    checked = 0
    checked_files = 0
    errors = []
    for p in files:
        if p in MALFORMED_FIXTURES or p.startswith("fixtures/ghc/"):
            continue
        checked_files += 1
        with open(p, encoding="utf-8") as f:
            for lineno, line in enumerate(f, 1):
                line = line.strip()
                if not line:
                    continue
                try:
                    obj = json.loads(line)
                except json.JSONDecodeError as ex:
                    errors.append(f"{p}:{lineno}: invalid JSON: {ex}")
                    continue
                checked += 1
                errs = validate_node(obj, schema, defs, f"{p}:{lineno}")
                errors.extend(errs[:3])
    with open(SPEC_PATH, encoding="utf-8") as f:
        spec_md = f.read()
    # Validate complete event examples under §3 Event Catalog (skip §2 bare envelope).
    sec3 = spec_md.split("## 3. Event Catalog", 1)
    spec_checked = 0
    if len(sec3) == 2:
        catalog = sec3[1].split("## 4.", 1)[0]
        for bi, block in enumerate(re.findall(r"```json\s*\n(.*?)```", catalog, re.S), 1):
            block = block.strip()
            candidates = (
                [l.strip() for l in block.splitlines() if l.strip()]
                if block.startswith("{") and block.count("\n{") > 0
                else [block]
            )
            for ci, raw in enumerate(candidates, 1):
                try:
                    obj = json.loads(raw)
                except json.JSONDecodeError as ex:
                    errors.append(f"{SPEC_PATH} block {bi}.{ci}: invalid JSON: {ex}")
                    continue
                spec_checked += 1
                errs = validate_node(obj, schema, defs, f"{SPEC_PATH}:§3[{bi}.{ci}]")
                errors.extend(errs[:3])
    print(f"schema validation: {checked} events across {checked_files} files + {spec_checked} spec §3 examples; errors: {len(errors)}")
    if spec_checked == 0:
        errors.append(f"{SPEC_PATH}: found 0 §3 Event Catalog examples (heading changed?)")
    for e in errors[:20]:
        print("  ERROR:", e)
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
