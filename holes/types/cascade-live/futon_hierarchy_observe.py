#!/usr/bin/env python3
"""Read the FUTON stage registry and human harness map into a Hazel room.

This is deliberately a projection, not a FUTON/War-Machine identity claim.
The ten-box reduction is emitted as a typed Hazel hole because neither input
names it.  SCAN is admitted only as the renderer-added 25th mechanism.
"""

from __future__ import annotations

import hashlib
import json
import re
import sys
from collections import Counter, defaultdict
from datetime import datetime, timezone
from pathlib import Path


CONTROL = Path("/home/joe/code/p4ng/empirics-futon/control-stages.edn")
HARNESS = Path("/home/joe/storage/cascade-live/work-grammar/harness-map.json")
STAGES = ["PERCEIVE", "BELIEVE", "EVALUATE", "SELECT", "ACT"]
FUNCTION_NAMES = {
    "PERCEIVE": "Notice",
    "BELIEVE": "Keep an account",
    "EVALUATE": "Weigh",
    "SELECT": "Choose",
    "ACT": "Act",
}
SCAN = {
    "node": "SCAN",
    "stage": "ACT",
    "band": "assurance",
    "label": "Learned observation model",
    "placement": "renderer-added",
}
UNKNOWN = "UNPLACED-NEGATIVE-CONTROL"


def sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def hstring(value: object) -> str:
    return json.dumps(str(value), ensure_ascii=False)


def parse_control(text: str) -> list[dict[str, str]]:
    nodes: list[dict[str, str]] = []
    for form in re.findall(r"\{\s*:node\s+\"[^\"]+\".*?\}", text, re.S):
        def field(name: str) -> str | None:
            match = re.search(rf":{re.escape(name)}\s+(?:\"([^\"]*)\"|:([A-Za-z0-9_-]+))", form)
            return (match.group(1) or match.group(2)) if match else None

        node = {key: field(key) for key in ("node", "stage", "band", "label")}
        if all(node.values()):
            nodes.append(node)  # type: ignore[arg-type]
    return nodes


control_bytes = CONTROL.read_bytes()
harness_bytes = HARNESS.read_bytes()
declared = parse_control(control_bytes.decode())
harness = json.loads(harness_bytes)
boxes = harness.get("boxes", {})

if [s for s in STAGES if s not in control_bytes.decode()]:
    raise SystemExit("control stage registry no longer declares all five stages")
if len(declared) != 24:
    raise SystemExit(f"expected 24 declared mechanisms, observed {len(declared)}")
if "SCAN" in {n["node"] for n in declared}:
    raise SystemExit("SCAN is now declared; remove the renderer-added projection")

mechanisms = declared + [SCAN]
ids = [n["node"] for n in mechanisms]
if len(ids) != len(set(ids)):
    raise SystemExit("duplicate mechanism id in hierarchy")
missing_boxes = sorted(set(ids) - set(boxes))
extra_boxes = sorted(set(boxes) - set(ids))
if missing_boxes or extra_boxes:
    raise SystemExit(f"registry/harness box mismatch: missing={missing_boxes} extra={extra_boxes}")

by_stage: dict[str, list[dict[str, str]]] = defaultdict(list)
for mechanism in mechanisms:
    by_stage[mechanism["stage"]].append(mechanism)

unknown_state = "unplaced/unknown" if UNKNOWN not in set(ids) | set(boxes) else "negative-control-collision"
if unknown_state != "unplaced/unknown":
    raise SystemExit("negative-control mechanism unexpectedly became placed")

stage_rows = []
for stage in STAGES:
    children = by_stage[stage]
    bands = Counter(child["band"] for child in children)
    statuses = Counter(boxes[child["node"]].get("status", "unknown") for child in children)
    stage_rows.append({
        "stage": stage,
        "function": FUNCTION_NAMES[stage],
        "total": len(children),
        "loop": bands["loop"],
        "assurance": bands["assurance"],
        "realised": statuses["R"],
        "partly": statuses["P"],
        "absent": statuses["-"],
        "children": children,
    })

certificate = {
    "certificate/type": "hazel/futon-hierarchy-v1",
    "checked-at": datetime.now(timezone.utc).isoformat(),
    "control-source": str(CONTROL),
    "control-sha256": sha256(control_bytes),
    "harness-source": str(HARNESS),
    "harness-sha256": sha256(harness_bytes),
    "declared-mechanisms": len(declared),
    "rendered-mechanisms": len(mechanisms),
    "functions": [{k: row[k] for k in ("stage", "function", "total", "loop", "assurance", "realised", "partly", "absent")} for row in stage_rows],
    "negative-control": {"id": UNKNOWN, "state": unknown_state},
    "reduction": "observable-projection-not-identity",
    "harness-map-authority": "human-reading",
}
print(json.dumps(certificate, ensure_ascii=False, sort_keys=True), file=sys.stderr)

print("let purpose_to_function = ¿ in")
print("let ten_box_reduction = ¿ in")
print(f"let negative_control = ({hstring(UNKNOWN)}, {hstring(unknown_state)}) in")

function_vars = []
for row in stage_rows:
    var = "function_" + row["stage"].lower()
    function_vars.append(var)
    child_terms = []
    for child in row["children"]:
        mapped = boxes[child["node"]]
        placement = child.get("placement", "declared")
        child_terms.append(
            "(" + ", ".join([
                hstring(child["node"]),
                hstring(child["label"]),
                hstring(child["band"]),
                hstring(mapped.get("status", "unknown")),
                hstring(mapped.get("process", "")),
                hstring(placement),
            ]) + ")"
        )
    children_tuple = "(" + ", ".join(child_terms) + ")"
    summary = ", ".join(str(row[k]) for k in ("total", "loop", "assurance", "realised", "partly", "absent"))
    print(f"let {var} = ({hstring(row['function'])}, {hstring(row['stage'])}, {summary}, {children_tuple}) in")

functions_tuple = "(" + ", ".join(function_vars) + ")"
print("(" + ", ".join([
    hstring("FUTON purpose: benefits/capabilities enlarged"),
    "purpose_to_function",
    functions_tuple,
    "ten_box_reduction",
    "negative_control",
    hstring("observable-projection-not-identity"),
]) + ")")
