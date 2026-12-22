#!/usr/bin/env python3
"""Measure the missing join from mission backlog items to FUTON mechanisms."""

import hashlib
import json
import sys
from collections import Counter, defaultdict
from pathlib import Path

GRAMMAR = Path("/home/joe/storage/cascade-live/work-grammar")
RELATION = GRAMMAR / "relation.json"
PLACEMENT = GRAMMAR / "stage-placement.json"
HARNESS = GRAMMAR / "harness-map.json"


def load(path):
    raw = path.read_bytes()
    return json.loads(raw), hashlib.sha256(raw).hexdigest()


relation, relation_sha = load(RELATION)
placement, placement_sha = load(PLACEMENT)
harness, harness_sha = load(HARNESS)
edges = relation.get("edges", [])
boxes = harness.get("boxes", {})
box_ids = set(boxes)
cap_stages = placement.get("capabilities", {})

items = set()
builds = defaultdict(set)
serves = defaultdict(set)
direct_box_edges = []
for edge in edges:
    if len(edge) < 3:
        continue
    source, predicate, target = edge[:3]
    if str(source).startswith("item:"):
        items.add(source)
        if predicate == "builds":
            builds[source].add(target)
        if predicate == "serves":
            serves[source].add(target)
        if str(target).removeprefix("box:") in box_ids:
            direct_box_edges.append(edge)

via_capability = {
    item for item in items
    if any(cap.removeprefix("capability:") in cap_stages
           for cap in builds[item])
}
via_benefit = {item for item in items if serves[item]}
stage_reached = via_capability | via_benefit
statuses = Counter(str(row.get("status", "unknown")) for row in boxes.values())

# A name that looks like a box repair is the planted semantic control: it is
# present only as a `marked` row, never as a mechanism-contract edge.
name_control = "item:E-R2-red-ring-fill"
name_control_edges = [e for e in edges if e[0] == name_control]
name_control_fills_box = any(
    str(e[2]).removeprefix("box:") in box_ids for e in name_control_edges
)

if len(boxes) != 25 or not items or direct_box_edges or name_control_fills_box:
    raise RuntimeError("mission/box alignment assumptions changed")

certificate = {
    "certificate/type": "hazel/mission-box-alignment-v1",
    "source-sha256": {
        "relation.json": relation_sha,
        "stage-placement.json": placement_sha,
        "harness-map.json": harness_sha,
    },
    "items-in-relation": len(items),
    "items-building-capabilities": len(via_capability),
    "items-serving-benefits": len(via_benefit),
    "items-reaching-a-stage": len(stage_reached),
    "items-not-reaching-a-stage": len(items - stage_reached),
    "direct-item-to-box-edges": len(direct_box_edges),
    "box-status-counts": dict(statuses),
    "negative-control": {
        "item": name_control,
        "relations": [e[1] for e in name_control_edges],
        "fills-box": name_control_fills_box,
    },
    "open": "mission-to-mechanism-contract-not-modelled",
    "reading": "missions-enlarge-capabilities-or-serve-benefits; boxes-model-control-mechanisms",
}
print(json.dumps(certificate, ensure_ascii=False, sort_keys=True), file=sys.stderr)
print(f"let backlog_items = {len(items)} in")
print(f"let items_building_capabilities = {len(via_capability)} in")
print(f"let items_serving_benefits = {len(via_benefit)} in")
print(f"let items_reaching_a_stage = {len(stage_reached)} in")
print(f"let items_not_reaching_a_stage = {len(items - stage_reached)} in")
print(f"let direct_item_to_box_edges = {len(direct_box_edges)} in")
print(f"let realised_boxes = {statuses['R']} in")
print(f"let partial_boxes = {statuses['P']} in")
print(f"let absent_boxes = {statuses['-']} in")
print("let name_looks_like_box_fill_is_not_evidence = true in")
print("let mission_to_mechanism_contract = ¿ in")
print("(backlog_items, items_building_capabilities, items_serving_benefits,")
print(" items_reaching_a_stage, items_not_reaching_a_stage,")
print(" direct_item_to_box_edges, realised_boxes, partial_boxes, absent_boxes,")
print(" name_looks_like_box_fill_is_not_evidence, mission_to_mechanism_contract,")
print(" \"missions-reach-stages-not-mechanism-boxes\")")
