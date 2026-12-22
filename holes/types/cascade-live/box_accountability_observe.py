#!/usr/bin/env python3
"""Measure how FUTON mechanism boxes account for themselves institutionally."""

import csv
import hashlib
import json
import subprocess
import sys
from collections import Counter, defaultdict
from pathlib import Path

ROOT = Path("/home/joe/storage/cascade-live")
HARNESS = ROOT / "work-grammar/harness-map.json"
WAYS = ROOT / "bundle/ways-of-working-live.json"
ADICO = ROOT / "wow-ig-core.csv"
INSTITUTIONS = ROOT / "ways-institutions.edn"
PARSE_STATUS = ROOT / "ig/parse-status.tsv"


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


harness = json.loads(HARNESS.read_text())
ways = json.loads(WAYS.read_text()).get("ways", [])
boxes = harness.get("boxes", {})
placements = harness.get("ways", {})
way_ids = {row.get("id") for row in ways}

with ADICO.open(newline="") as stream:
    rows = list(csv.DictReader(stream, delimiter="|"))
statement_ids = [row.get("Statement ID", "").strip().strip("'") for row in rows]
families = Counter(sid.split("/", 1)[0] for sid in statement_ids if sid and "/" in sid)

institution_summary_run = subprocess.run(
    ["bb", "-e",
     "(require '[cheshire.core :as j]) "
     "(let [ws (:ways (clojure.edn/read-string (slurp *in*)))] "
     "(print (j/generate-string {:ways (count ws) "
     ":working-sanctions (sort (for [[k v] ws :when (= :exists (:sanction v))] k)) "
     ":shadow (sort (for [[k v] ws :when (:shadow v)] k))})))"],
    input=INSTITUTIONS.read_bytes(), capture_output=True, timeout=30,
)
if institution_summary_run.returncode:
    raise RuntimeError(institution_summary_run.stderr.decode(errors="replace"))
institution_summary = json.loads(institution_summary_run.stdout)
parse_rows = [line.split("\t") for line in PARSE_STATUS.read_text().splitlines() if line.strip()]
parse_ok = sum(len(row) > 1 and row[1] == "OK" for row in parse_rows)

box_ways = defaultdict(list)
wire_ways = []
for way_id, placement in placements.items():
    for target in placement.get("on", []):
        if target in boxes:
            box_ways[target].append(way_id)
        elif "->" in target:
            wire_ways.append((way_id, target))

placed_way_ids = {way for values in box_ways.values() for way in values}
placed_way_ids.update(way for way, _ in wire_ways)
missing_adico = sorted(placed_way_ids - set(families))
unmapped_ways = sorted(way_ids - set(placements))
if missing_adico or unmapped_ways or len(boxes) != 25:
    raise RuntimeError(f"accountability source mismatch: adico={missing_adico} unmapped={unmapped_ways}")

with_way = {box for box, attached in box_ways.items() if attached}
without_way = sorted(set(boxes) - with_way)
without_by_status = {
    status: sorted(box for box in without_way if boxes[box].get("status") == status)
    for status in ("R", "P", "-")
}
adico_statement_count = sum(families[way] for way in placed_way_ids)

# R10 is deliberately realised but has no governing way. Its process prose is
# evidence of machinery, not an institutional account of who must keep it so.
control_box = "R10"
control_passed = (boxes[control_box].get("status") == "R"
                  and bool(boxes[control_box].get("process"))
                  and not box_ways.get(control_box))
if not control_passed:
    raise RuntimeError("R10 accountability negative control changed")

certificate = {
    "certificate/type": "hazel/box-accountability-v1",
    "source-sha256": {
        "harness-map.json": sha256(HARNESS),
        "ways-of-working-live.json": sha256(WAYS),
        "wow-ig-core.csv": sha256(ADICO),
    },
    "box-count": len(boxes),
    "declared-way-count": len(way_ids),
    "boxes-with-direct-way": len(with_way),
    "boxes-without-direct-way": len(without_way),
    "wire-way-placements": len(wire_ways),
    "adico-statement-families": len(families),
    "adico-statements-for-placed-ways": adico_statement_count,
    "ig-source-statements": len(parse_rows),
    "ig-source-statements-parsed-ok": parse_ok,
    "institutional-candidates": institution_summary["ways"],
    "shadow-institutions": institution_summary["shadow"],
    "working-sanctions": institution_summary["working-sanctions"],
    "without-way-by-status": without_by_status,
    "negative-control": {
        "box": control_box,
        "realised": True,
        "process-prose-present": True,
        "direct-way-present": False,
        "meaning": "implementation prose is not an institutional account",
    },
    "open": "link-mechanisms-to-enforced-institutions-not-merely-ig-encodings",
}
print(json.dumps(certificate, ensure_ascii=False, sort_keys=True), file=sys.stderr)
print(f"let box_count = {len(boxes)} in")
print(f"let declared_way_count = {len(way_ids)} in")
print(f"let boxes_with_direct_adico_way = {len(with_way)} in")
print(f"let boxes_without_direct_adico_way = {len(without_way)} in")
print(f"let wire_way_placements = {len(wire_ways)} in")
print(f"let adico_statements_for_placed_ways = {adico_statement_count} in")
print(f"let ig_source_statements = {len(parse_rows)} in")
print(f"let ig_source_statements_parsed_ok = {parse_ok} in")
print(f"let institutional_candidates = {institution_summary['ways']} in")
print(f"let shadow_institutions = {len(institution_summary['shadow'])} in")
print(f"let working_sanctions = {len(institution_summary['working-sanctions'])} in")
print(f"let realised_boxes_without_way = {len(without_by_status['R'])} in")
print(f"let partial_boxes_without_way = {len(without_by_status['P'])} in")
print(f"let absent_boxes_without_way = {len(without_by_status['-'])} in")
print("let process_prose_is_not_institutional_account = true in")
print("let ig_encoding_is_not_implementation = true in")
print("let mechanism_to_enforced_institution = ¿ in")
print("(box_count, declared_way_count, boxes_with_direct_adico_way,")
print(" boxes_without_direct_adico_way, wire_way_placements,")
print(" adico_statements_for_placed_ways, ig_source_statements,")
print(" ig_source_statements_parsed_ok, institutional_candidates,")
print(" shadow_institutions, working_sanctions, realised_boxes_without_way,")
print(" partial_boxes_without_way, absent_boxes_without_way,")
print(" process_prose_is_not_institutional_account,")
print(" ig_encoding_is_not_implementation, mechanism_to_enforced_institution,")
print(" \"ig-description-is-not-enforcement\")")
