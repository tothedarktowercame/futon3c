#!/usr/bin/env python3
"""Project one JVM invariant certificate into Hazel; no domain reads."""

import json
import re
import sys


def refuse(reason):
    print(json.dumps({"status": "refused", "reason": reason}), file=sys.stderr)
    raise SystemExit(2)


try:
    certificate = json.load(sys.stdin)
except (json.JSONDecodeError, UnicodeDecodeError):
    refuse("certificate-is-not-json")

required = {
    "certificate/type": "futon/invariant",
    "certificate/version": 1,
    "invariant/id": "missions-reach-benefits",
    "invariant/owner": "futon",
}
for key, expected in required.items():
    if certificate.get(key) != expected:
        refuse("wrong-" + key.replace("/", "-"))

certificate_id = certificate.get("certificate/id", "")
if not re.fullmatch(r"[0-9a-f]{64}", certificate_id):
    refuse("certificate-id-invalid")

counts = certificate.get("counts")
if not isinstance(counts, dict):
    refuse("counts-missing")
try:
    total = int(counts["total"])
    direct = int(counts["direct"])
    through = int(counts["through-one-hop"])
    reached = int(counts["reached"])
    unreached = int(counts["unreached"])
except (KeyError, TypeError, ValueError):
    refuse("counts-malformed")
if min(total, direct, through, reached, unreached) < 0:
    refuse("counts-negative")
if direct + through != reached or reached + unreached != total:
    refuse("counts-do-not-partition")

expected_status = (
    "unknown" if total == 0 else
    "satisfied" if reached == total else
    "partial" if reached > 0 else
    "unsatisfied"
)
status = certificate.get("invariant/status")
if status != expected_status:
    refuse("status-disagrees-with-counts")
if len(certificate.get("counterexamples", [])) != unreached:
    refuse("counterexample-count-disagrees")

print(f"let requirement_status = {json.dumps(status)} in")
print(f"let total_open_items = {total} in")
print(f"let direct = {direct} in")
print(f"let through_one_hop = {through} in")
print(f"let reached = {reached} in")
print(f"let unreached = {unreached} in")
print(f"let certificate_id = {json.dumps(certificate_id)} in")
print("let certificate_partition_valid = direct + through_one_hop == reached && reached + unreached == total_open_items in")
print("(requirement_status, total_open_items, direct, through_one_hop, reached, unreached,")
print(" certificate_partition_valid, certificate_id, \"jvm-certificate-only\")")
