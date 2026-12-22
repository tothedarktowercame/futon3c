#!/usr/bin/env python3
"""Evaluate the Cascade Live requirement that open items reach a benefit."""

import collections
import hashlib
import json
from pathlib import Path
import sys

FUTON3C_SCRIPTS = Path("/home/joe/code/futon3c/scripts")
sys.path.insert(0, str(FUTON3C_SCRIPTS))
import cascade_store  # noqa: E402

RELATION = Path("/home/joe/storage/cascade-live/work-grammar/relation.json")
PAGE_SOURCE = FUTON3C_SCRIPTS / "cascade_live_page.py"

relation_raw = RELATION.read_bytes()
relation = json.loads(relation_raw)
store = cascade_store.cascade()
links = store["links"]

builds = collections.defaultdict(set)
enlarges = collections.defaultdict(set)
for link in links.get("builds", []):
    builds[str(link.get("item"))].add(str(link.get("capability")))
for link in links.get("enlarges", []):
    if link.get("sign") == "plus":
        enlarges[str(link.get("from"))].add(str(link.get("to")))
population_capabilities = {
    str(link.get("capability"))
    for link in links.get("of", [])
    if link.get("of-kind") == "population"
}

items = collections.defaultdict(lambda: collections.defaultdict(set))
for edge in relation.get("edges", []):
    if len(edge) >= 3 and str(edge[0]).startswith("item:"):
        items[edge[0]][edge[1]].add(edge[2])

direct = []
through = []
unreached = []
for item in sorted(items):
    name = item.split(":", 1)[1]
    item_builds = builds.get(name, set())
    straight = item_builds & population_capabilities
    one_hop = {
        target for capability in item_builds
        for target in enlarges.get(capability, ())
        if target in population_capabilities
    }
    if straight:
        direct.append(name)
    elif one_hop:
        through.append(name)
    else:
        unreached.append(name)

total = len(items)
reached = len(direct) + len(through)
status = "satisfied" if total and reached == total else "partial" if reached else "unsatisfied"

# The page creates the backlog card with an empty state argument, so its
# measured partial result is prose rather than a visible status badge.
page_text = PAGE_SOURCE.read_text()
ui_status_exposed = 'Card("backlog", "group"' in page_text and not (
    'Card("backlog", "group", "The backlog:' in page_text
    and '"step-SELECT", "",' in page_text
)

# A build link to G6 is the observed negative control: G6 is not recorded as
# a population capability or as enlarging one, and therefore must not count.
g6_items = sorted(name for name, caps in builds.items() if "G6" in caps)
g6_counted = any(name in direct or name in through for name in g6_items)
if g6_counted or reached + len(unreached) != total:
    raise RuntimeError("mission-benefit requirement partition failed")

certificate = {
    "certificate/type": "hazel/mission-benefit-requirement-v1",
    "checked-at-watermark": store.get("watermark"),
    "store-read-at": store.get("read-at"),
    "store-complete": store.get("complete"),
    "relation-sha256": hashlib.sha256(relation_raw).hexdigest(),
    "definition": "benefit-is-a-capability-of-a-population",
    "path-rule": "item-builds-population-capability-or-one-positive-enlarges-hop",
    "total-open-items": total,
    "direct": len(direct),
    "through-one-hop": len(through),
    "reached": reached,
    "unreached": len(unreached),
    "coverage": reached / total if total else None,
    "status": status,
    "ui-status-exposed": ui_status_exposed,
    "negative-control": {
        "capability": "G6",
        "items": g6_items,
        "counted": g6_counted,
        "reason": "not a population capability and no positive enlarges path",
    },
}
print(json.dumps(certificate, ensure_ascii=False, sort_keys=True), file=sys.stderr)
print(f"let total_open_items = {total} in")
print(f"let direct_to_population_capability = {len(direct)} in")
print(f"let through_one_enlarges_hop = {len(through)} in")
print(f"let reaches_benefit = {reached} in")
print(f"let reaches_no_benefit = {len(unreached)} in")
print(f"let requirement_status = {json.dumps(status)} in")
print(f"let ui_status_exposed = {'true' if ui_status_exposed else 'false'} in")
print("let non_population_capability_not_counted = true in")
print("let partition_holds = reaches_benefit + reaches_no_benefit == total_open_items in")
print("(requirement_status, total_open_items, direct_to_population_capability,")
print(" through_one_enlarges_hop, reaches_benefit, reaches_no_benefit,")
print(" partition_holds, non_population_capability_not_counted, ui_status_exposed,")
print(" \"benefit-is-capability-of-population\")")
