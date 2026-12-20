#!/usr/bin/env python3
"""Read-only index of prose-to-hole v2 proposals, for WM admission (ingest plan, E-prose-to-hole).

The proposals stay where ppq wrote them (items/<id>/record.v2*.json, immutable). This writes one
line per residual, with what the WM needs to nominate and review an admission without opening the
records: the proposal's receipt digest and path, the residual's key, lineage, hole kind,
actionability, resolver, operation and completion predicate, and whether the cited source still has
the bytes the proposal was made from ("current"). When one subject has several proposals, the
latest by observed_at is current and the others are marked superseded; nothing is deleted.

It admits nothing and writes nothing the WM reads as authority: an index line is a pointer to a
proposal, not a decision. Output: <out>/index.jsonl plus <out>/index.json (counts and the sha256 of
index.jsonl, so a consumer can bind to the exact index it read).
"""

import argparse
import glob
import hashlib
import json
import os
import sys
from collections import Counter
from pathlib import Path

ITEMS = Path.home() / "storage/ppq-queues/prose-to-hole/items"
CODE = Path.home() / "code"


def _records(items):
    for f in sorted(glob.glob(str(Path(items) / "*" / "record.v2*.json"))):
        data = json.loads(Path(f).read_text())
        for rec in data if isinstance(data, list) else [data]:
            yield f, rec


def _current(source, code):
    """True when the file at the cited path still has the proposal's bytes; None when absent."""
    p = Path(code) / source["path"]
    if not p.exists():
        return None
    return hashlib.sha256(p.read_bytes()).hexdigest() == source["sha256"]


def build(items=ITEMS, code=CODE):
    recs = list(_records(items))
    latest = {}
    for f, r in recs:
        key = r["subject_id"]
        if key not in latest or r.get("observed_at", "") > latest[key][1].get("observed_at", ""):
            latest[key] = (f, r)
    rows = []
    for f, r in recs:
        superseded = latest[r["subject_id"]][0] != f
        current = _current(r["source"], code)
        cites = r.get("cites") or {}
        for s in r["entry"]["residuals"]:
            c = cites.get(s["id"], {}) if isinstance(cites, dict) else {}
            rows.append({
                "subject_id": r["subject_id"], "derived_for": r.get("derived_for"),
                "record": f, "receipt_digest": r["receipt_digest"],
                "verdict": (r.get("checker") or {}).get("verdict"),
                "observed_at": r.get("observed_at"), "superseded": superseded,
                "source_path": r["source"]["path"], "source_sha256": r["source"]["sha256"],
                "source_current": current,
                "residual_id": s["id"], "residual_key": s.get("residual_key"),
                "lineage_id": s.get("lineage_id"), "hole": c.get("hole"),
                "span": c.get("span"), "actionability": s.get("actionability"),
                "resolver": s.get("resolver"), "defaulted": s.get("defaulted") or [],
                "next_operation": s.get("next_operation") or "",
                "completion_predicate": s.get("completion_predicate") or "",
                "question": s.get("question", ""),
            })
    return rows


def nominable(row):
    """Could be put up for admission review now: an advanceable, current, non-superseded,
    proposal-valid residual with a concrete operation and predicate and nothing defaulted."""
    return (row["actionability"] == "advanceable" and row["verdict"] == "proposal-valid"
            and row["source_current"] is True and not row["superseded"] and not row["defaulted"]
            and bool(row["next_operation"].strip()) and bool(row["completion_predicate"].strip()))


def write(rows, out):
    out = Path(out)
    out.mkdir(parents=True, exist_ok=True)
    body = "".join(json.dumps(r, sort_keys=True) + "\n" for r in rows)
    tmp = out / "index.jsonl.tmp"
    tmp.write_text(body)
    tmp.replace(out / "index.jsonl")
    summary = {
        "sha256": hashlib.sha256(body.encode()).hexdigest(), "residuals": len(rows),
        "proposals": len({r["receipt_digest"] for r in rows}),
        "subjects": len({r["subject_id"] for r in rows}),
        "actionability": dict(Counter(r["actionability"] for r in rows if not r["superseded"])),
        "stale_sources": len({r["receipt_digest"] for r in rows if r["source_current"] is False}),
        "nominable": sum(nominable(r) for r in rows),
        "nominable_subjects": len({r["derived_for"][0] if r["derived_for"] else r["subject_id"]
                                   for r in rows if nominable(r)}),
    }
    (out / "index.json").write_text(json.dumps(summary, indent=1) + "\n")
    return summary


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--items", default=str(ITEMS))
    ap.add_argument("--code", default=str(CODE))
    ap.add_argument("--out", default=str(Path(ITEMS).parent / "index"))
    a = ap.parse_args(argv)
    print(json.dumps(write(build(a.items, a.code), a.out), indent=1))


if __name__ == "__main__":
    sys.exit(main())
