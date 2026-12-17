#!/usr/bin/env python3
"""Reconcile durable hot-gap worker returns into the next gated stage."""

import argparse
import json
import os
import tempfile
from datetime import datetime, timezone
from pathlib import Path


PROMOTIONS = {
    "returned-rule": "ready-sample-application",
    "returned-refused": "ready-cold-assessment",
}

COLD_ASSESSMENTS = {
    "render-determinism": (
        "run STRICT_COLD_RENDER with retained trace on each listed page; decide whether "
        "one producer defect explains the family or issue page-local repair tasks"
    ),
    "html-whitespace-producer": (
        "inspect each listed page cold against its recorded acceptance contract; close as "
        "not-a-problem only with page-specific evidence, otherwise reclassify and repair"
    ),
}


def now_iso():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def reconcile(value, now=None):
    """Route every worker return to an executable gate exactly once."""
    stamp = now or now_iso()
    transitions = []
    history = value.setdefault("history", [])
    for item in value.get("sequence", []):
        prior = item.get("state")
        target = PROMOTIONS.get(prior)
        if not target:
            continue
        if not item.get("return"):
            item["state"] = "blocked-missing-return-evidence"
            item["blocker"] = "returned-rule has no retained return evidence"
            continue
        transition = {
            "at": stamp,
            "id": item["id"],
            "from": prior,
            "to": target,
            "evidence": item["return"],
        }
        item["state"] = target
        if target == "ready-sample-application":
            item["next_gate"] = (
                "apply reversibly to listed sample pages; then cold-hot equivalence")
        else:
            item["next_gate"] = COLD_ASSESSMENTS.get(item.get("family"), (
                "perform page-specific cold assessment; either admit a repair or close "
                "not-a-problem with retained evidence"))
            item["closure_contract"] = (
                "terminal states are validated-fixed or closed-not-a-problem; "
                "a refusal is not terminal")
        item["promoted_at"] = stamp
        history.append(transition)
        transitions.append(transition)
    value["reconciled_at"] = stamp
    return transitions


def atomic_write(path, value):
    with tempfile.NamedTemporaryFile("w", dir=path.parent, prefix=".hot-gap-queue.",
                                     delete=False) as stream:
        json.dump(value, stream, indent=2)
        stream.write("\n")
        stream.flush()
        os.fchmod(stream.fileno(), 0o644)
        os.fsync(stream.fileno())
        temporary = Path(stream.name)
    os.replace(temporary, path)


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--queue", type=Path, default=Path(
        "/home/joe/code/futon3c/config/paperprinter-hot-gap-map-queue.json"))
    args = parser.parse_args(argv)
    value = json.loads(args.queue.read_text())
    reconcile(value)
    atomic_write(args.queue, value)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
