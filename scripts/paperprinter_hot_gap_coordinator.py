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
}


def now_iso():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def reconcile(value, now=None):
    """Promote eligible returns exactly once; preserve refusals and evidence."""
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
        item["next_gate"] = "apply reversibly to listed sample pages; then cold-hot equivalence"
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
