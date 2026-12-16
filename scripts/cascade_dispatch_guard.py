#!/usr/bin/env python3
"""Atomic Cascade Live admission boundary for mutating work leases.

Every mutating lease names a certificate whose decision is read from the pinned
working model.  An active mutating lease for the same task is a refusal.  The
append-only lease ledger records both openings and closures.
"""

from __future__ import annotations

import argparse
import fcntl
import json
import os
from datetime import datetime, timezone
from pathlib import Path


DEFAULT_MODEL = Path.home() / "code/futon4/holes/missions/M-formal-cascade-live/instantiate-working-model-v1.json"
DEFAULT_LEDGER = Path.home() / "storage/cascade-live/task-leases-v1.jsonl"


class Refusal(ValueError):
    pass


def now() -> str:
    return datetime.now(timezone.utc).isoformat().replace("+00:00", "Z")


def admission_decisions(model: dict) -> dict[str, str]:
    return {row["id"]: row["decision"] for row in model.get("admission_fixtures") or []
            if row.get("id") and row.get("decision")}


def active_leases(events: list[dict]) -> dict[str, dict]:
    active = {}
    for event in events:
        lease_id = event.get("lease_id")
        if event.get("kind") == "lease/opened":
            active[lease_id] = event
        elif event.get("kind") == "lease/closed":
            active.pop(lease_id, None)
    return active


def read_locked(fd) -> list[dict]:
    os.lseek(fd, 0, os.SEEK_SET)
    raw = os.read(fd, os.fstat(fd).st_size).decode()
    return [json.loads(line) for line in raw.splitlines() if line.strip()]


def append_locked(fd, event: dict) -> None:
    os.lseek(fd, 0, os.SEEK_END)
    os.write(fd, (json.dumps(event, sort_keys=True) + "\n").encode())
    os.fsync(fd)


def open_lease(ledger: Path, model: dict, *, lease_id: str, task_id: str, actor: str,
               role: str, certificate: str | None, mutating: bool) -> dict:
    ledger.parent.mkdir(parents=True, exist_ok=True)
    fd = os.open(ledger, os.O_CREAT | os.O_RDWR, 0o644)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX)
        events = read_locked(fd)
        active = active_leases(events)
        if lease_id in active or any(e.get("lease_id") == lease_id for e in events):
            raise Refusal("lease-id-already-used")
        if mutating:
            decision = admission_decisions(model).get(certificate or "")
            if not decision or not decision.startswith("allow"):
                raise Refusal("mutating-work-needs-admitting-certificate")
            conflicts = [lease for lease in active.values()
                         if lease.get("task_id") == task_id and lease.get("mutating")]
            if conflicts:
                raise Refusal("incompatible-mutating-lease-active")
        event = {"schema": "futon.cascade-task-lease/v1", "kind": "lease/opened",
                 "lease_id": lease_id, "task_id": task_id, "actor": actor, "role": role,
                 "certificate": certificate, "mutating": mutating, "opened_at": now()}
        append_locked(fd, event)
        return event
    finally:
        fcntl.flock(fd, fcntl.LOCK_UN)
        os.close(fd)


def close_lease(ledger: Path, *, lease_id: str, actor: str) -> dict:
    fd = os.open(ledger, os.O_CREAT | os.O_RDWR, 0o644)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX)
        active = active_leases(read_locked(fd))
        if lease_id not in active:
            raise Refusal("lease-not-active")
        event = {"schema": "futon.cascade-task-lease/v1", "kind": "lease/closed",
                 "lease_id": lease_id, "actor": actor, "closed_at": now()}
        append_locked(fd, event)
        return event
    finally:
        fcntl.flock(fd, fcntl.LOCK_UN)
        os.close(fd)


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--model", type=Path, default=DEFAULT_MODEL)
    parser.add_argument("--ledger", type=Path, default=DEFAULT_LEDGER)
    parser.add_argument("--open", dest="open_id")
    parser.add_argument("--close", dest="close_id")
    parser.add_argument("--task")
    parser.add_argument("--actor", required=True)
    parser.add_argument("--role", choices=("author", "integrator", "reviewer", "read-only"))
    parser.add_argument("--certificate")
    args = parser.parse_args()
    if bool(args.open_id) == bool(args.close_id):
        parser.error("choose exactly one of --open or --close")
    try:
        if args.open_id:
            if not args.task or not args.role:
                parser.error("--open requires --task and --role")
            model = json.loads(args.model.read_text())
            event = open_lease(args.ledger, model, lease_id=args.open_id, task_id=args.task,
                               actor=args.actor, role=args.role, certificate=args.certificate,
                               mutating=args.role in {"author", "integrator"})
        else:
            event = close_lease(args.ledger, lease_id=args.close_id, actor=args.actor)
    except Refusal as exc:
        print(json.dumps({"accepted": False, "reason": str(exc)}, sort_keys=True))
        raise SystemExit(2)
    print(json.dumps({"accepted": True, "event": event}, sort_keys=True))


if __name__ == "__main__":
    main()
