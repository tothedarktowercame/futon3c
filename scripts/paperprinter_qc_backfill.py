#!/usr/bin/env python3
"""Backfill durable QC outcomes from retained Agency job results."""

import argparse
import fcntl
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).parent))
import paperprinter_scheduler as scheduler


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--state", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/scheduler/state.json"))
    parser.add_argument("--lock", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/scheduler/scheduler.lock"))
    parser.add_argument("--base", default="http://127.0.0.1:7070")
    args = parser.parse_args()
    updated = errors = 0
    iterations = {}
    with args.lock.open("w") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        state = scheduler.load_state(args.state)
        for record in state["qc_history"]:
            page = record.get("page")
            iterations[page] = iterations.get(page, 0) + 1
            record.setdefault("qc_iteration", iterations[page])
            if record.get("qc_outcome"):
                continue
            try:
                job = scheduler.job_state(args.base, record["qc_job_id"])
                outcome = scheduler.parse_qc_result(job)
                record["qc_outcome"] = outcome
                record["gate_successor_task_id"] = (
                    outcome["successor_task_id"] if outcome["successor_kind"] == "gate" else None)
                started = job.get("started-at")
                finished = job.get("finished-at")
                try:
                    elapsed = (scheduler.datetime.fromisoformat(finished.replace("Z", "+00:00")) -
                               scheduler.datetime.fromisoformat(started.replace("Z", "+00:00"))).total_seconds()
                except (AttributeError, TypeError, ValueError):
                    elapsed = None
                record["elapsed_seconds"] = elapsed
                record["core_seconds"] = None if elapsed is None else elapsed * scheduler.LANE_CORES
                state["tasks"].setdefault(record["task_id"], {})["qc_outcome"] = outcome
                updated += 1
            except Exception as error:
                record["qc_backfill_error"] = f"{type(error).__name__}: {error}"
                errors += 1
        scheduler.atomic_json(args.state, state)
    print(json.dumps({"updated": updated, "errors": errors,
                      "total": len(state["qc_history"])}, sort_keys=True))
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
