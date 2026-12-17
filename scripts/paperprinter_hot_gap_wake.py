#!/usr/bin/env python3
"""Issue one non-overlapping 30-minute Agency wake for the hot-gap loop."""

import argparse
import json
import os
import tempfile
from datetime import datetime, timezone
from pathlib import Path
from urllib.request import Request, urlopen


TERMINAL = {"done", "failed", "cancelled", "timed-out"}
QUEUE_TERMINAL = {"validated-fixed", "closed-not-a-problem"}


def latest_job_id(item):
    return (item.get("successor3_job_id") or item.get("successor2_job_id") or
            item.get("successor_job_id") or item.get("job_id"))


def actionable(item):
    state = item.get("state")
    if state in QUEUE_TERMINAL:
        return False
    if state == "blocked-authority-decision" and item.get("rearm_condition"):
        return False
    return True


def request_json(url, body=None):
    data = json.dumps(body).encode() if body is not None else None
    request = Request(url, data=data, headers={"Content-Type": "application/json"})
    with urlopen(request, timeout=30) as response:
        return json.load(response)


def atomic_write(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", dir=path.parent, prefix=".hot-gap-wake.",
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
    parser.add_argument("--state", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/hot-gap-wake-state.json"))
    parser.add_argument("--base", default="http://localhost:7070")
    args = parser.parse_args(argv)
    state = json.loads(args.state.read_text()) if args.state.exists() else {}
    prior = state.get("wake_job_id")
    if prior:
        job = request_json(f"{args.base}/api/alpha/invoke/jobs/{prior}").get("job", {})
        if job.get("state") not in TERMINAL:
            state["last_skip"] = "prior-wake-still-active"
            state["checked_at"] = datetime.now(timezone.utc).isoformat()
            atomic_write(args.state, state)
            return 0

    queue = json.loads(args.queue.read_text())
    observations = []
    for item in queue.get("sequence", []):
        job_id = latest_job_id(item)
        live = None
        if job_id:
            live = request_json(f"{args.base}/api/alpha/invoke/jobs/{job_id}").get("job", {})
        observations.append({
            "id": item["id"], "queue_state": item.get("state"),
            "worker": item.get("worker"), "job_id": job_id,
            "job_state": live.get("state") if live else None,
            "started_at": live.get("started-at") if live else None,
            "finished_at": live.get("finished-at") if live else None,
        })
    if not any(actionable(item) for item in queue.get("sequence", [])):
        atomic_write(args.state, {
            "schema": "paperprinter-hot-gap-wake/v1",
            "last_skip": "quiescent-no-actionable-items",
            "checked_at": datetime.now(timezone.utc).isoformat(),
            "observations": observations,
            "rearm_conditions": [item.get("rearm_condition") for item in
                                 queue.get("sequence", []) if item.get("rearm_condition")],
        })
        return 0
    prompt = """PAPERPRINTER HOT-GAP 30-MINUTE WAKE
Reconcile the durable queue at /home/joe/code/futon3c/config/paperprinter-hot-gap-map-queue.json against the live jobs below. Do not merely report.
For every terminal job, inspect its complete return and evidence, record the lifecycle transition, verify the stated gate, and dispatch the next required repair/review stage when closure is not yet proved. For stalled or failed jobs, diagnose and take the smallest warranted corrective action. Refresh the public board. Preserve the only terminal outcomes: validated-fixed or evidence-backed closed-not-a-problem. Never treat ready as active; active requires a live job ID. Exclude Codex-17 and Codex-25 from dispatch.
Live observations:
""" + json.dumps(observations, indent=2)
    response = request_json(f"{args.base}/api/alpha/bell", {
        "agent-id": "codex-33", "caller": "paperprinter-hot-gap-watch",
        "mode": "work", "timeout-ms": 14_400_000, "prompt": prompt,
    })
    job_id = response.get("job-id") or response.get("job_id")
    if not job_id:
        raise SystemExit(f"wake dispatch returned no job id: {response}")
    atomic_write(args.state, {
        "schema": "paperprinter-hot-gap-wake/v1",
        "wake_job_id": job_id,
        "dispatched_at": datetime.now(timezone.utc).isoformat(),
        "observations": observations,
    })
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
