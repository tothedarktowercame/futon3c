#!/usr/bin/env python3
"""Persist and dispatch one resumable blocked-page diagnostic render step."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile
from datetime import datetime, timezone

SCHEMA = "paperprinter-blocked-render-step/v1"
ORDER = ["a97J03", "m95J02", "m99J04", "t00A04", "m03J01", "t02A01"]
STATE = Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/blocked-render-state.json")
REPO = Path("/home/joe/code/futon3c")
WORKTREE = Path("/home/joe/worktrees/mfuton-share/claude-6-r5")
CORPUS = Path("/home/joe/storage/paperprinter-corpus")


def now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def atomic_json(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    encoded = (json.dumps(value, indent=2, sort_keys=True) + "\n").encode()
    with tempfile.NamedTemporaryFile(dir=path.parent, prefix=f".{path.name}.", delete=False) as out:
        out.write(encoded); out.flush(); os.fsync(out.fileno())
        temporary = Path(out.name)
    os.replace(temporary, path)


def digest(value):
    encoded = json.dumps(value, sort_keys=True, separators=(",", ":")).encode()
    return hashlib.sha256(encoded).hexdigest()


def git_tip(path):
    return subprocess.check_output(["git", "-C", str(path), "rev-parse", "HEAD"], text=True).strip()


def initial_state():
    return {
        "schema": SCHEMA,
        "version": 1,
        "order": ORDER,
        "current": "m95J02",
        "retry": {"count": 0, "reason": None},
        "completed": {
            "a97J03": {
                "baseline_seconds": 755,
                "optimized_seconds": 345,
                "postcondition": "render-records-retained",
                "checker_observation": "L1 dominated after incremental timing",
            }
        },
        "intent": None,
        "updated_at": now(),
    }


def prepare(state_path):
    if state_path.exists():
        state = json.loads(state_path.read_text())
    else:
        state = initial_state()
    if state.get("intent") and state["intent"].get("status") in {"prepared", "dispatched"}:
        raise SystemExit("refusing: an active intent already exists")
    pre_state = {key: value for key, value in state.items() if key != "intent"}
    run = "R5-2c375a1-blocked-m95J02-v1"
    command = (
        "exec taskset -c 24,25 env PAPERPRINTER_TRACE=1 PROOF_TIMEOUT=1200 "
        "TIMEOUT=1700 HEAVY_TOKENS=2 HEAVY_PRIO=10 "
        f"bash corpus-run5.sh {WORKTREE} {run} 1 "
        f"{REPO / 'scripts/paperprinter_blocked_m95J02.txt'}"
    )
    state["intent"] = {
        "dispatch/id": "blocked-render-m95J02-r0",
        "dispatch/action": "render-page",
        "dispatch/parameters": {
            "page": "m95J02", "run": run, "cores": [24, 25],
            "trace": True, "rule_timing": True, "proof_timeout_seconds": 1200,
            "outer_timeout_seconds": 1700, "worktree_tip": git_tip(WORKTREE),
            "command": command,
        },
        "pre-state/version": state["version"],
        "pre-state/digest": digest(pre_state),
        "expected/postcondition": {
            "success": f"{CORPUS}/runs/{run}/rows/m95J02.records.jsonl exists and is nonempty",
            "failure": "failure bundle retains renderer stack trace and rule-check-timing JSONL",
        },
        "status": "prepared", "prepared_at": now(),
    }
    state["updated_at"] = now()
    atomic_json(state_path, state)
    print(json.dumps(state["intent"], indent=2, sort_keys=True))


def dispatch(state_path):
    state = json.loads(state_path.read_text())
    intent = state.get("intent") or {}
    if intent.get("status") != "prepared":
        raise SystemExit("refusing: intent is not prepared")
    params = intent["dispatch/parameters"]
    if params.get("page") != state.get("current") or params.get("worktree_tip") != git_tip(WORKTREE):
        raise SystemExit("refusing: phase-intent-drift")
    existing = CORPUS / "runs" / params["run"]
    if existing.exists():
        raise SystemExit(f"refusing: run already exists: {existing}")
    result = subprocess.run(
        [str(REPO / "scripts/bg.py"), "launch", params["command"],
         "--agent", "codex-33", "--label", "paperprinter-blocked-m95J02-v1",
         "--dir", str(CORPUS)], capture_output=True, text=True, check=True)
    intent["status"] = "dispatched"
    intent["dispatched_at"] = now()
    intent["port/result"] = result.stdout.strip()
    state["version"] += 1
    state["updated_at"] = now()
    atomic_json(state_path, state)
    print(result.stdout.strip())


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("action", choices=("prepare", "dispatch"))
    parser.add_argument("--state", type=Path, default=STATE)
    args = parser.parse_args()
    (prepare if args.action == "prepare" else dispatch)(args.state)


if __name__ == "__main__":
    main()
