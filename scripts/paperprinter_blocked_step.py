#!/usr/bin/env python3
"""Persist and dispatch one resumable blocked-page diagnostic render step."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time
from datetime import datetime, timezone
from urllib.request import Request, urlopen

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
    page = state["current"]
    retry = state.get("retry", {}).get("count", 0)
    continuation = state.get("continuation") or {}
    batch_pages = (continuation.get("assessment_pages")
                   if continuation.get("after_current") == "batch-assessment-wave" else None)
    is_batch = bool(batch_pages and page == batch_pages[0])
    run = (f"R5-2c375a1-blocked-batch-v{retry + 1}" if is_batch
           else f"R5-2c375a1-blocked-{page}-v{retry + 1}")
    page_list = state_path.parent / "blocked-render-page.txt"
    page_list.write_text("\n".join(batch_pages if is_batch else [page]) + "\n")
    concurrency = continuation.get("assessment_concurrency", 4) if is_batch else 1
    # The first concurrent assessment established that two cores per heavyweight page caused
    # CPU contention, a renderer segfault, and phase totals longer than the old outer envelope.
    # The final bounded retry remains concurrent but gives each affected page its declared
    # four-core task envelope and sizes the outer timeout from those retained measurements.
    cores_per_page = (4 if is_batch and retry >= 2 else
                      continuation.get("cores_per_page", 2) if is_batch else 2)
    outer_timeout = 3000 if is_batch and retry >= 2 else 1700
    cores = list(range(12, 12 + concurrency * cores_per_page)) if is_batch else [24, 25]
    command = (
        f"exec taskset -c {','.join(map(str, cores))} env PAPERPRINTER_TRACE=1 PROOF_TIMEOUT=1200 "
        f"TIMEOUT={outer_timeout} HEAVY_TOKENS=2 HEAVY_PRIO=10 "
        f"bash corpus-run5.sh {WORKTREE} {run} {concurrency} "
        f"{page_list}"
    )
    state["intent"] = {
        "dispatch/id": f"blocked-render-{page}-r{retry}",
        "dispatch/action": "render-page-batch" if is_batch else "render-page",
        "dispatch/parameters": {
            "page": page, "pages": batch_pages if is_batch else [page],
            "run": run, "cores": cores, "concurrency": concurrency,
            "trace": True, "rule_timing": True, "proof_timeout_seconds": 1200,
            "outer_timeout_seconds": outer_timeout, "cores_per_page": cores_per_page,
            "worktree_tip": git_tip(WORKTREE),
            "command": command,
        },
        "pre-state/version": state["version"],
        "pre-state/digest": digest(pre_state),
        "expected/postcondition": {
            "success": ("all page records exist and are nonempty: " + ",".join(batch_pages)
                        if is_batch else
                        f"{CORPUS}/runs/{run}/rows/{page}.records.jsonl exists and is nonempty"),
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
         "--agent", "codex-33", "--label", f"paperprinter-blocked-{params['page']}-v{state['retry']['count'] + 1}",
         "--dir", str(CORPUS)], capture_output=True, text=True, check=True)
    intent["status"] = "dispatched"
    intent["dispatched_at"] = now()
    intent["port/result"] = result.stdout.strip()
    match = __import__("re").search(r':id "([^"]+)"', result.stdout)
    pid_match = __import__("re").search(r':pid (\d+)', result.stdout)
    if not match:
        raise SystemExit("dispatch succeeded but returned no durable job id")
    intent["agency_job_id"] = match.group(1)
    intent["process_pid"] = int(pid_match.group(1)) if pid_match else None
    state["version"] += 1
    state["updated_at"] = now()
    atomic_json(state_path, state)
    print(result.stdout.strip())


def request_json(url, body=None):
    request = Request(url, data=json.dumps(body).encode() if body is not None else None,
                      headers={"Content-Type": "application/json"},
                      method="POST" if body is not None else "GET")
    with urlopen(request, timeout=15) as response:
        return json.load(response)


def park(state_path):
    state = json.loads(state_path.read_text())
    intent = state.get("intent") or {}
    if not intent.get("agency_job_id"):
        match = __import__("re").search(r':id "([^"]+)"', intent.get("port/result", ""))
        if match:
            intent["agency_job_id"] = match.group(1)
    if not intent.get("process_pid"):
        match = __import__("re").search(r':pid (\d+)', intent.get("port/result", ""))
        if match:
            intent["process_pid"] = int(match.group(1))
    if intent.get("status") != "dispatched" or not intent.get("agency_job_id"):
        raise SystemExit("refusing: no dispatched render intent to park on")
    if not intent.get("process_pid"):
        raise SystemExit("refusing: dispatched render has no process pid for park bridge")
    if intent.get("park_id"):
        print(json.dumps({"ok": True, "existing_park_id": intent["park_id"]}))
        return
    agents = request_json("http://127.0.0.1:7070/api/alpha/agents")
    agent = (agents.get("agents") or {}).get("codex-33")
    if not agent or not agent.get("session-id"):
        raise SystemExit("refusing: codex-33 has no registered session")
    page = intent["dispatch/parameters"]["page"]
    pages = intent["dispatch/parameters"].get("pages", [page])
    if len(pages) > 1:
        payload = (
            f"BLOCKED RENDER BATCH resumed for {','.join(pages)}. Reconcile durable state at {state_path}; "
            "inspect every page's records, stack trace, render timing and incremental rule timing. "
            "Aggregate recurring inefficiencies, implement and test shared improvements once, and rerun only "
            "affected pages. Preserve isolated artifacts and record a typed blocker for any page that exhausts "
            "its assessment. Do not silently fall back to serial dispatch. Stop only for a typed blocker "
            "requiring Joe, or after the ordered corpus is complete.")
    else:
        payload = (
        f"BLOCKED RENDER STEP resumed for {page}. Reconcile durable state at {state_path}; "
        "inspect the completed render records, stack trace, render timing and incremental rule timing. "
        "If the postcondition holds, record measurements and advance exactly one page in the persisted "
        "order. If the trace shows a reusable inefficiency, implement and test one focused printer "
        "improvement, increment retry state, rerun the same page, and park on that retry; permit at most "
        "two focused retries per page before recording a typed blocker. Never run two "
        "diagnostic renders concurrently. On every new dispatch register the next Agency park. Stop only "
        "for a typed blocker requiring Joe, or after the ordered corpus is complete.")
    response = request_json("http://127.0.0.1:7070/api/alpha/park", {
        "agent": "codex-33", "session": agent["session-id"], "surface": "emacs-repl",
        "mode": "between-turn", "awaiting": [intent["agency_job_id"]],
        "deadline-ms": int(time.time() * 1000) + 3 * 60 * 60 * 1000,
        "payload": payload,
    })
    if not response.get("ok"):
        raise SystemExit(f"park refused: {response}")
    intent["park_id"] = response.get("park-id") or response.get("id")
    intent["parked_at"] = now()
    bridge = subprocess.run(
        [str(REPO / "scripts/bg.py"), "launch",
         (f"exec python3 {REPO / 'scripts/paperprinter_bg_park_bridge.py'} "
          f"--pid {intent['process_pid']} --dep-id {intent['agency_job_id']}"),
         "--agent", "codex-33", "--label", f"paperprinter-park-bridge-{page}",
         "--dir", str(REPO)], capture_output=True, text=True, check=True)
    intent["park_bridge/result"] = bridge.stdout.strip()
    state["updated_at"] = now()
    atomic_json(state_path, state)
    print(json.dumps(response, indent=2, sort_keys=True))


def reconcile(state_path, outcome, reason=None):
    state = json.loads(state_path.read_text())
    intent = state.get("intent") or {}
    if intent.get("status") != "dispatched":
        raise SystemExit("refusing: no dispatched intent to reconcile")
    params = intent["dispatch/parameters"]
    page, run = params["page"], params["run"]
    records = CORPUS / "runs" / run / "rows" / f"{page}.records.jsonl"
    timing = CORPUS / "runs" / run / "rows" / f"{page}.rule-timing.jsonl"
    result = CORPUS / "runs" / run / "results.tsv"
    measurements = {"records_bytes": records.stat().st_size if records.exists() else 0,
                    "rule_timing_bytes": timing.stat().st_size if timing.exists() else 0,
                    "result": result.read_text().strip() if result.exists() else None}
    if timing.exists():
        events = [json.loads(line) for line in timing.read_text().splitlines()]
        finished = [event for event in events if event.get("event") == "finish"]
        totals = {}
        for event in finished:
            totals[event["rule"]] = totals.get(event["rule"], 0) + event.get("elapsed_seconds", 0)
        measurements["rule_finished"] = len(finished)
        measurements["rule_seconds"] = {key: round(value, 3) for key, value in sorted(totals.items())}
    history = state.setdefault("history", [])
    history.append({"page": page, "run": run, "outcome": outcome, "reason": reason,
                    "measurements": measurements, "intent": intent, "reconciled_at": now()})
    if outcome == "retry":
        if state["retry"]["count"] >= 2:
            raise SystemExit("refusing: per-page retry limit reached")
        state["retry"] = {"count": state["retry"]["count"] + 1, "reason": reason}
    elif outcome == "success":
        if not records.is_file() or records.stat().st_size == 0:
            raise SystemExit("refusing: success postcondition is not satisfied")
        state.setdefault("completed", {})[page] = {"run": run, "measurements": measurements,
                                                   "postcondition": "records-retained"}
        index = state["order"].index(page)
        state["current"] = state["order"][index + 1] if index + 1 < len(state["order"]) else None
        state["retry"] = {"count": 0, "reason": None}
    else:
        raise SystemExit(f"unknown reconcile outcome {outcome}")
    state["intent"] = None
    state["version"] += 1
    state["updated_at"] = now()
    atomic_json(state_path, state)
    print(json.dumps({"page": page, "outcome": outcome, "current": state["current"],
                      "retry": state["retry"], "measurements": measurements}, indent=2))


def reconcile_batch(state_path, reason=None):
    state = json.loads(state_path.read_text())
    intent = state.get("intent") or {}
    params = intent.get("dispatch/parameters") or {}
    pages = params.get("pages") or []
    if intent.get("status") != "dispatched" or len(pages) < 2:
        raise SystemExit("refusing: no dispatched batch intent to reconcile")
    run = params["run"]
    run_dir = CORPUS / "runs" / run
    results = run_dir / "results.tsv"
    result_lines = results.read_text().splitlines() if results.exists() else []
    affected = []
    batch_measurements = {}
    for page in pages:
        records = run_dir / "rows" / f"{page}.records.jsonl"
        timing = run_dir / "rows" / f"{page}.rule-timing.jsonl"
        line = next((row for row in result_lines if f"\t{page}\t" in row), None)
        measurement = {
            "records_bytes": records.stat().st_size if records.exists() else 0,
            "rule_timing_bytes": timing.stat().st_size if timing.exists() else 0,
            "result": line,
        }
        if timing.exists():
            totals = {}
            finished = []
            for raw in timing.read_text().splitlines():
                event = json.loads(raw)
                if event.get("event") == "finish":
                    finished.append(event)
                    totals[event["rule"]] = totals.get(event["rule"], 0) + event.get("elapsed_seconds", 0)
            measurement["rule_finished"] = len(finished)
            measurement["rule_seconds"] = {key: round(value, 3) for key, value in sorted(totals.items())}
        batch_measurements[page] = measurement
        if records.is_file() and records.stat().st_size:
            state.setdefault("completed", {})[page] = {
                "run": run, "measurements": measurement, "postcondition": "records-retained"}
        else:
            affected.append(page)
    state.setdefault("history", []).append({
        "pages": pages, "run": run, "outcome": "partial" if affected else "success",
        "reason": reason, "measurements": batch_measurements, "intent": intent,
        "reconciled_at": now(),
    })
    if affected:
        if state.get("retry", {}).get("count", 0) >= 2:
            raise SystemExit("refusing: batch retry limit reached")
        state["current"] = affected[0]
        state["retry"] = {"count": state.get("retry", {}).get("count", 0) + 1,
                          "reason": reason}
        state.setdefault("continuation", {})["assessment_pages"] = affected
        state["continuation"]["after_current"] = "batch-assessment-wave"
        state["continuation"]["assessment_concurrency"] = len(affected)
    else:
        state["current"] = None
        state["retry"] = {"count": 0, "reason": None}
    state["intent"] = None
    state["version"] += 1
    state["updated_at"] = now()
    atomic_json(state_path, state)
    print(json.dumps({"run": run, "completed": [p for p in pages if p not in affected],
                      "affected": affected, "retry": state["retry"]}, indent=2))


def exhaust_batch(state_path, reason=None):
    """Close the final batch assessment, preserving successes and typed page blockers."""
    state = json.loads(state_path.read_text())
    intent = state.get("intent") or {}
    params = intent.get("dispatch/parameters") or {}
    pages = params.get("pages") or []
    if intent.get("status") != "dispatched" or len(pages) < 2:
        raise SystemExit("refusing: no dispatched batch intent to exhaust")
    if state.get("retry", {}).get("count", 0) < 2:
        raise SystemExit("refusing: batch assessment retry allowance is not exhausted")
    run = params["run"]
    run_dir = CORPUS / "runs" / run
    result_lines = (run_dir / "results.tsv").read_text().splitlines()
    completed, blocked, measurements = [], [], {}
    for page in pages:
        records = run_dir / "rows" / f"{page}.records.jsonl"
        timing = run_dir / "rows" / f"{page}.rule-timing.jsonl"
        line = next((row for row in result_lines if f"\t{page}\t" in row), None)
        totals, slowest = {}, []
        if timing.exists():
            for raw in timing.read_text().splitlines():
                event = json.loads(raw)
                if event.get("event") != "finish":
                    continue
                elapsed = event.get("elapsed_seconds", 0)
                totals[event["rule"]] = totals.get(event["rule"], 0) + elapsed
                slowest.append((elapsed, event["rule"], event.get("declaration")))
        measurement = {
            "records_bytes": records.stat().st_size if records.exists() else 0,
            "rule_timing_bytes": timing.stat().st_size if timing.exists() else 0,
            "result": line,
            "rule_seconds": {key: round(value, 3) for key, value in sorted(totals.items())},
            "slowest_checks": [
                {"seconds": round(seconds, 3), "rule": rule, "declaration": declaration}
                for seconds, rule, declaration in sorted(slowest, reverse=True)[:5]],
        }
        measurements[page] = measurement
        if records.is_file() and records.stat().st_size:
            completed.append(page)
            state.setdefault("completed", {})[page] = {
                "run": run, "measurements": measurement, "postcondition": "records-retained"}
        else:
            blocker = {
                "page": page, "type": "rule-check-complexity",
                "status": "assessment-exhausted", "run": run,
                "reason": reason, "measurements": measurement,
                "evidence_dir": str(run_dir / "fail" / page), "recorded_at": now(),
            }
            blocked.append(page)
            state.setdefault("blockers", {})[page] = blocker
    state.setdefault("history", []).append({
        "pages": pages, "run": run, "outcome": "exhausted",
        "reason": reason, "completed": completed, "blocked": blocked,
        "measurements": measurements, "intent": intent, "reconciled_at": now(),
    })
    state["current"] = None
    state["retry"] = {"count": 0, "reason": None}
    state["intent"] = None
    state["version"] += 1
    state["updated_at"] = now()
    atomic_json(state_path, state)
    print(json.dumps({"run": run, "completed": completed, "blocked": blocked}, indent=2))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("action", choices=("prepare", "dispatch", "park", "retry", "advance",
                                           "reconcile-batch", "exhaust-batch"))
    parser.add_argument("--state", type=Path, default=STATE)
    parser.add_argument("--reason")
    args = parser.parse_args()
    if args.action == "exhaust-batch":
        exhaust_batch(args.state, args.reason)
    elif args.action == "reconcile-batch":
        reconcile_batch(args.state, args.reason)
    elif args.action in ("retry", "advance"):
        reconcile(args.state, "retry" if args.action == "retry" else "success", args.reason)
    else:
        {"prepare": prepare, "dispatch": dispatch, "park": park}[args.action](args.state)


if __name__ == "__main__":
    main()
