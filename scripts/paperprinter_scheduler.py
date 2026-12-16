#!/usr/bin/env python3
"""Bounded, durable PaperPrinter page dispatcher.

Codex-33 owns queue admission and QC.  This process owns the hot path from a
validated ready task to an Agency job, and replenishes work without waiting for
the coordinator's conversational inbox.
"""

import argparse
import csv
import fcntl
import json
import os
from pathlib import Path
import tempfile
from datetime import datetime, timezone
from urllib.error import HTTPError, URLError
from urllib.parse import quote
from urllib.request import Request, urlopen

SCHEMA = "paperprinter-scheduler/v1"
EXCLUDED_AGENTS = {"codex-17", "codex-23", "codex-24", "codex-25"}
AUTO_AGENTS = ("codex-20", "codex-21", "codex-22", "codex-26", "codex-27")
QC_AGENTS = ("codex-18", "codex-19", "codex-20", "codex-21", "codex-22", "codex-26")
QC_TARGET_LANES = 3
LANE_CORES = 4
RECORD_RUNS = (
    "R5-2c375a1",
    "R5-2c375a1-memo34",
    "R5-2c375a1-alignment-unblock",
    "R5-2c375a1-alignment-traced-retry",
    "R5-2c375a1-blocked-a97J03-v1",
    "R5-2c375a1-blocked-a97J03-v2",
    "R5-2c375a1-blocked-a97J03-v3",
    "R5-2c375a1-blocked-a97J03-v4",
    "R5-2c375a1-blocked-m95J02-v1",
)
LIVE_STATES = {"queued", "running", "in-progress", "pending", "delivering"}
TERMINAL_STATES = {"done", "completed", "failed", "cancelled", "canceled", "timeout", "refused"}


class SchedulerError(RuntimeError):
    def __init__(self, layer, operation, cause, task_id=None, agent_id=None):
        super().__init__(cause)
        self.detail = {"error/layer": layer, "error/operation": operation,
                       "error/cause": str(cause), "error/task-id": task_id,
                       "error/agent-id": agent_id, "error/propagated": True}


def utc_now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def atomic_json(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    data = (json.dumps(value, indent=2, sort_keys=True) + "\n").encode()
    with tempfile.NamedTemporaryFile(dir=path.parent, prefix=f".{path.name}.", delete=False) as stream:
        stream.write(data); stream.flush(); os.fchmod(stream.fileno(), 0o644); os.fsync(stream.fileno())
        temporary = Path(stream.name)
    os.replace(temporary, path)


def request_json(base, path, body=None, operation="request", task=None):
    request = Request(base.rstrip("/") + path,
                      data=json.dumps(body).encode() if body is not None else None,
                      headers={"Content-Type": "application/json", "Accept": "application/json"},
                      method="POST" if body is not None else "GET")
    try:
        with urlopen(request, timeout=15) as response:
            if response.status not in (200, 201, 202):
                raise SchedulerError("transport", operation, f"HTTP {response.status}",
                                     task and task.get("task_id"), task and task.get("agent"))
            return json.load(response)
    except SchedulerError:
        raise
    except HTTPError as error:
        raise SchedulerError("transport", operation, f"HTTP {error.code}: {error.read().decode(errors='replace')[:400]}",
                             task and task.get("task_id"), task and task.get("agent")) from error
    except (URLError, OSError, ValueError) as error:
        raise SchedulerError("transport", operation, error,
                             task and task.get("task_id"), task and task.get("agent")) from error


def load_queue(path):
    tasks = []
    seen = set()
    with path.open() as stream:
        for number, line in enumerate(stream, 1):
            if not line.strip():
                continue
            try:
                task = json.loads(line)
            except ValueError as error:
                raise SchedulerError("integrity", "load-queue", f"line {number}: {error}") from error
            required = {"task_id", "page", "agent", "core_limit", "kind"}
            if (not required <= set(task) or not isinstance(task["kind"], str) or
                    not task["kind"].strip() or
                    (task["kind"] != "author" and not task.get("prompt"))):
                raise SchedulerError("validation", "validate-task", f"line {number}: invalid task shape")
            if task["task_id"] in seen or not isinstance(task["core_limit"], int) or task["core_limit"] <= 0:
                raise SchedulerError("integrity", "validate-task", f"line {number}: duplicate id or invalid cores")
            seen.add(task["task_id"]); tasks.append(task)
    return tasks


def records_path(page):
    root = Path("/home/joe/storage/paperprinter-corpus/runs")
    return next((root / run / "rows" / f"{page}.records.jsonl" for run in RECORD_RUNS
                 if (root / run / "rows" / f"{page}.records.jsonl").is_file()), None)


def discover_pending_tasks(manifest, state, existing):
    """Derive durable author candidates from pending publication rows."""
    if not manifest.is_file():
        raise SchedulerError("transport", "discover-pending", f"missing manifest {manifest}")
    known_ids = {task["task_id"] for task in existing}
    known_pages = {record["page"] for record in state["tasks"].values()}
    tasks = []
    with manifest.open(newline="") as stream:
        rows = list(csv.DictReader(stream, delimiter="\t"))
    for row in rows:
        page = row.get("page")
        if row.get("evidence") != "pending" or not page or page in known_pages:
            continue
        record_path = records_path(page)
        inputs = [Path(f"/home/joe/code/apm-lean/problems/{page}/lean/Main.lean"),
                  Path(f"/home/joe/storage/paperprinter-corpus/decls/{page}.decls.tsv")]
        if not all(path.is_file() for path in inputs) or record_path is None:
            continue
        task_id = f"aligned-page-{page}-scheduler-auto-v1"
        if task_id in known_ids:
            continue
        agent = AUTO_AGENTS[len(tasks) % len(AUTO_AGENTS)]
        tasks.append({"task_id": task_id, "page": page, "agent": agent,
                      "core_limit": 4, "kind": "author", "source": "pending-manifest",
                      "records_path": str(record_path)})
    return tasks


def prompt_for(task):
    if task.get("prompt"):
        return task["prompt"]
    page = task["page"]
    if task["kind"] != "author":
        raise SchedulerError("validation", "render-prompt", "non-author task requires explicit prompt",
                             task["task_id"], task["agent"])
    record_path = (task.get("records_path") or records_path(page) or
                   Path(f"/home/joe/storage/paperprinter-corpus/runs/R5-2c375a1/rows/{page}.records.jsonl"))
    return f"""HANDOFF_ID: {task['task_id']}
Produce the aligned-LaTeX page for {page} from:
- Lean: /home/joe/code/apm-lean/problems/{page}/lean/Main.lean
- declarations: /home/joe/storage/paperprinter-corpus/decls/{page}.decls.tsv
- records: {record_path}
Use an isolated page worktree. Hard envelope <={task['core_limit']} cores and 30 minutes wall. Commit the best faithful page packet with Mission: paperprinter-alignment-second-half. Return PAGE PACKET READY FOR INDEPENDENT REVIEW or DEADLINE MISS with exact remaining declarations. Do not edit state, epoch, authority, pins, publication, dashboard, or other pages; do not claim acceptance.
This task was admitted by Codex-33's durable QC queue and dispatched programmatically by the PaperPrinter scheduler."""


def initial_state():
    return {"schema": SCHEMA, "updated_at": None, "tasks": {}, "failures": [],
            "qc_pending": [], "qc_inflight": None, "qc_history": []}


def load_state(path):
    if not path.exists():
        return initial_state()
    try:
        value = json.loads(path.read_text())
    except (OSError, ValueError) as error:
        raise SchedulerError("integrity", "load-state", error) from error
    if value.get("schema") != SCHEMA or not isinstance(value.get("tasks"), dict):
        raise SchedulerError("integrity", "load-state", "schema/tasks differ")
    value.setdefault("qc_pending", [])
    value.setdefault("qc_inflight", None)
    value.setdefault("qc_history", [])
    return value


def external_live_cores(path, state):
    try:
        feed = json.loads(path.read_text())
    except (OSError, ValueError) as error:
        raise SchedulerError("transport", "load-live-feed", error) from error
    if feed.get("health") != "ok" or not isinstance(feed.get("page_rows"), list):
        raise SchedulerError("integrity", "load-live-feed", "live feed is unavailable or malformed")
    owned = {record.get("job_id") for record in state["tasks"].values()
             if record.get("status") == "dispatched"}
    owned.update(record.get("qc_job_id") for record in state.get("qc_inflights", []))
    rows = list(feed["page_rows"]) + list(feed.get("global_rows") or [])
    return sum(row.get("core_limit") or 0 for row in rows
               if row.get("agency_job_id") not in owned)


def job_state(base, job_id):
    envelope = request_json(base, "/api/alpha/invoke/jobs/" + quote(job_id, safe=""), operation="query-job")
    job = envelope.get("job") if isinstance(envelope, dict) else None
    if not isinstance(job, dict) or job.get("job-id") != job_id:
        raise SchedulerError("identity", "query-job", f"job identity differs for {job_id}")
    return job


def dispatch(base, task):
    body = {"agent-id": task["agent"], "caller": "paperprinter-scheduler",
            "mode": "work", "timeout-ms": 14_400_000, "prompt": prompt_for(task)}
    response = request_json(base, "/api/alpha/bell", body, "dispatch", task)
    job_id = response.get("job-id") or response.get("job_id")
    if not job_id:
        raise SchedulerError("invocation", "dispatch", f"missing job-id: {response}",
                             task["task_id"], task["agent"])
    return job_id


def dispatch_qc(base, item, reviewer="codex-33"):
    prompt = f"""HANDOFF_ID: paperprinter-qc-{item['task_id']}
QC exactly one completed PaperPrinter scheduler handoff:
- task: {item['task_id']}
- page: {item['page']}
- author job: {item['job_id']}
- terminal state: {item['terminal_state']}
Inspect the author job result, artifact/commit, and recorded acceptance contract. Record a PASS, CHANGES REQUIRED, failure disposition, or exact blocker. If a distinct review/repair/gate task is warranted, append exactly one fully specified successor to /home/joe/storage/paperprinter-aligned/campaign/scheduler/ready.jsonl; do not dispatch it manually. Preserve author/reviewer separation and Mission: paperprinter-alignment-second-half trailers. Consume no other qc_pending item in this turn. Return the disposition and any admitted successor task id."""
    task = {"task_id": f"qc-{item['task_id']}", "agent": reviewer}
    body = {"agent-id": reviewer, "caller": "paperprinter-qc-conveyor",
            "mode": "work", "timeout-ms": 14_400_000, "prompt": prompt}
    response = request_json(base, "/api/alpha/bell", body, "dispatch-qc", task)
    job_id = response.get("job-id") or response.get("job_id")
    if not job_id:
        raise SchedulerError("invocation", "dispatch-qc", f"missing job-id: {response}",
                             item["task_id"], "codex-33")
    return job_id


def qc_tick(state, base, now=None, dispatch_fn=dispatch_qc, job_fn=job_state,
            reviewers=QC_AGENTS, max_inflight=1):
    """Fan independent QC items across bounded reviewer lanes."""
    now = now or utc_now()
    inflights = state.get("qc_inflights")
    if inflights is None:
        inflights = [state["qc_inflight"]] if state.get("qc_inflight") else []
    for inflight in inflights:
        inflight.setdefault("reviewer", "codex-33")
    survivors = []
    for inflight in inflights:
        job = job_fn(base, inflight["qc_job_id"])
        status = job.get("state") or job.get("status")
        if status in LIVE_STATES:
            survivors.append(inflight)
            continue
        if status not in TERMINAL_STATES:
            raise SchedulerError("invocation", "reconcile-qc", f"unknown job state {status!r}",
                                 inflight["task_id"], inflight["reviewer"])
        state.setdefault("qc_history", []).append({**inflight, "terminal_state": status,
                                                    "finished_at": now})
        state["qc_pending"] = [item for item in state["qc_pending"]
                               if item["task_id"] != inflight["task_id"]]
    inflights = survivors
    busy = {item["reviewer"] for item in inflights}
    active_ids = {item["task_id"] for item in inflights}
    for item in state["qc_pending"]:
        if len(inflights) >= max_inflight:
            break
        if item["task_id"] in active_ids:
            continue
        author = state["tasks"].get(item["task_id"], {}).get("agent")
        reviewer = next((agent for agent in reviewers
                         if agent not in busy and agent != author and agent not in EXCLUDED_AGENTS), None)
        if reviewer is None:
            break
        qc_job_id = dispatch_fn(base, item, reviewer)
        inflights.append({**item, "reviewer": reviewer, "qc_job_id": qc_job_id,
                          "dispatched_at": now})
        busy.add(reviewer); active_ids.add(item["task_id"])
    state["qc_inflights"] = inflights
    state["qc_inflight"] = inflights[0] if inflights else None
    return state


def tick(queue, state, base, floor, ceiling, now=None, dispatch_fn=dispatch, job_fn=job_state,
         reserved_cores=0):
    now = now or utc_now()
    active_cores = reserved_cores
    busy_agents = set()
    busy_pages = set()
    for task_id, record in list(state["tasks"].items()):
        if record["status"] != "dispatched":
            continue
        job = job_fn(base, record["job_id"])
        status = job.get("state") or job.get("status")
        if status in LIVE_STATES:
            if record["page"] in busy_pages:
                raise SchedulerError("integrity", "reconcile-job",
                                     f"duplicate live page {record['page']}", task_id, record["agent"])
            active_cores += record["core_limit"]
            busy_agents.add(record["agent"]); busy_pages.add(record["page"])
        elif status in TERMINAL_STATES:
            record.update(status="terminal", terminal_state=status, finished_at=now)
            state["qc_pending"].append({"task_id": task_id, "page": record["page"],
                                        "job_id": record["job_id"], "terminal_state": status})
        else:
            raise SchedulerError("invocation", "reconcile-job", f"unknown job state {status!r}",
                                 task_id, record["agent"])
    for task in queue:
        if active_cores >= floor:
            break
        if (task["agent"] in EXCLUDED_AGENTS or task["task_id"] in state["tasks"] or
                task["agent"] in busy_agents or
                task["page"] in busy_pages):
            continue
        if active_cores + task["core_limit"] > ceiling:
            continue
        job_id = dispatch_fn(base, task)
        state["tasks"][task["task_id"]] = {**task, "prompt": prompt_for(task), "status": "dispatched",
                                                 "job_id": job_id, "dispatched_at": now}
        active_cores += task["core_limit"]
        busy_agents.add(task["agent"]); busy_pages.add(task["page"])
    state["updated_at"] = now
    state["active_cores"] = active_cores
    state["reserved_cores"] = reserved_cores
    state["floor"] = floor; state["ceiling"] = ceiling
    return state


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--queue", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/ready.jsonl"))
    parser.add_argument("--state", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/state.json"))
    parser.add_argument("--lock", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/scheduler.lock"))
    parser.add_argument("--failure-log", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/failures.jsonl"))
    parser.add_argument("--base", default="http://127.0.0.1:7070")
    parser.add_argument("--reserved-cores", type=int, default=0,
                        help="cores held by work outside this scheduler during migration")
    parser.add_argument("--live-status", type=Path, default=Path(
        "/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned/current/live-status.json"))
    parser.add_argument("--pending-manifest", type=Path, default=Path(
        "/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned/current/release-manifest.tsv"))
    parser.add_argument("--floor", type=int, default=24); parser.add_argument("--ceiling", type=int, default=26)
    args = parser.parse_args(argv)
    args.lock.parent.mkdir(parents=True, exist_ok=True)
    try:
        with args.lock.open("w") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
            state = load_state(args.state)
            reserved = max(args.reserved_cores, external_live_cores(args.live_status, state))
            queue = load_queue(args.queue)
            # Inputs that have just cleared the producer are the head of the
            # pipeline.  Do not starve them behind an accumulated downstream
            # review/repair queue.
            queue = discover_pending_tasks(args.pending_manifest, state, queue) + queue
            # The measured backlog is review-heavy.  Hold three scheduler QC
            # lanes and use the remaining floor for author/external work.  The
            # available-lane calculation makes transitions gradual: existing
            # author work drains before additional QC can enter the envelope.
            page_floor = max(0, args.floor - QC_TARGET_LANES * LANE_CORES)
            state = tick(queue, state, args.base, page_floor,
                         args.ceiling, reserved_cores=reserved)
            available_qc_lanes = max(0, (args.ceiling - state["active_cores"]) // LANE_CORES)
            qc_limit = min(QC_TARGET_LANES, available_qc_lanes)
            qc_limit = max(qc_limit, len(state.get("qc_inflights", [])))
            state = qc_tick(state, args.base, max_inflight=qc_limit)
            state["page_cores"] = state["active_cores"]
            state["qc_cores"] = LANE_CORES * len(state.get("qc_inflights", []))
            state["active_cores"] += state["qc_cores"]
            state["floor"] = args.floor
            atomic_json(args.state, state)
            print(json.dumps({"ok": True, "active_cores": state["active_cores"],
                              "dispatched": sum(r["status"] == "dispatched" for r in state["tasks"].values()),
                              "qc_pending": len(state["qc_pending"]),
                              "qc_inflight": bool(state.get("qc_inflight"))}))
            return 0
    except BlockingIOError:
        print(json.dumps({"ok": True, "recovery": "single-flight-already-running"}))
        return 0
    except SchedulerError as error:
        args.failure_log.parent.mkdir(parents=True, exist_ok=True)
        failure = error.detail | {"error/ts": utc_now()}
        with args.failure_log.open("a") as stream:
            stream.write(json.dumps(failure, sort_keys=True) + "\n")
        print(json.dumps({"ok": False, **failure}), file=os.sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
