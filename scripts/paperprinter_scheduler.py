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
import re
from datetime import datetime, timezone
from urllib.error import HTTPError, URLError
from urllib.parse import quote
from urllib.request import Request, urlopen

SCHEMA = "paperprinter-scheduler/v1"
QC_RESULT_PREFIX = "QC_DISPOSITION_JSON:"
QC_DISPOSITIONS = {"PASS", "CHANGES_REQUIRED", "FAILURE", "BLOCKED"}
QC_DEFECT_CLASSES = {
    "coverage", "semantic-fidelity", "checker-trust", "render-determinism",
    "provenance", "marker-disposition", "artifact-integrity", "process",
}
EXCLUDED_AGENTS = {"codex-17", "codex-23", "codex-24", "codex-25"}
AUTO_AGENTS = ("codex-20", "codex-21", "codex-22", "codex-26", "codex-27")
QC_AGENTS = ("codex-18", "codex-19", "codex-20", "codex-21", "codex-22", "codex-26")
FLEX_AGENTS = ("codex-18", "codex-19", "codex-20", "codex-21", "codex-22",
               "codex-26", "codex-27", "codex-30", "codex-31")
LANE_CORES = 4
QC_TARGET_CORES = 13
PAGE_TARGET_CORES = 13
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
DELIVERY_GRACE_SECONDS = 120


class SchedulerError(RuntimeError):
    def __init__(self, layer, operation, cause, task_id=None, agent_id=None):
        super().__init__(cause)
        self.detail = {"error/layer": layer, "error/operation": operation,
                       "error/cause": str(cause), "error/task-id": task_id,
                       "error/agent-id": agent_id, "error/propagated": True}


def utc_now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def effective_job(job, now=None):
    """Turn a completed-but-stuck delivery into a terminal failure.

    Agency may leave a job in ``delivering`` after computation has a
    ``finished-at`` timestamp but no deliverable result.  That is briefly live
    while the return leg runs, but it must not reserve scheduler capacity
    forever.  Preserve the original state for diagnosis.
    """
    state = job.get("state") or job.get("status")
    finished = job.get("finished-at") or job.get("finished_at")
    if state != "delivering" or not finished:
        return job
    try:
        current = datetime.fromisoformat((now or utc_now()).replace("Z", "+00:00"))
        ended = datetime.fromisoformat(finished.replace("Z", "+00:00"))
    except (AttributeError, TypeError, ValueError):
        return job
    if (current - ended).total_seconds() <= DELIVERY_GRACE_SECONDS:
        return job
    return {**job, "state": "done" if job.get("result") else "failed",
            "scheduler/original-state": state,
            "scheduler/terminal-reason": ("delivered-result" if job.get("result")
                                           else "delivery-stalled-without-result")}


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
    fixed = next((root / run / "rows" / f"{page}.records.jsonl" for run in RECORD_RUNS
                  if (root / run / "rows" / f"{page}.records.jsonl").is_file()), None)
    if fixed:
        return fixed
    supplements = sorted(root.glob(f"R5-2c375a1-blocked-{page}-v*/rows/{page}.records.jsonl"),
                         key=lambda path: path.stat().st_mtime, reverse=True)
    return supplements[0] if supplements else None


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


def prioritize_terminal_recovery(queue, state):
    """Put latest blocked/failed page recovery ahead of ordinary FIFO work."""
    latest = {}
    for index, (task_id, record) in enumerate(state.get("tasks", {}).items()):
        page = record.get("page")
        if not page:
            continue
        ordering = (record.get("finished_at") or record.get("dispatched_at") or "", index)
        if page not in latest or ordering > latest[page][0]:
            latest[page] = (ordering, task_id, record)
    available = [task for task in queue if task["task_id"] not in state.get("tasks", {})]
    queue_by_id = {task["task_id"]: task for task in available}
    queued_pages = {task["page"] for task in available}
    priority_ids = []
    recoveries = []
    for _, source_id, record in latest.values():
        outcome = record.get("qc_outcome") or {}
        if outcome.get("disposition") not in {"BLOCKED", "FAILURE"}:
            continue
        successor = outcome.get("successor_task_id")
        if successor and successor in queue_by_id:
            priority_ids.append(successor)
            continue
        if successor or record["page"] in queued_pages:
            continue
        evidence = outcome.get("evidence") or "terminal outcome supplied no evidence"
        recovery_id = f"terminal-recovery-{source_id}"
        if recovery_id in state.get("tasks", {}):
            continue
        recoveries.append({
            "task_id": recovery_id,
            "page": record["page"],
            "agent": AUTO_AGENTS[len(recoveries) % len(AUTO_AGENTS)],
            "core_limit": LANE_CORES,
            "kind": "repair",
            "source": "latest-terminal-recovery-v1",
            "prompt": f"""HANDOFF_ID: {recovery_id}
Mission: paperprinter-alignment-second-half
Recover page {record['page']} from latest {outcome['disposition']} task {source_id}.
Recorded evidence: {evidence}
Inspect the named job, artifacts, commits, and page acceptance contract. Do not merely plan or repeat the disposition. Implement the smallest focused repair when a reproducible defect exists; if the recorded problem is not real, prove CLOSED_NOT_A_PROBLEM with page-specific evidence. Produce a durable commit/receipt and exact tests. Return VALIDATED_FIXED, one narrower CHANGES_REQUIRED successor, CLOSED_NOT_A_PROBLEM, or a typed blocker that genuinely requires Joe. Preserve Mission: paperprinter-alignment-second-half trailers.""",
        })
    priority = [queue_by_id[task_id] for task_id in dict.fromkeys(priority_ids)]
    selected = {task["task_id"] for task in priority}
    return priority + recoveries + [task for task in queue if task["task_id"] not in selected]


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


def dispatch_agent(task, busy_agents):
    """Use the recorded seat when possible; safely rehome flexible production work."""
    assigned = task["agent"]
    if assigned not in EXCLUDED_AGENTS and assigned not in busy_agents:
        return assigned
    if task["kind"] not in {"author", "repair", "supplier"}:
        return None
    contract = task.get("prompt", "")
    return next((agent for agent in FLEX_AGENTS
                 if agent not in busy_agents and agent not in EXCLUDED_AGENTS
                 and agent not in contract), None)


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
    prompt = (f"SCHEDULER CORE ALLOCATION: hard envelope <= {task['core_limit']} cores.\n" +
              prompt_for(task))
    body = {"agent-id": task["agent"], "caller": "paperprinter-scheduler",
            "mode": "work", "timeout-ms": 14_400_000, "prompt": prompt}
    response = request_json(base, "/api/alpha/bell", body, "dispatch", task)
    job_id = response.get("job-id") or response.get("job_id")
    if not job_id:
        raise SchedulerError("invocation", "dispatch", f"missing job-id: {response}",
                             task["task_id"], task["agent"])
    return job_id


def dispatch_qc(base, item, reviewer="codex-33"):
    core_limit = item.get("qc_core_limit", LANE_CORES)
    packet = Path(__file__).resolve().parents[1] / "holes/excursions/PACKET-paperprinter-rendered-proof-review.md"
    instructions = packet.read_text(encoding="utf-8").strip()
    prompt = f"""HANDOFF_ID: paperprinter-qc-{item['task_id']}
SCHEDULER CORE ALLOCATION: hard envelope <= {core_limit} cores.
QC exactly one completed PaperPrinter scheduler handoff:
- task: {item['task_id']}
- page: {item['page']}
- author job: {item['job_id']}
- terminal state: {item['terminal_state']}
Inspect the author job result, artifact/commit, and recorded acceptance contract. Record a PASS, CHANGES REQUIRED, failure disposition, or exact blocker. If a distinct review/repair/gate task is warranted, append exactly one fully specified successor to /home/joe/storage/paperprinter-aligned/campaign/scheduler/ready.jsonl; do not dispatch it manually. Preserve author/reviewer separation and Mission: paperprinter-alignment-second-half trailers. Consume no other qc_pending item in this turn.

{instructions}

End the result with exactly one single-line machine record:
QC_DISPOSITION_JSON:{{"disposition":"PASS|CHANGES_REQUIRED|FAILURE|BLOCKED","defect_classes":["coverage|semantic-fidelity|checker-trust|render-determinism|provenance|marker-disposition|artifact-integrity|process"],"successor_task_id":null,"successor_kind":null,"evidence":"one concise reproducible observation"}}
Use an empty defect_classes list only for PASS. successor_kind is null or one of review, repair, gate. The successor id must name the one task actually appended, or null. Return the human-readable disposition and admitted successor id as well."""
    task = {"task_id": f"qc-{item['task_id']}", "agent": reviewer}
    body = {"agent-id": reviewer, "caller": "paperprinter-qc-conveyor",
            "mode": "work", "timeout-ms": 14_400_000, "prompt": prompt}
    response = request_json(base, "/api/alpha/bell", body, "dispatch-qc", task)
    job_id = response.get("job-id") or response.get("job_id")
    if not job_id:
        raise SchedulerError("invocation", "dispatch-qc", f"missing job-id: {response}",
                             item["task_id"], "codex-33")
    return job_id


def parse_qc_result(job):
    """Extract a durable QC outcome, with a marked legacy fallback."""
    result = job.get("result") or job.get("terminal-message") or ""
    marked = [line[len(QC_RESULT_PREFIX):].strip() for line in result.splitlines()
              if line.startswith(QC_RESULT_PREFIX)]
    if marked:
        if len(marked) != 1:
            raise SchedulerError("integrity", "parse-qc-result", "multiple QC disposition records")
        try:
            outcome = json.loads(marked[0])
        except ValueError as error:
            raise SchedulerError("integrity", "parse-qc-result", error) from error
        disposition = outcome.get("disposition")
        classes = outcome.get("defect_classes")
        successor_kind = outcome.get("successor_kind")
        if (disposition not in QC_DISPOSITIONS or not isinstance(classes, list) or
                any(value not in QC_DEFECT_CLASSES for value in classes) or
                (disposition == "PASS" and classes) or
                (disposition != "PASS" and not classes) or
                successor_kind not in (None, "review", "repair", "gate") or
                not isinstance(outcome.get("evidence"), str) or not outcome["evidence"].strip()):
            raise SchedulerError("validation", "parse-qc-result", "invalid QC disposition record")
        if bool(outcome.get("successor_task_id")) != bool(successor_kind):
            raise SchedulerError("validation", "parse-qc-result", "successor id/kind disagree")
        return {**outcome, "record_format": "typed-v1"}

    upper = result.upper()
    if "CHANGES REQUIRED" in upper:
        disposition = "CHANGES_REQUIRED"
    elif re.search(r"\bPASS\b", upper):
        disposition = "PASS"
    elif job.get("state") in {"failed", "cancelled", "canceled", "timeout", "refused"}:
        disposition = "FAILURE"
    else:
        disposition = "BLOCKED"
    classes = [] if disposition == "PASS" else [
        name for name, words in {
            "coverage": ("coverage", "site", "suppression"),
            "semantic-fidelity": ("prose", "semantic", "faithful"),
            "checker-trust": ("checker", "trust", "monkeypatch", "fail-open"),
            "render-determinism": ("render", "html", "byte-identical"),
            "provenance": ("provenance", "authority", "canonical"),
            "marker-disposition": ("marker", "disposition"),
            "artifact-integrity": ("hardlink", "symlink", "hash", "mutation"),
            "process": ("timeout", "failed", "missing artifact"),
        }.items() if any(word in result.lower() for word in words)]
    if disposition != "PASS" and not classes:
        classes = ["process"]
    admitted = re.search(r"(?i)admitted\s+[`']([^`']+)[`']", result)
    successor_id = admitted.group(1) if admitted else None
    successor_kind = ("gate" if successor_id and "gate" in successor_id else
                      "repair" if successor_id and "repair" in successor_id else
                      "review" if successor_id else None)
    evidence = (job.get("result-summary") or result).strip().replace("\n", " ")[:500]
    return {"disposition": disposition, "defect_classes": classes,
            "successor_task_id": successor_id, "successor_kind": successor_kind,
            "evidence": evidence or f"legacy terminal state {job.get('state')}",
            "record_format": "legacy-inferred-v1"}


def backfill_qc_pending(state):
    """Admit historical terminal candidates that missed transition-time QC."""
    pending = {item["task_id"] for item in state.get("qc_pending", [])}
    inflight = {item["task_id"] for item in state.get("qc_inflights", [])}
    reviewed = {item["task_id"] for item in state.get("qc_history", [])}
    for task_id, record in state.get("tasks", {}).items():
        if (record.get("status") != "terminal" or record.get("qc_outcome") or
                task_id in pending or task_id in inflight or task_id in reviewed):
            continue
        state.setdefault("qc_pending", []).append({
            "task_id": task_id,
            "page": record["page"],
            "job_id": record["job_id"],
            "terminal_state": record.get("terminal_state", "done"),
            "admission": "historical-terminal-backfill-v1",
        })
        pending.add(task_id)
    return state


def qc_tick(state, base, now=None, dispatch_fn=dispatch_qc, job_fn=job_state,
            reviewers=QC_AGENTS, max_inflight=1, core_budget=QC_TARGET_CORES):
    """Fan independent QC items across bounded reviewer lanes."""
    now = now or utc_now()
    inflights = state.get("qc_inflights")
    if inflights is None:
        inflights = [state["qc_inflight"]] if state.get("qc_inflight") else []
    for inflight in inflights:
        inflight.setdefault("reviewer", "codex-33")
    survivors = []
    for inflight in inflights:
        job = effective_job(job_fn(base, inflight["qc_job_id"]), now)
        status = job.get("state") or job.get("status")
        if status in LIVE_STATES:
            survivors.append(inflight)
            continue
        if status not in TERMINAL_STATES:
            raise SchedulerError("invocation", "reconcile-qc", f"unknown job state {status!r}",
                                 inflight["task_id"], inflight["reviewer"])
        outcome = parse_qc_result(job)
        started = job.get("started-at") or inflight.get("dispatched_at")
        finished = job.get("finished-at") or now
        elapsed = None
        try:
            elapsed = (datetime.fromisoformat(finished.replace("Z", "+00:00")) -
                       datetime.fromisoformat(started.replace("Z", "+00:00"))).total_seconds()
        except (AttributeError, TypeError, ValueError):
            pass
        page_iterations = 1 + sum(
            old.get("page") == inflight.get("page") for old in state.get("qc_history", []))
        history = {**inflight, "terminal_state": status, "finished_at": now,
                   "qc_outcome": outcome, "qc_iteration": page_iterations,
                   "elapsed_seconds": elapsed,
                   "core_seconds": None if elapsed is None else elapsed * LANE_CORES,
                   "gate_successor_task_id": (outcome["successor_task_id"]
                                               if outcome["successor_kind"] == "gate" else None)}
        state.setdefault("qc_history", []).append(history)
        state["tasks"].setdefault(inflight["task_id"], {})["qc_outcome"] = outcome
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
        remaining = core_budget - sum(old.get("core_limit", LANE_CORES) for old in inflights)
        if remaining <= 0:
            break
        allocated = min(LANE_CORES, remaining)
        effective = {**item, "qc_core_limit": allocated}
        qc_job_id = dispatch_fn(base, effective, reviewer)
        inflights.append({**item, "reviewer": reviewer, "qc_job_id": qc_job_id,
                          "core_limit": allocated,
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
        job = effective_job(job_fn(base, record["job_id"]), now)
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
        if (task["task_id"] in state["tasks"] or task["page"] in busy_pages):
            continue
        agent = dispatch_agent(task, busy_agents)
        if agent is None:
            continue
        remaining = ceiling - active_cores
        if remaining <= 0:
            break
        allocated = min(task["core_limit"], remaining)
        effective = {**task, "requested_agent": task["agent"], "agent": agent,
                     "requested_core_limit": task["core_limit"],
                     "core_limit": allocated}
        job_id = dispatch_fn(base, effective)
        state["tasks"][task["task_id"]] = {**effective, "prompt": prompt_for(effective), "status": "dispatched",
                                                 "job_id": job_id, "dispatched_at": now}
        active_cores += allocated
        busy_agents.add(agent); busy_pages.add(task["page"])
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
    parser.add_argument("--page-target-cores", type=int, default=PAGE_TARGET_CORES,
                        help="gap/page lane target; zero reconciles existing jobs without replenishing")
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
            queue = prioritize_terminal_recovery(queue, state)
            # Two explicit 13-core portfolios.  Four-core jobs fill each lane
            # 4+4+4+1, so the final core is real attributed work rather than an
            # unreported rounding remainder.
            page_budget = max(0, args.page_target_cores - reserved)
            state = tick(queue, state, args.base, page_budget, page_budget,
                         reserved_cores=reserved)
            state = backfill_qc_pending(state)
            qc_limit = max(4, len(state.get("qc_inflights", [])))
            state = qc_tick(state, args.base, max_inflight=qc_limit,
                            core_budget=QC_TARGET_CORES)
            state["page_cores"] = state["active_cores"]
            state["qc_cores"] = sum(item.get("core_limit", LANE_CORES)
                                    for item in state.get("qc_inflights", []))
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
