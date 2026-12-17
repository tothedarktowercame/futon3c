#!/usr/bin/env python3
"""Refresh the PaperPrinter release's bounded, attributed Agency-work feed."""

import argparse
import fcntl
import hashlib
import json
import os
from pathlib import Path
import tempfile
from datetime import datetime, timezone
from urllib.parse import quote
from urllib.request import Request, urlopen

import publish_paperprinter_aligned as publisher

SCHEMA = "paperprinter-live-status/v1"


class FeedError(RuntimeError):
    pass


def iso_now(now):
    return now.astimezone(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def query_agency(base_url, job_id):
    url = base_url.rstrip("/") + "/api/alpha/invoke/jobs/" + quote(job_id, safe="")
    request = Request(url, headers={"Accept": "application/json", "Cache-Control": "no-store"})
    with urlopen(request, timeout=3) as response:
        if response.status != 200:
            raise FeedError(f"Agency HTTP {response.status} for {job_id}")
        envelope = json.load(response)
    value = envelope.get("job") if isinstance(envelope, dict) else None
    if not isinstance(value, dict) or value.get("job-id") != job_id:
        raise FeedError(f"Agency response identity differs for {job_id}")
    return value


def _agency_time(value):
    if not value:
        return None
    try:
        parsed = datetime.fromisoformat(value.replace("Z", "+00:00"))
    except (TypeError, ValueError) as error:
        raise FeedError("Agency timestamp is malformed") from error
    return parsed.astimezone(timezone.utc)


def _activity(row, job, now):
    state = job.get("state") or job.get("status")
    if state not in publisher.LIVE_STATES:
        return None
    started = _agency_time(job.get("started-at") or job.get("started_at") or
                           job.get("created-at") or job.get("created_at"))
    if started is None or started > now:
        raise FeedError(f"Agency start time is invalid for {row['agency_job_id']}")
    events = job.get("events") or []
    event_times = [_agency_time(event.get("at") or event.get("timestamp"))
                   for event in events if isinstance(event, dict)]
    quiet_from = max([value for value in event_times if value is not None] or [started])
    return {
        **{key: row[key] for key in ("work_id", "unit", "batch", "page", "scope",
                                     "activity", "stage", "lifecycle", "agency_job_id",
                                     "reach_status", "reach_count")},
        "state": state,
        "started_at": started.isoformat().replace("+00:00", "Z"),
        "elapsed_seconds": max(0, int((now - started).total_seconds())),
        "quiet_age_seconds": max(0, int((now - quiet_from).total_seconds())),
        "core_limit": row["core_limit"],
    }


def source_hashes(supplier, log_path, manifest, scheduler_state=None, blocked_render_state=None):
    values = {
        "supplier_path": str(supplier), "supplier_sha256": publisher.sha256_path(supplier),
        "log_path": str(log_path), "log_sha256": publisher.sha256_path(log_path),
        "manifest_path": str(manifest), "manifest_sha256": publisher.sha256_path(manifest),
    }
    if scheduler_state and scheduler_state.is_file():
        values.update(scheduler_state_path=str(scheduler_state),
                      scheduler_state_sha256=publisher.sha256_path(scheduler_state))
    if blocked_render_state and blocked_render_state.is_file():
        values.update(blocked_render_state_path=str(blocked_render_state),
                      blocked_render_state_sha256=publisher.sha256_path(blocked_render_state))
    return values


def scheduler_rows(path):
    if not path.is_file():
        return []
    try:
        value = json.loads(path.read_text())
    except (OSError, ValueError) as error:
        raise FeedError(f"scheduler state unreadable: {error}") from error
    if value.get("schema") != "paperprinter-scheduler/v1" or not isinstance(value.get("tasks"), dict):
        raise FeedError("scheduler state schema/tasks differ")
    rows = []
    for task_id, record in value["tasks"].items():
        if record.get("status") != "dispatched":
            continue
        rows.append({"work_id": task_id, "unit": record["page"].lower(), "batch": "scheduler",
                     "page": record["page"], "scope": "page", "activity": "gap-filling",
                     "stage": record["kind"], "lifecycle": "running",
                     "agency_job_id": record["job_id"], "reach_status": "measured",
                     "reach_count": 1, "core_limit": record["core_limit"]})
    for item in value.get("qc_inflights", []):
        rows.append({"work_id": f"qc-{item['task_id']}", "unit": item["page"].lower(),
                     "batch": "scheduler-qc", "page": item["page"], "scope": "page",
                     "activity": "review", "stage": "page QC", "lifecycle": "running",
                     "agency_job_id": item["qc_job_id"], "reach_status": "measured",
                     "reach_count": 1, "core_limit": item.get("core_limit", 4)})
    return rows


def blocked_render_rows(path):
    """Expose the durable diagnostic-render coordinator as attributed work."""
    if path is None or not path.is_file():
        return [], {}
    try:
        value = json.loads(path.read_text())
    except (OSError, ValueError) as error:
        raise FeedError(f"blocked-render state unreadable: {error}") from error
    if value.get("schema") != "paperprinter-blocked-render-step/v1":
        raise FeedError("blocked-render state schema differs")
    intent = value.get("intent") or {}
    if intent.get("status") != "dispatched":
        return [], {}
    params = intent.get("dispatch/parameters") or {}
    page, job_id, pid = params.get("page"), intent.get("agency_job_id"), intent.get("process_pid")
    pages = params.get("pages") or ([page] if page else [])
    cores = params.get("cores")
    if not pages or not job_id or not isinstance(pid, int) or not isinstance(cores, list) or not cores:
        raise FeedError("blocked-render dispatched intent is incomplete")
    alive = Path(f"/proc/{pid}").exists()
    job = {"state": "running" if alive else "exited",
           "started-at": intent.get("dispatched_at"), "events": []}
    per_page = len(cores) // len(pages)
    rows, jobs = [], {}
    for item in pages:
        row_job_id = job_id if len(pages) == 1 else f"{job_id}:{item}"
        rows.append({"work_id": f"{intent.get('dispatch/id', job_id)}:{item}",
                     "unit": item.lower(), "batch": "blocked-render", "page": item,
                     "scope": "page", "activity": "diagnostic render",
                     "stage": "render/rule timing", "lifecycle": "running",
                     "agency_job_id": row_job_id, "reach_status": "measured",
                     "reach_count": 1, "core_limit": per_page})
        jobs[row_job_id] = job
    return rows, jobs


def pipeline_status(scheduler_path, release_manifest, scheduler_queue=None):
    """Join immutable publication evidence to live scheduler workflow."""
    import csv
    with release_manifest.open(newline="") as stream:
        rows = list(csv.DictReader(stream, delimiter="\t"))
    evidence = {name: sum(row.get("evidence") == name for row in rows)
                for name in ("accepted", "legacy-completed", "preview", "pending")}
    state = json.loads(scheduler_path.read_text())
    tasks = list(state.get("tasks", {}).values())
    pending = {row["page"] for row in rows if row.get("evidence") == "pending"}
    returned = {task["page"] for task in tasks if task.get("status") == "terminal"
                and task.get("terminal_state") in {"done", "completed"}}
    qc_waiting = {item["page"] for item in state.get("qc_pending", [])}
    qc_active = {item["page"] for item in state.get("qc_inflights", [])}
    latest_qc = {}
    for item in state.get("qc_history", []):
        outcome = item.get("qc_outcome") or {}
        if item.get("page") and outcome.get("disposition"):
            latest_qc[item["page"]] = outcome["disposition"]
    queued_gap = None
    if scheduler_queue and scheduler_queue.is_file():
        known = set(state.get("tasks", {}))
        queued_gap = 0
        with scheduler_queue.open() as stream:
            for line in stream:
                if not line.strip():
                    continue
                task = json.loads(line)
                if task.get("task_id") not in known:
                    queued_gap += 1
    return {"total_pages": len(rows), "publication_evidence": evidence,
            "no_published_html_pages": len(pending),
            "unpublished_pages_with_completed_task": len(pending.intersection(returned)),
            "qc_waiting_pages": len(pending & qc_waiting),
            "qc_active_pages": len(pending & qc_active),
            "qc_dispositions": latest_qc,
            "qc_pass_pages": sum(value == "PASS" for value in latest_qc.values()),
            "lanes": {
                "qc": {"target_cores": 13, "allocated_cores": state.get("qc_cores", 0),
                       "active_items": len(state.get("qc_inflights", [])),
                       "queued_items": len(state.get("qc_pending", []))},
                "gap_filling": {"target_cores": 13,
                                "allocated_cores": state.get("page_cores", 0),
                                "active_items": sum(task.get("status") == "dispatched"
                                                    for task in tasks),
                                "queued_items": queued_gap},
            },
            "scheduler_updated_at": state.get("updated_at")}


def build_feed(live_rows, agency_reader, sources, now=None):
    now = now or datetime.now(timezone.utc)
    active = []
    for row in live_rows:
        try:
            job = agency_reader(row["agency_job_id"])
        except Exception as error:
            raise FeedError(f"Agency unavailable for {row['agency_job_id']}: {error}") from error
        item = _activity(row, job, now)
        if item is not None:
            active.append(item)
    pages = [row for row in active if row["scope"] == "page"]
    globals_ = [row for row in active if row["scope"] == "global"]
    if len({row["agency_job_id"] for row in active}) != len(active):
        raise FeedError("duplicate active Agency job")
    bounded = sum(row["core_limit"] or 0 for row in active)
    unknown = sum(row["core_limit"] is None for row in active)
    if bounded > publisher.CORE_CEILING:
        raise FeedError("bounded live cores exceed 26")
    return {
        "schema": SCHEMA, "generated_at": iso_now(now), "last_success_at": iso_now(now),
        "health": "ok", "error": None, "stale": False,
        "active_page_count": len({row["page"] for row in pages}),
        "page_activity_count": len(pages), "global_activity_count": len(globals_),
        "bounded_cores": bounded, "unknown_core_activities": unknown,
        "core_ceiling": publisher.CORE_CEILING,
        "utilization": {"bounded_cores": bounded, "ceiling": publisher.CORE_CEILING,
                        "fraction": bounded / publisher.CORE_CEILING},
        "page_rows": pages, "global_rows": globals_, "source": sources,
    }


def unavailable_feed(error, sources, now, previous=None):
    previous_ok = previous if isinstance(previous, dict) and previous.get("health") == "ok" else None
    return {
        "schema": SCHEMA, "generated_at": iso_now(now),
        "last_success_at": previous_ok.get("last_success_at") if previous_ok else None,
        "health": "unavailable", "error": str(error), "stale": True,
        "active_page_count": None, "global_activity_count": None,
        "bounded_cores": None, "unknown_core_activities": None,
        "core_ceiling": publisher.CORE_CEILING, "utilization": None,
        "page_rows": None, "global_rows": None, "source": sources,
    }


def atomic_write(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    data = (json.dumps(value, indent=2, sort_keys=True) + "\n").encode()
    with tempfile.NamedTemporaryFile(dir=path.parent, prefix=".live-status.", delete=False) as stream:
        stream.write(data)
        stream.flush()
        os.fchmod(stream.fileno(), 0o644)
        os.fsync(stream.fileno())
        temporary = Path(stream.name)
    os.replace(temporary, path)


def refresh_work_board(manifest, scheduler, queue):
    # Resolve current once so a concurrent release switch cannot mix suppliers.
    import csv
    import hashlib
    from paperprinter_workflow import snapshot, row_labels

    manifest = manifest.resolve(strict=True)
    data = manifest.read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    publication = {row['page']: row['evidence'] for row in
                   csv.DictReader(data.decode().splitlines(), delimiter="\t")}
    inventory_bytes = (manifest.parent / publisher.AUTHOR_INVENTORY_NAME).read_bytes()
    inventory = publisher.read_author_inventory(
        inventory_bytes, digest,
        {page for page, evidence in publication.items() if evidence == 'pending'})
    board = snapshot(scheduler, queue, inventory, publication)
    return {key: board[key] for key in ('as_of', 'state_sha256', 'ready_sha256')} | {
        'manifest_sha256': digest, 'inventory_sha256': hashlib.sha256(inventory_bytes).hexdigest(),
        'rows': row_labels(board)}


def refresh(args):
    now = datetime.now(timezone.utc)
    pages = publisher.load_manifest(args.manifest)
    blocked_render_state = getattr(args, "blocked_render_state", None)
    sources = source_hashes(args.supplier, args.log, args.manifest, args.scheduler_state,
                            blocked_render_state)
    previous = None
    if args.output.is_file():
        try:
            previous = json.loads(args.output.read_text())
        except (OSError, ValueError):
            previous = None
    try:
        scheduled = scheduler_rows(args.scheduler_state)
        diagnostic, diagnostic_jobs = blocked_render_rows(blocked_render_state)
        try:
            live, _ = publisher.load_live_work_attribution(
                pages, args.supplier, args.log, args.storage_root, args.commit_repo,
                require_git_commit=not args.allow_uncommitted, now=now)
        except publisher.PublicationError as error:
            # A present, schema-valid scheduler state is the current authority
            # even when it truthfully has no dispatched work.  Do not let an
            # expired legacy lease turn that known-empty state into an outage.
            # Without scheduler authority, retain outage-not-zero semantics.
            if not args.scheduler_state.is_file():
                raise
            live = []
            sources["legacy_attribution_recovery"] = {
                "status": "excluded", "cause": str(error),
                "action": "serve scheduler-owned jobs only",
            }
        jobs = {row["agency_job_id"] for row in live}
        live.extend(row for row in scheduled if row["agency_job_id"] not in jobs)
        jobs.update(row["agency_job_id"] for row in scheduled)
        live.extend(row for row in diagnostic if row["agency_job_id"] not in jobs)
        feed = build_feed(live, lambda job: diagnostic_jobs.get(job) or
                          query_agency(args.agency_url, job), sources, now)
        feed["pipeline"] = pipeline_status(args.scheduler_state, args.release_manifest,
                                           getattr(args, "scheduler_queue", None))
        for lane, batch in (("qc", "scheduler-qc"), ("gap_filling", "scheduler")):
            rows = [row for row in feed["page_rows"] if row["batch"] == batch]
            info = feed["pipeline"]["lanes"][lane]
            info["live_cores"] = sum(row["core_limit"] for row in rows)
            info["live_items"] = len(rows)
            info["alive"] = bool(rows) or info["queued_items"] == 0
            info["replenishing"] = (info["live_cores"] >= info["target_cores"] or
                                     info["queued_items"] == 0)
    except Exception as error:
        feed = unavailable_feed(error, sources, now, previous)
    if getattr(args, 'scheduler_queue', None):
        try:
            feed['work_board'] = refresh_work_board(args.release_manifest, args.scheduler_state, args.scheduler_queue)
        except (OSError, ValueError, KeyError, publisher.PublicationError):
            # An unavailable board supplier does not turn attributed live jobs
            # into an outage or erase the browser's dated release snapshot.
            pass
    atomic_write(args.output, feed)
    return 0 if feed["health"] == "ok" else 1


def options(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--agency-url", default="http://127.0.0.1:7070")
    parser.add_argument("--output", type=Path, default=Path(
        "/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned/current/live-status.json"))
    parser.add_argument("--storage-root", type=Path, default=publisher.STORAGE_ROOT)
    parser.add_argument("--supplier", type=Path, default=publisher.LIVE_WORK_SUPPLIER)
    parser.add_argument("--log", type=Path, default=publisher.LIVE_WORK_LOG)
    parser.add_argument("--manifest", type=Path, default=publisher.PUBLICATION_MANIFEST)
    parser.add_argument("--commit-repo", type=Path, default=publisher.LIVE_WORK_COMMIT_REPO)
    parser.add_argument("--scheduler-state", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/scheduler/state.json"))
    parser.add_argument("--scheduler-queue", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/scheduler/ready.jsonl"))
    parser.add_argument("--blocked-render-state", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/scheduler/blocked-render-state.json"))
    parser.add_argument("--release-manifest", type=Path, default=Path(
        "/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned/current/release-manifest.tsv"))
    parser.add_argument("--lock", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/publication/live-status.lock"))
    parser.add_argument("--allow-uncommitted", action="store_true", help=argparse.SUPPRESS)
    return parser.parse_args(argv)


def main(argv=None):
    args = options(argv)
    args.lock.parent.mkdir(parents=True, exist_ok=True)
    with args.lock.open("w") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            return 0
        return refresh(args)


if __name__ == "__main__":
    raise SystemExit(main())
