#!/usr/bin/env python3
"""Publish the operational gap-filling queue and validation ledger."""

import argparse
import html
import json
import os
from pathlib import Path
import tempfile
from datetime import datetime, timezone

SCHEMA = "paperprinter-gap-board/v1"


def now_iso():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def read_jsonl(path):
    with path.open() as stream:
        return [json.loads(line) for line in stream if line.strip()]


def task_state(task):
    outcome = task.get("qc_outcome") or {}
    disposition = str(outcome.get("disposition", "")).upper().replace(" ", "_")
    if disposition == "PASS":
        return "validated_closed"
    if disposition in {"CHANGES_REQUIRED", "FAIL", "FAILED"}:
        return "changes_required"
    if task.get("status") == "dispatched":
        return "active"
    if task.get("status") == "terminal":
        if task.get("terminal_state") not in {"done", "completed"}:
            return "failed"
        return "candidate_awaiting_validation"
    return task.get("status", "unknown")


def elapsed_seconds(task, now):
    start = task.get("dispatched_at")
    if not start:
        return None
    end = task.get("finished_at")
    try:
        left = datetime.fromisoformat(start.replace("Z", "+00:00"))
        right = datetime.fromisoformat(end.replace("Z", "+00:00")) if end else now
        return max(0, int((right - left).total_seconds()))
    except ValueError:
        return None


def build(state, queue, now=None):
    now = now or datetime.now(timezone.utc)
    tasks = state.get("tasks", {})
    known = set(tasks)
    queued = [item for item in queue if item.get("task_id") not in known]
    rows = []
    for task_id, task in tasks.items():
        rows.append({
            "task_id": task_id, "page": task.get("page"), "kind": task.get("kind"),
            "agent": task.get("agent"), "cores": task.get("core_limit"),
            "state": task_state(task), "job_id": task.get("job_id"),
            "elapsed_seconds": elapsed_seconds(task, now),
            "deadline_seconds": 1800,
            "qc_disposition": (task.get("qc_outcome") or {}).get("disposition"),
        })
    active = sorted((row for row in rows if row["state"] == "active"),
                    key=lambda row: row["task_id"])
    recent = sorted((row for row in rows if row["state"] != "active"),
                    key=lambda row: tasks[row["task_id"]].get("finished_at", ""), reverse=True)[:40]
    queue_rows = [{"position": index, "task_id": item.get("task_id"),
                   "page": item.get("page"), "kind": item.get("kind"),
                   "agent": item.get("agent"), "cores": item.get("core_limit")}
                  for index, item in enumerate(queued, 1)]
    counts = {name: sum(row["state"] == name for row in rows) for name in
              ("active", "candidate_awaiting_validation", "validated_closed",
               "changes_required", "failed")}
    return {"schema": SCHEMA, "generated_at": now.strftime("%Y-%m-%dT%H:%M:%SZ"),
            "target_cores": 13, "active_cores": sum(row["cores"] or 0 for row in active),
            "counts": counts, "active": active, "queue": queue_rows, "recent": recent,
            "scheduler_updated_at": state.get("updated_at")}


def atomic_write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", dir=path.parent, prefix=".gap-board.",
                                     delete=False) as stream:
        stream.write(data)
        stream.flush(); os.fchmod(stream.fileno(), 0o644); os.fsync(stream.fileno())
        temporary = Path(stream.name)
    os.replace(temporary, path)


def page():
    return """<!doctype html><meta charset=utf-8><meta name=viewport content='width=device-width'>
<title>PaperPrinter gap-filling operations</title><style>
body{font:15px system-ui;margin:2rem;max-width:1500px;color:#17221a}h1{margin-bottom:.2rem}
.sub{color:#526158}.cards{display:flex;gap:1rem;flex-wrap:wrap;margin:1.2rem 0}.card{padding:.8rem 1rem;background:#edf8ef;border-left:5px solid #22863a;min-width:145px}.n{font-size:1.65rem;font-weight:700}
table{border-collapse:collapse;width:100%;margin:1rem 0 2rem}th,td{text-align:left;padding:.45rem;border-bottom:1px solid #dfe6e0;vertical-align:top}th{position:sticky;top:0;background:#f4f7f4}.active{background:#e8f6ea}.validated_closed{background:#dcecff}.changes_required,.failed{background:#fff0ee}.candidate_awaiting_validation{background:#fff8df}code{font-size:12px}a{color:#175b2b}
</style><h1>PaperPrinter gap-filling operations</h1><p class=sub id=stamp>Loading live state…</p><div class=cards id=cards></div><h2>Active work</h2><table id=active></table><h2>Queued work</h2><table id=queue></table><h2>Recent outcomes and validation state</h2><p class=sub>A completed worker is only a candidate closure. Blue means an independent QC PASS validated the closure.</p><table id=recent></table>
<script>
const esc=x=>String(x??'').replace(/[&<>\"]/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','\"':'&quot;'}[c]));
const dur=x=>x==null?'—':Math.floor(x/60)+'m '+x%60+'s';
function table(id, cols, rows){document.getElementById(id).innerHTML='<tr>'+cols.map(c=>'<th>'+esc(c[0])+'</th>').join('')+'</tr>'+rows.map(r=>'<tr class="'+esc(r.state||'')+'">'+cols.map(c=>'<td>'+esc(c[1](r))+'</td>').join('')+'</tr>').join('')}
async function load(){let d=await (await fetch('state.json?'+Date.now(),{cache:'no-store'})).json();document.getElementById('stamp').textContent='Live as of '+d.generated_at+' · scheduler '+d.scheduler_updated_at;
document.getElementById('cards').innerHTML=[['Gap cores',d.active_cores+' / '+d.target_cores],['Active',d.counts.active],['Queued',d.queue.length],['Awaiting validation',d.counts.candidate_awaiting_validation],['Validated closed',d.counts.validated_closed],['Changes required',d.counts.changes_required],['Failed',d.counts.failed]].map(x=>'<div class=card><div>'+x[0]+'</div><div class=n>'+x[1]+'</div></div>').join('');
let common=[['page',r=>r.page],['task / exact gap',r=>r.task_id],['kind',r=>r.kind],['acting worker',r=>r.agent],['cores',r=>r.cores]];
table('active',common.concat([['elapsed / 30m deadline',r=>dur(r.elapsed_seconds)+' / 30m'],['Agency job',r=>r.job_id]]),d.active);
table('queue',[['position',r=>r.position]].concat(common),d.queue.slice(0,100));
table('recent',common.concat([['state',r=>r.state.replaceAll('_',' ')],['elapsed',r=>dur(r.elapsed_seconds)],['QC disposition',r=>r.qc_disposition]]),d.recent)}load();setInterval(load,7000);
</script>"""


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--state", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/state.json"))
    parser.add_argument("--queue", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/ready.jsonl"))
    parser.add_argument("--output", type=Path, default=Path("/var/www/zone.hyperreal.enterprises/wip/paperprinter-board"))
    args = parser.parse_args(argv)
    value = build(json.loads(args.state.read_text()), read_jsonl(args.queue))
    atomic_write(args.output / "state.json", json.dumps(value, indent=2, sort_keys=True) + "\n")
    atomic_write(args.output / "index.html", page())
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
