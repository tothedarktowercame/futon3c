#!/usr/bin/env python3
"""Publish the corpus gap ranking and operational validation ledger."""

import argparse
import csv
import hashlib
import html
import json
import os
import re
from pathlib import Path
import tempfile
from collections import defaultdict
from datetime import datetime, timezone

SCHEMA = "paperprinter-gap-board/v1"

FAMILY_RULES = (
    ("html-whitespace-producer", ("whitespace", "trailing-space", "canonical destination")),
    ("marker-converse-and-disposition", ("marker", "converse", "disposition")),
    ("transport-authority", ("transport", "typed export")),
    ("inventory-and-site-coverage", ("inventory", "coverage", "site ledger")),
    ("render-determinism", ("determinism", "byte-identical", "raw render")),
    ("checker-trust-and-isolation", ("checker trust", "monkeypatch", "isolation", "trust boundary")),
    ("semantic-prose-fidelity", ("prose", "semantic fidelity", "faithful")),
    ("html-artifact-integrity", ("html", "symlink", "hardlink")),
    ("authority-and-provenance", ("authority", "provenance")),
)


def now_iso():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def read_jsonl(path):
    with path.open() as stream:
        return [json.loads(line) for line in stream if line.strip()]


def gap_family(task):
    # Prompts enumerate every required trust/HTML/marker/transport check, so
    # they are not the primary defect signal.  The stable task id names the
    # commissioned defect and is the modeled identity used for classification.
    text = re.sub(r"[-_]", " ", task.get("task_id", "").lower())
    scores = [(sum(term in text for term in terms), name) for name, terms in FAMILY_RULES]
    score, name = max(scores)
    return name if score else "page-specific-or-unclassified"


def batch_opportunities(queued):
    groups = defaultdict(list)
    for item in queued:
        # A shared producer repair may propagate; independent reviews remain
        # page-local validation and must not be collapsed into a batch claim.
        family = gap_family(item)
        if (family != "page-specific-or-unclassified" and
                item.get("kind") in {"repair", "supplier", "author", "semantic-authority"}):
            groups[family].append(item)
    result = []
    for family, items in groups.items():
        pages = sorted({item.get("page") for item in items if item.get("page")})
        if len(pages) < 2:
            continue
        result.append({"family": family, "tasks": len(items), "pages": pages,
                       "page_count": len(pages),
                       "serial_core_demand": sum(item.get("core_limit") or 0 for item in items),
                       "gate": ("load retained formal structures once; map shared repair; "
                                "serialize affected nodes; independent PASS per affected page")})
    return sorted(result, key=lambda row: (-row["page_count"], row["family"]))


def task_state(task):
    outcome = task.get("qc_outcome") or {}
    disposition = str(outcome.get("disposition", "")).upper().replace(" ", "_")
    if disposition == "PASS":
        return "validated_closed"
    if disposition == "CHANGES_REQUIRED":
        return "changes_required"
    if disposition == "BLOCKED":
        return "blocked"
    if disposition in {"FAILURE", "FAIL", "FAILED"}:
        return "failed"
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


def build(state, queue, now=None, pilot=None, hot_queue=None):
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
            "family": gap_family(task),
        })
    active = sorted((row for row in rows if row["state"] == "active"),
                    key=lambda row: row["task_id"])
    recent = sorted((row for row in rows if row["state"] != "active"),
                    key=lambda row: tasks[row["task_id"]].get("finished_at", ""), reverse=True)[:40]
    queue_rows = [{"position": index, "task_id": item.get("task_id"),
                   "page": item.get("page"), "kind": item.get("kind"),
                   "agent": item.get("agent"), "cores": item.get("core_limit"),
                   "family": gap_family(item)}
                  for index, item in enumerate(queued, 1)]
    counts = {name: sum(row["state"] == name for row in rows) for name in
              ("active", "candidate_awaiting_validation", "validated_closed",
               "changes_required", "blocked", "failed")}
    latest_by_page = {}
    for index, row in enumerate(rows):
        page_name = row.get("page")
        if not page_name:
            continue
        task = tasks[row["task_id"]]
        ordering = (task.get("finished_at") or task.get("dispatched_at") or "", index)
        if page_name not in latest_by_page or ordering > latest_by_page[page_name][0]:
            latest_by_page[page_name] = (ordering, row)
    latest_page_counts = {name: sum(value[1]["state"] == name
                                    for value in latest_by_page.values())
                          for name in ("active", "candidate_awaiting_validation",
                                       "validated_closed", "changes_required",
                                       "blocked", "failed")}
    return {"schema": SCHEMA, "generated_at": now.strftime("%Y-%m-%dT%H:%M:%SZ"),
            "target_cores": 13, "active_cores": sum(row["cores"] or 0 for row in active),
            "counts": counts, "latest_page_counts": latest_page_counts,
            "active": active, "queue": queue_rows, "recent": recent,
            "batch_opportunities": batch_opportunities(queued),
            "hot_gap_map_pilot": pilot,
            "hot_gap_map_queue": hot_queue,
            "scheduler_updated_at": state.get("updated_at")}


def atomic_write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", dir=path.parent, prefix=".gap-board.",
                                     delete=False) as stream:
        stream.write(data)
        stream.flush(); os.fchmod(stream.fileno(), 0o644); os.fsync(stream.fileno())
        temporary = Path(stream.name)
    os.replace(temporary, path)


GAP_KINDS = {"hole": "Printer hole", "flag": "Rule flag",
             "reader": "Reader finding", "run": "Run failure"}
GAP_FIELDS = ("rank", "kind", "form", "sole", "pages", "places", "sole_pages")


def read_gap_catalog(path):
    """Read the archived corpus catalog, not labels inferred from scheduler IDs."""
    with path.open(encoding="utf-8", newline="") as stream:
        reader = csv.DictReader(stream, delimiter="\t")
        if tuple(reader.fieldnames or ()) != GAP_FIELDS:
            raise ValueError(f"unexpected gap catalog header: {path}")
        rows = []
        seen = set()
        for row in reader:
            kind, form = row["kind"], row["form"]
            pages, places, sole = (int(row[key]) for key in ("pages", "places", "sole"))
            key = f"{kind} | {form}"
            if (kind not in GAP_KINDS or not form or key in seen
                    or not 0 <= sole <= pages <= places or not pages):
                raise ValueError(f"invalid gap catalog row {reader.line_num}: {path}")
            seen.add(key)
            # Archived drill-down filename contract, from gen_board.py.txt.
            stem = re.sub(r"[^A-Za-z0-9]+", "-", key).strip("-")[:90]
            digest = hashlib.sha1(key.encode()).hexdigest()[:6]
            href = f"f/{stem}-{digest}.html"
            if not (path.parent / href).is_file():
                raise ValueError(f"missing gap drill-down: {path.parent / href}")
            rows.append(dict(kind=kind, form=form, pages=pages, places=places, sole=sole, href=href))
    return sorted(rows, key=lambda row: (-row["pages"], -row["places"], row["kind"], row["form"]))


def gap_table(rows):
    if not rows:
        return '<p class="muted">No archived gap catalog available. Operational records are below.</p>'
    esc = html.escape
    options = ''.join(f'<option value="{kind}">{name}</option>' for kind, name in GAP_KINDS.items())
    entries = ''.join(
        f'<tr data-kind="{row["kind"]}"><td>{rank}</td><td class="gap-form">'
        f'<a href="{row["href"]}">{esc(row["form"])}</a></td>'
        f'<td>{GAP_KINDS[row["kind"]]}</td><td class="metric">{row["pages"]:,}</td>'
        f'<td class="metric">{row["places"]:,}</td><td class="metric">{row["sole"]:,}</td></tr>'
        for rank, row in enumerate(rows, 1))
    return f"""<p class="summary">{len(rows):,} gap types · most widespread first</p>
<p class="muted" id="gap-key">Ranked by distinct affected pages, then by occurrences. Pages can appear under several types. “Sole blocker” counts pages where this was the only machine blocker in the snapshot.</p>
<p class="muted">Counts come from the archived corpus run, not the current proofs or task queue.
<a href="pages.html">Browse the run by problem</a> · <a href="queue.tsv">Source counts (TSV)</a></p>
<div class="controls"><label>Find gap <input type="search" id="gap-search"></label>
<label>Kind <select id="gap-kind"><option value="">All kinds</option>{options}</select></label>
<output id="gap-count" aria-live="polite">{len(rows):,} types</output></div>
<div class="table-wrap"><table id="gaps" aria-label="Gap types by prevalence" aria-describedby="gap-key">
<thead><tr><th scope="col">#</th><th scope="col">Gap type</th><th scope="col">Kind</th>
<th class="metric" scope="col">Pages</th><th class="metric" scope="col">Occurrences</th><th class="metric" scope="col">Sole blocker</th></tr></thead>
<tbody>{entries}</tbody></table></div><p id="gap-empty" hidden>No gap types match these filters.</p>"""


def page(gaps=()):
    return """<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>PaperPrinter gap board</title><style>
body{font:16px/1.4 system-ui;color:#192635;max-width:1050px;margin:1.7rem auto;padding:0 1rem}h1{margin:0}p{margin:.55rem 0}.summary{font-weight:600}.muted{color:#506074}.controls{display:flex;flex-wrap:wrap;gap:.5rem 1rem;align-items:center;margin:1.25rem 0 .5rem}input,select{font:inherit;max-width:100%}
.table-wrap{overflow-x:auto}table{width:100%;border-collapse:collapse}th,td{border-bottom:1px solid #dce4ed;text-align:left;padding:.55rem .45rem;vertical-align:top}th{background:#f2f5f8}.metric{text-align:right;font-variant-numeric:tabular-nums}.gap-form a{font-weight:650;overflow-wrap:anywhere}#gaps td:first-child{color:#506074;font-size:.85rem}
#operations{margin:1rem 0}summary{cursor:pointer}.cards{display:flex;gap:.5rem;flex-wrap:wrap;margin:1rem 0}.card{padding:.4rem .65rem;background:#f2f5f8}.n{font-weight:700}.active{background:#e8f6ea}.validated_closed{background:#dcecff}.changes_required,.failed{background:#fff0ee}.blocked,.candidate_awaiting_validation{background:#fff8df}
@media(max-width:550px){body{padding:0 .6rem}#gaps{font-size:.82rem}#gaps td,#gaps th{padding:.45rem .25rem}#gaps th,#gaps td:nth-child(3){overflow-wrap:anywhere}#gaps th:first-child,#gaps td:first-child{display:none}}
</style></head><body><h1>PaperPrinter gap board</h1><p><a href="../paperprinter-aligned/current/">Aligned proofs</a></p>
<details id="operations"><summary>Work queue and validation</summary><p class="muted" id="stamp" role="status">Loading scheduler snapshot…</p><div class="cards" id="cards"></div><div class="table-wrap">
<h2>Hot-gap-map pilot</h2><table id="pilot"></table><h2>Standing hot-family queue</h2><table id="hotqueue"></table>
<h2>Shared-producer batch opportunities</h2><p class="muted">These are scheduler candidates, not closure claims. Each affected page still needs an independent PASS.</p><table id="batches"></table>
<h2>Active work</h2><table id="active"></table><h2>Queued work (first 100 scheduler entries)</h2><table id="queue"></table>
<h2>Recent outcomes and validation state</h2><p class="muted">A completed worker is only a candidate closure. Blue means an independent QC PASS validated the closure.</p><table id="recent"></table></div></details>
""" + gap_table(gaps) + """
<script>
const esc=x=>String(x??'').replace(/[&<>\"]/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','\"':'&quot;'}[c]));
const dur=x=>x==null?'—':Math.floor(x/60)+'m '+x%60+'s';
function table(id, cols, rows){document.getElementById(id).innerHTML='<tr>'+cols.map(c=>'<th>'+esc(c[0])+'</th>').join('')+'</tr>'+rows.map(r=>'<tr class="'+esc(r.state||'')+'">'+cols.map(c=>'<td>'+esc(c[1](r))+'</td>').join('')+'</tr>').join('')}
const operations=document.getElementById('operations'), stamp=document.getElementById('stamp');
async function load(){if(!operations.open)return;try{
const response=await fetch('state.json',{cache:'no-store'});if(!response.ok)throw Error('snapshot unavailable');
let d=await response.json();stamp.textContent='Board snapshot '+d.generated_at+' · scheduler last updated '+(d.scheduler_updated_at||'unknown');
document.getElementById('cards').innerHTML=[['Gap cores',d.active_cores+' / '+d.target_cores],['Active task attempts',d.counts.active],['Queued task attempts',d.queue.length],['Latest pages awaiting validation',d.latest_page_counts.candidate_awaiting_validation],['Latest pages validated',d.latest_page_counts.validated_closed],['Latest pages changes required',d.latest_page_counts.changes_required],['Latest pages blocked',d.latest_page_counts.blocked],['Latest pages failed',d.latest_page_counts.failed],['Historical blocked attempts',d.counts.blocked],['Historical failed attempts',d.counts.failed]].map(x=>'<div class=card><div>'+x[0]+'</div><div class=n>'+x[1]+'</div></div>').join('');
table('batches',[['gap family',r=>r.family],['affected pages',r=>r.page_count],['queued tasks',r=>r.tasks],['serial core demand',r=>r.serial_core_demand],['pages',r=>r.pages.join(', ')],['validation gate',r=>r.gate]],d.batch_opportunities);
let common=[['page',r=>r.page],['task / exact gap',r=>r.task_id],['family',r=>r.family],['kind',r=>r.kind],['acting worker',r=>r.agent],['cores',r=>r.cores]];
let p=d.hot_gap_map_pilot;table('pilot',[['status',r=>r.status],['family',r=>r.family],['sample pages',r=>r.pages.join(', ')],['retained declarations',r=>r.declarations_retained],['peak traced MiB',r=>r.traced_peak_mib],['elapsed',r=>dur(Math.round(r.elapsed_seconds))],['next gate',r=>r.next_gate]],p?[p]:[]);
let h=d.hot_gap_map_queue;table('hotqueue',[['item',r=>r.id],['family',r=>r.family],['pages',r=>r.pages.join(', ')],['worker',r=>r.worker],['state',r=>r.state],['return',r=>r.return||'awaiting']],h?h.sequence:[]);
table('active',common.concat([['elapsed / 30m deadline',r=>dur(r.elapsed_seconds)+' / 30m'],['Agency job',r=>r.job_id]]),d.active);
table('queue',[['position',r=>r.position]].concat(common),d.queue.slice(0,100));
table('recent',common.concat([['state',r=>r.state.replaceAll('_',' ')],['elapsed',r=>dur(r.elapsed_seconds)],['QC disposition',r=>r.qc_disposition]]),d.recent);
}catch{stamp.textContent='Could not refresh the scheduler snapshot.'}}
operations.addEventListener('toggle',load);load();setInterval(load,7000);
const search=document.getElementById('gap-search'), kind=document.getElementById('gap-kind');
if(search){
const rows=Array.from(document.querySelectorAll('#gaps tbody tr'), row=>[row,row.cells[1].textContent.toLowerCase()]);
function filter(){const query=search.value.trim().toLowerCase();let count=0;
for(const [row,form] of rows){row.hidden=!(form.includes(query)&&(!kind.value||row.dataset.kind===kind.value));if(!row.hidden)count++;}
document.getElementById('gap-count').textContent=count.toLocaleString()+(count===1?' type':' types');
document.getElementById('gap-empty').hidden=count!==0;}
search.addEventListener('input',filter);kind.addEventListener('change',filter);filter();}
</script></body></html>"""


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--state", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/state.json"))
    parser.add_argument("--queue", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/campaign/scheduler/ready.jsonl"))
    parser.add_argument("--output", type=Path, default=Path("/var/www/zone.hyperreal.enterprises/wip/paperprinter-board"))
    parser.add_argument("--pilot-state", type=Path, default=Path(
        "/home/joe/storage/paperprinter-aligned/campaign/hot-gap-map-pilot/state.json"))
    parser.add_argument("--hot-queue", type=Path, default=Path(
        "/home/joe/code/futon3c/config/paperprinter-hot-gap-map-queue.json"))
    args = parser.parse_args(argv)
    catalog = args.output / "queue.tsv"
    gaps = read_gap_catalog(catalog) if catalog.exists() else []
    pilot = json.loads(args.pilot_state.read_text()) if args.pilot_state.is_file() else None
    hot_queue = json.loads(args.hot_queue.read_text()) if args.hot_queue.is_file() else None
    value = build(json.loads(args.state.read_text()), read_jsonl(args.queue),
                  pilot=pilot, hot_queue=hot_queue)
    atomic_write(args.output / "state.json", json.dumps(value, indent=2, sort_keys=True) + "\n")
    atomic_write(args.output / "index.html", page(gaps))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
