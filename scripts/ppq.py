#!/usr/bin/env python3
"""ppq: a small PaperPrinter work queue (claude-44, Joe 2026-12-19).

Replaces paperprinter_scheduler.py (one Codex job per page, a Codex QC job per
job, and unbounded recovery-of-recovery tasks).  Here:

- A work item is a gap type from the board (or a subtype of one), not a page.
  One producer fix closes a type on every page it affects.
- A worker returns one of: split (into typed subtypes, which become items),
  fix (a commit on its own branch), false-positive, or held.
- No automatic recovery tasks.  Two failed attempts hold the item for a person.
- A usage-limit failure marks the provider exhausted for an hour and returns
  the item to the queue without counting an attempt.
- Each item runs in a fresh session (reset-session before every bell).
- Every run records wall time and tokens, read from the seat's session log.

State is one SQLite file.  Usage:
  ppq.py seed --top 10            load the top gap types from the board
  ppq.py seat add claude-45       add a worker seat (provider from its type)
  ppq.py tick                     reconcile finished runs, dispatch to free seats
  ppq.py status                   items, runs, time and tokens
  ppq.py requeue ID | hold ID     manual state changes
"""

import argparse
import glob
import hashlib
import importlib.machinery
import importlib.util
import html
import inspect
import json
import os
import re
import sqlite3
import shutil
import subprocess
import sys
import time
import urllib.request
from datetime import datetime, timezone
from pathlib import Path
from urllib.request import Request, urlopen

from tmp_pressure import tmp_pressure_warning

DB = Path(os.environ.get("PPQ_DB", "/home/joe/storage/paperprinter-queue/queue.sqlite"))
WORK = DB.parent / "items"
BOARD = Path("/var/www/zone.hyperreal.enterprises/wip/paperprinter-board")
AGENCY = os.environ.get("PPQ_AGENCY", "http://127.0.0.1:7070")
RESULT_PREFIX = "PPQ_RESULT:"
OUTCOMES = {"split", "fix", "false-positive", "held", "holes", "reviewed",
            "approved", "refused"}  # approved/refused: a spec queue's sampled-review verdict
QUEUE_ROOT = Path("/home/joe/storage/ppq-queues")
GATE = Path(__file__).resolve().parent / "prose_to_hole_gate.py"
V2 = Path(__file__).resolve().parent / "prose_to_hole_v2.py"
MAX_ATTEMPTS = 2
EXHAUSTED_SECONDS = 3600
JOB_TIMEOUT_MS = 90 * 60 * 1000
REVIEW_EVERY = 5  # one fix in five is flagged for a diff read
USAGE_LIMIT = re.compile(r"usage limit|hit your limit|rate.?limit|credit balance|quota", re.I)
LIVE = {"queued", "running", "in-progress", "pending", "delivering", "accepted"}

SCHEMA = """
create table if not exists items(
  id text primary key, parent text, form text not null, gap_kind text,
  selector text, pages int, places int, rank int, board_page text,
  state text not null default 'ready', attempts int not null default 0,
  outcome text, branch text, commit_sha text, evidence text, review int default 0,
  created_at text, updated_at text);
create table if not exists runs(
  id integer primary key, item_id text, seat text, provider text, job_id text,
  session_id text, started_at text, finished_at text, state text, wall_s real,
  tok_in int, tok_cache_write int, tok_cache_read int, tok_out int, result text);
create table if not exists reopen_events(
  id integer primary key, item_id text not null, reopened_at text not null,
  attempts int not null, branch text, commit_sha text, reason text not null);
create table if not exists operator_questions(
  id integer primary key, item_id text not null, run_id integer not null,
  job_id text, reason text not null, split_depth integer not null,
  limit_reached integer not null, decision text not null, evidence_path text not null,
  created_at text not null, status text not null default 'open',
  unique(item_id, run_id, reason));
create table if not exists seats(name text primary key, provider text, enabled int default 1);
create table if not exists providers(name text primary key, exhausted_until real default 0);
create table if not exists config(key text primary key, value text);
"""
DEFAULTS = {"target_cores": "8", "cores_per_item": "4", "mint_type": "", "mint_model": "",
            # An item this many levels below a board gap type may not split again:
            # it must fix, show a false positive, or hold.  Stops split-of-split chains.
            "max_split_depth": "2",
            # The producer commit fixes branch from; must contain the corpus run's tip.
            "base_ref": "linux-parity",
            "ledger_repo": "",  # optional repo for base_ref ancestry; legacy default is mfuton-share
            # paperprinter (gap types), prose-to-hole (sources -> cited holes) or admission-review
            "kind": "paperprinter",
            # kind "spec": the queue's prompts, acceptance and seeding live in a Python file in the
            # repository that owns the work (absolute path), read afresh on every tick; see load_spec.
            "spec": "",
            "auto_seed": "0",   # kind spec: 1 = call the spec's seed() at every tick
            # printer the current pass_dir counts were taken at; a fix already in it is refused
            "pass_ref": "",
            # end-of-cycle script (render, score, census refill); empty = bell checkpoint_agent instead
            "cycle_script": "", "cycle_running": "", "cycle_target": "22",
            # when the last pass started: fixes after it name the pages the next pass re-renders
            "pass_started": "",
            # No new dispatch while the 1-minute load average is at or above this
            # (Joe 2026-12-19: keep the machine below 26 so other jobs run without slowdowns).
            "max_load": "26", "qc_max_running": "1",
            # "1": only printed-gap-mark items get seats (census items wait)
            "gapmark_only": "",
            # A split's subtypes with fewer places than this are packed into one bundle.
            "min_child_places": "20",
            # Quality checkpoint (Joe 2026-12-19): at this epoch second, or at this Claude weekly usage %
            # (read from voxterm /usage), stop dispatch and bell checkpoint_agent once to run the batch render.
            "integration_worktree": "",
            # Where seats read per-page records, walks and checker rows (the latest full pass).
            "pass_dir": "the archive rows, and the 23-page render at the base in "
                        "~/storage/paperprinter-aligned/g4-data-fields.ilFr26/pass",
            "checkpoint_at": "", "checkpoint_usage_pct": "", "checkpoint_agent": "", "checkpoint_fired": ""}


def cfg(db, key):
    row = db.execute("select value from config where key=?", (key,)).fetchone()
    return row[0] if row else DEFAULTS[key]


def now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def connect(path=None):
    path = Path(path or DB)
    path.parent.mkdir(parents=True, exist_ok=True)
    db = sqlite3.connect(path)
    db.row_factory = sqlite3.Row
    db.executescript(SCHEMA)
    return db


def item_id(form, parent=None):
    return "g" + hashlib.sha1(((parent or "") + "\0" + form).encode()).hexdigest()[:8]


def depth(db, iid):
    d = 0
    while True:
        row = db.execute("select parent from items where id=?", (iid,)).fetchone()
        if not row or not row[0]:
            return d
        d, iid = d + 1, row[0]


def record_depth_question(db, item, run, result, limit):
    """Record one durable operator question for a split refused at its depth bound.

    The run identity makes reconciliation idempotent.  This is queue state only:
    it never sends a notification or creates a child.
    """
    supplied = result.get("operator_question")
    if isinstance(supplied, dict):
        decision = (supplied.get("decision") or supplied.get("missing_capability")
                    or supplied.get("question"))
        evidence_path = supplied.get("evidence_path") or result.get("evidence_path")
    else:
        decision = supplied if isinstance(supplied, str) else None
        evidence_path = result.get("evidence_path")
    own_evidence = result.get("evidence") or "no split evidence supplied"
    decision = decision or f"split at depth {limit} refused: {own_evidence}"
    evidence_path = evidence_path or own_evidence
    at = now()
    inserted = db.execute(
        """insert or ignore into operator_questions
           (item_id,run_id,job_id,reason,split_depth,limit_reached,decision,evidence_path,
            created_at,status) values(?,?,?,?,?,?,?,?,?,'open')""",
        (item["id"], run["id"], run["job_id"], "depth-limit", depth(db, item["id"]),
         limit, str(decision), str(evidence_path), at)).rowcount
    return bool(inserted)


def add_item(db, form, gap_kind=None, pages=None, places=None, rank=None,
             board_page=None, parent=None, selector=None):
    iid = item_id(form, parent)
    db.execute("""insert or ignore into items(id,parent,form,gap_kind,selector,pages,places,rank,
                  board_page,created_at,updated_at) values(?,?,?,?,?,?,?,?,?,?,?)""",
               (iid, parent, form, gap_kind, selector, pages, places, rank, board_page, now(), now()))
    return iid


def seed_item(db, form, gap_kind, rank=0, selector=None, parent=None):
    """Add `form` for a spec's seed(): a new item, or a new generation of a finished one.

    An item's id is fixed by (parent, form), so a form whose earlier item is finished (done, split,
    cancelled) could not be seeded again. Each re-seed of a finished form gets the next generation's
    id; earlier generations and their children stay as they were. A form whose latest item is still
    live (ready, running, held) is not added again. Returns the new id, or None."""
    gen, iid = 1, item_id(form, parent)
    while True:
        row = db.execute("select state from items where id=?", (iid,)).fetchone()
        if row is None:
            break
        if row["state"] in ("ready", "running", "held"):
            return None
        gen += 1
        iid = item_id(f"{form}\0gen{gen}", parent)
    db.execute("""insert into items(id,parent,form,gap_kind,selector,rank,created_at,updated_at)
                  values(?,?,?,?,?,?,?,?)""", (iid, parent, form, gap_kind, selector, rank, now(), now()))
    return iid


# ---------------------------------------------------------------- board

def board_rows(board=BOARD):
    """Gap types from the board's queue.tsv, with the f/ page for each form."""
    links = {}
    index = (board / "index.html").read_text()
    for href, text in re.findall(r'href="(f/[^"]+)">([^<]*)', index):
        links.setdefault(html.unescape(text).strip(), str(board / href))
    rows = []
    for line in (board / "queue.tsv").read_text().splitlines()[1:]:
        cols = line.split("\t")
        if len(cols) < 6:
            continue
        rank, kind, form, _sole, pages, places = cols[:6]
        rows.append({"rank": int(rank), "gap_kind": kind, "form": form, "pages": int(pages),
                     "places": int(places), "board_page": links.get(form.strip())})
    return rows


# ---------------------------------------------------------------- agency

def http(path, body=None, method=None):
    req = Request(AGENCY + path, data=None if body is None else json.dumps(body).encode(),
                  headers={"Content-Type": "application/json", "Accept": "application/json"},
                  method=method or ("POST" if body is not None else "GET"))
    with urlopen(req, timeout=30) as resp:
        return json.load(resp)


class Agency:
    """The four Agency calls ppq makes; replaced by a fake in tests."""

    def reset_session(self, seat):
        http(f"/api/alpha/agents/{seat}/reset-session", {})

    def bell(self, seat, prompt):
        resp = http("/api/alpha/bell", {"agent-id": seat, "caller": "ppq", "mode": "work",
                                         "timeout-ms": JOB_TIMEOUT_MS, "prompt": prompt})
        job = resp.get("job-id") or resp.get("job_id")
        if not job:
            raise RuntimeError(f"bell returned no job-id: {resp}")
        return job

    def job(self, job_id):
        return http(f"/api/alpha/invoke/jobs/{job_id}").get("job") or {}

    def mint(self, seat_type, model=None):
        body = {"type": seat_type, **({"model": model} if model else {})}
        resp = http("/api/alpha/agents/auto", body)
        seat = resp.get("agent-id")
        if not seat:
            raise RuntimeError(f"mint returned no agent-id: {resp}")
        return seat

    def session_id(self, seat):
        return (http(f"/api/alpha/agents/{seat}").get("agent") or {}).get("session-id")


# ---------------------------------------------------------------- tokens

def _ts(s):
    return datetime.fromisoformat(s.replace("Z", "+00:00")) if s else None


def claude_tokens(session_id, start, end):
    """Sum usage from the Claude session log, deduplicated by message id."""
    tot = dict(tok_in=0, tok_cache_write=0, tok_cache_read=0, tok_out=0)
    if not session_id:
        return None
    files = glob.glob(os.path.expanduser(f"~/.claude/projects/*/{session_id}.jsonl"))
    if not files:
        return None
    lo, hi, seen = _ts(start), _ts(end), set()
    for line in open(files[0]):
        try:
            d = json.loads(line)
        except ValueError:
            continue
        msg = d.get("message") or {}
        u = msg.get("usage")
        if d.get("type") != "assistant" or not u:
            continue
        t = _ts(d.get("timestamp"))
        if (lo and t and t < lo) or (hi and t and t > hi):
            continue
        key = (msg.get("id"), d.get("requestId"))
        if key in seen:
            continue
        seen.add(key)
        tot["tok_in"] += u.get("input_tokens", 0)
        tot["tok_cache_write"] += u.get("cache_creation_input_tokens", 0)
        tot["tok_cache_read"] += u.get("cache_read_input_tokens", 0)
        tot["tok_out"] += u.get("output_tokens", 0)
    return tot


def codex_tokens(session_id, start, end):
    if not session_id:
        return None
    files = glob.glob(os.path.expanduser(f"~/.codex/sessions/*/*/*/rollout-*{session_id}*.jsonl"))
    if not files:
        return None
    tot = dict(tok_in=0, tok_cache_write=0, tok_cache_read=0, tok_out=0)
    lo, hi = _ts(start), _ts(end)
    for line in open(files[0]):
        try:
            d = json.loads(line)
        except ValueError:
            continue
        p = d.get("payload") or {}
        if p.get("type") != "token_count" or not p.get("info"):
            continue
        t = _ts(d.get("timestamp"))
        if (lo and t and t < lo) or (hi and t and t > hi):
            continue
        u = p["info"]["last_token_usage"]
        tot["tok_in"] += u["input_tokens"] - u.get("cached_input_tokens", 0)
        tot["tok_cache_read"] += u.get("cached_input_tokens", 0)
        tot["tok_out"] += u["output_tokens"]
    return tot


def job_usage(job):
    """Fallback: the usage block Agency records on the job."""
    u = job.get("usage") or {}
    if not u:
        return None
    return dict(tok_in=u.get("input_tokens", 0), tok_cache_write=u.get("cache_creation_input_tokens", 0),
                tok_cache_read=u.get("cache_read_input_tokens", 0), tok_out=u.get("output_tokens", 0))


# ---------------------------------------------------------------- prompt

BUNDLE = "bundle: "
MAX_CHILDREN = 5  # Joe 2026-12-19: a seat fixes heterogeneous causes together; a split is not a leaf factory


def bundle(db, ids, label=None):
    """Pack small items into one: the members are cancelled with a pointer to the bundle."""
    rows = [db.execute("select * from items where id=?", (i,)).fetchone() for i in ids]
    lines = []
    for r in rows:
        par = db.execute("select form from items where id=?", (r["parent"],)).fetchone() if r["parent"] else None
        lines.append(f"- {r['id']}: {par['form'] if par else '-'} | {r['form']} | {r['selector'] or '-'} "
                     f"| {r['pages']}/{r['places']}" + (f" | places: {r['board_page']}" if r['board_page'] else ""))
    bid = add_item(db, BUNDLE + (label or f"{len(rows)} small families: " + " ".join(ids)), "bundle",
                   max(r["pages"] or 0 for r in rows), sum(r["places"] or 0 for r in rows),
                   min(r["rank"] or 0 for r in rows), None, None, "\n".join(lines))
    for r in rows:
        db.execute("update items set state='cancelled', evidence=?, updated_at=? where id=?",
                   (f"bundled into {bid}", now(), r["id"]))
    return bid


def prompt_for(item, parent, attempt, can_split=True, base="linux-parity", pass_dir=None):
    cfg_pass = pass_dir or DEFAULTS["pass_dir"]
    where = item["board_page"] or (parent and parent["board_page"]) or str(BOARD / "index.html")
    sub = ""
    if parent:
        sub = (f"This is a subtype of the gap type: {parent['form']}\n"
               f"Subtype selector (which places belong to it): {item['selector']}\n")
    elif item["gap_kind"] == "gapmark" and item["selector"]:
        sub = f"What this item is (printed gap marks, Joe 2026-12-20: these come first): {item['selector']}\n"
    if item["form"].startswith(BUNDLE):
        sub = ("This is a BUNDLE of small gap families, packed into one item so each does not cost a whole\n"
               "session. Work through them in order. One commit per family on the same branch; for 'fix' report\n"
               "the last commit and, in evidence, each family as fixed (with expected places) or left (why).\n"
               f"Families (parent type | subtype | selector | pages/places):\n{item['selector']}\n")
    if item["gap_kind"] == "gapmark":
        # The marks were counted in a render by a recent printer, not the archive: a seat that reads the
        # archive line concludes a fix already in that printer has cleared them (g55a42550, 2026-12-21).
        origin = "In the render named below"
        printed_at = ("These marks were PRINTED by the current printer (the render named above, an ancestor of "
                      f"{base}): every fix already in {base}'s history was in force when they printed, so "
                      "'already fixed by an earlier commit' is not a valid outcome.")
    else:
        origin = "In the archived corpus run"
        printed_at = f"The archived run R5-2c375a1 was printed at 2c375a158, an ancestor of {base}."
    workdir = WORK / item["id"]
    cores = item["cores"] if "cores" in item.keys() else 4
    nmax = MAX_CHILDREN
    split_line = (f"""- split: ONLY if the item is too large to start on at all. Partition by a typed attribute (as REPORT.md
  splits G4 by immediate owner) into at most {nmax} subtypes with counts.
""" if can_split else """(split is not available: this item is already a subtype of a subtype.)
""")
    if item["gap_kind"] == "gapmark":
        # Joe 2026-12-21 end game: unrendered claims let the same causes come back round after round,
        # and a one-page render takes under a minute.
        fix_line = ("""- fix: one or more producer changes on your branch, CHECKED ON A PAGE. Before claiming a fix, render one
  listed page (the one with most places) at your branch head and count its \\grammargap marks:
    bash /home/joe/storage/paperprinter-aligned/campaign/units/arg-proofs/bin/render-page.sh <your worktree> <page> /tmp/ppq-""" + item["id"] + """
  (link tools/apm-lean in your worktree first: ln -s /home/joe/worktrees/apm-lean/master-pin tools/apm-lean;
  if your fix needs a different --library, copy the script to /tmp and change only that path). Render that
  ONE page, not more, and report the page's mark count before and after in evidence. Claim "fix" only if
  the count dropped; if it did not, keep working or hand back as held with what you found. Commit with a
  message that names this item id.
""")
    else:
        fix_line = ("""- fix: one or more producer changes on your branch. Do NOT verify it by rendering: fixes go into a ledger and
  are checked together in one batch render at the end of the cycle. Instead, in the commit message and
  in evidence, name the pages and places you expect the change to clear (from the archive rows), so the
  batch check can test that. Commit with a message that names this item id.
""")
    return f"""Requisition: E-paperprinter-cleanup — ppq item {item['id']}
PPQ item {item['id']}, attempt {attempt}. You are a fresh session with no prior context.

Gap type: {item['form']}
{sub}Kind: {item['gap_kind']}. {origin} it affects {item['pages']} pages and {item['places']} places.
Every place, grouped by page: {where}
The printer (producer) is mfuton-share: ~/code/mfuton-share, src/mfuton/lean/blueprint_render/, at commit {base}.
{printed_at}
Work only in your own worktree:
  git -C ~/code/mfuton-share worktree add ~/worktrees/mfuton-share/ppq-{item['id']} -b ppq/{item['id']} {base}
Never edit ~/code/mfuton-share itself and do not merge. Put notes and evidence in {workdir}/.
Worked example of the method (read the REPORT first, it is short):
  /home/joe/storage/paperprinter-aligned/g4-readable.iHZI3g/REPORT.md and equality/FIX-24.md

Several causes in one item are NORMAL, not a reason to split. Fix as many causes as you can in this
session, largest first, one commit per cause on the same branch. Hand back only what you could not fix,
as at most {nmax} remainder subtypes in "children" (outcome still "fix"). Splitting everything down to
single-cause leaves costs a session per leaf; do not do it.

Do exactly ONE of these:
{split_line}{fix_line}
- false-positive: the diagnostic is wrong and the prose is fine. Give the evidence and stop. The checker
  (roomlib.py) is FROZEN (decision D8): do not patch, copy-and-patch, or propose changes to it; disputed
  places are reviewed once at the end of the cycle.
- held: you need a decision from Joe or are blocked. Say exactly what.

Printing decisions already made (read before holding for a ruling; follow them):
  ~/code/futon3c/holes/labs/E-paperprinter-cleanup/ppq-printing-decisions.md
Hard envelope: at most {cores} cores. Every rg/jq/grep over the pass directory runs under `timeout 120` and on
named pages only (walk.jsonl files reach 175 MB; unbounded scans left by seats ran for hours and doubled the
box's load on 2026-12-21). Leave no process running when you return. Work from the retained records: {cfg_pass}
(<page>.records.jsonl, rows-r1.json, walk.jsonl per page). Renders are expensive on a shared machine: only when a field you need is in
neither (e.g. the lemma a gap mark names at the base), render at most 2 pages, render step only
(~/storage/paperprinter-aligned/campaign/units/arg-proofs/bin/render-page.sh <worktree> <page> <outdir>),
no dump.py, no score.py. No census or corpus-wide rerun.
The machine is shared and every process you start counts against your cores. Tests: at most ONE
targeted test (`pytest -q <file> -k <name>`), never a directory or the whole suite, never `-n`/xdist.
Search only named directories: never rg/grep/find over ~/storage, ~/code or ~ as a whole
(~/storage is ~500 GB). No builds beyond `python -m py_compile` of files you changed.
Keep command output small: everything a command prints stays in your context and is re-read on every
later step, so one 40 KB dump early costs forty times over. Never cat or print a whole records.jsonl,
walk.jsonl, rows file or large source file; select with jq/grep -m/sed -n to the lines you need, and end
any command whose output you cannot bound with `| head -c 4000`.
Budget: about 40 minutes. No corpus-wide runs, no other agents, no review rounds beyond the checks
above. Report plainly; a short honest result is worth more than an exhaustive one.

End your reply with exactly one line of this form (JSON on one line):
{RESULT_PREFIX}{{"outcome":"{'split|' if can_split else ''}fix|false-positive|held","branch":null,"commit":null,"evidence":"one or two sentences","children":[{{"form":"short subtype name","selector":"typed rule for membership","pages":0,"places":0}}]}}
children: the subtypes of a split, or the unfixed remainder of a fix; at most {nmax}; empty otherwise.
"commit" is the last commit on the branch."""


ALIGNED = Path("/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned/current")


def qc_prompt(item, attempt, cores=1):
    """Proofreading: a reader's pass over one aligned page, beside the gap repairs (Joe 2026-12-20)."""
    page = item["form"].split()[-1]
    workdir = WORK / item["id"]
    return f"""Requisition: E-paperprinter-cleanup — ppq proofreading item {item['id']}
PPQ item {item['id']}, attempt {attempt}. You are a fresh session with no prior context.

Read one printed proof as a mathematician would, and write scholia: page {page}.
  The proof as printed now (read THIS one): {ALIGNED}/printer/{page}.html
  An older printing aligned with Lean line by line (printer ea428664a, may differ; use it only to find
  which Lean line a sentence comes from): {ALIGNED}/pages/{page}.html
  Lean source: ~/code/apm-lean/problems/{page}/lean/Main.lean
  Defect classes (C1 name collision, C2 dropped map or coercion, C3 citation, C4 omitted step,
  C5 over-printing, ...): ~/storage/paperprinter-aligned/red-note-catalogue.md (read its catalogue table).
  Printing decisions already made: ~/code/futon3c/holes/labs/E-paperprinter-cleanup/ppq-printing-decisions.md
{item['selector'] or ''}
Ask of each printed step: is it true as written, does it follow from what is cited, would a reader
know which fact is meant, and is anything the argument needs left out? Gap marks are already counted
elsewhere; do not list them. Write one JSON line per scholium to {workdir}/scholia.jsonl:
  {{"page":"{page}","lean_line":0,"class":"C3 citation","printed":"the words as printed","note":"what is wrong and what a reader needs","severity":"defect|style"}}
Do not edit the printer or any page. Do not render. Budget: about 25 minutes, at most {cores} cores.

End your reply with exactly one line of this form (JSON on one line):
{RESULT_PREFIX}{{"outcome":"split|false-positive","evidence":"one or two sentences","children":[{{"form":"short defect name","selector":"page, Lean line, class, printed words","pages":1,"places":1}}]}}
false-positive: the page reads correctly (scholia may still hold style notes; no children).
split: each child is one defect class on this page for the printer to fix, at most {MAX_CHILDREN};
  places = how many places on the page show it."""

FACETS = """Arthur: composition, compatibility, complementarity
Simondon: antagonism, corrective artifice, associated milieu, recurrence
Cybersyn: viability, variety, channel, escalation, autonomy boundary
Illich: access, user control, dependency, monopoly, limit
Ostrom: boundary, rule fit, monitoring, conflict, revision, nesting
MaxNeef: holder need, satisfier, synergy, inhibition, destruction
Lucas: participation, alternative purpose, production knowledge
Mondragon: education, member authority, capital, federation, maintenance
AIF: observation, belief, selection, enactment, assurance
BenefitHarm: holder effect, exposure, counterfactual, confirmation, persistence, harm review"""


def prose_prompt(item, attempt, cores=1, last_error=None):
    workdir = WORK / item["id"]
    retry = (f"\nYour previous attempt failed the gate with:\n{last_error}\nFix exactly that.\n"
             if last_error else "")
    return f"""Requisition: E-prose-to-hole — prose-to-hole item {item['id']}
Prose-to-hole item {item['id']}, attempt {attempt}. You are a fresh session with no prior context.
{retry}
Subject: {item['form']}
Sources (paths under ~/code; read all of them, and only these plus files they link that you need):
{item['selector']}

Task: turn what these sources want, and what remains unsupplied, into an Account(FUTON) entry whose
residuals are CITED HOLES. Coding agents are compilers for text: a hole must carry its source prose
forward, never replace it with a one-line summary.

Do not read RIGHT-ACTION-FUTON-ACCOUNT-V0.md, account.json, or E-prose-to-hole.md: this run is a
blind calibration against entries written by hand.

Rules:
- One residual per distinct want or open question the sources state. Do not invent wants they do not
  state, and do not turn activity or silence into a want.
- A mission's "## Acceptance checklist (2026-09-30)" lines were written later by an agent as one-line
  summaries; they are not the mission's own words. Cite the mission prose a checklist line summarises.
  If no prose states it, you may cite the checklist line, but say so in "reading" ("checklist only;
  the mission prose does not state this") and prefer want-unknown.
- Each residual's hole is one of:
  value-missing: the source states the want; the residual's question names the typed value or
    evidence that would satisfy it (not the want restated). E.g. a stated want "make X worth using" ->
    question "whether X reduces total effort compared with the route people actually use".
  want-unknown: the source does not yet say what is wanted (common at IDENTIFY). The question names
    what the operator or the next phase must supply. Keep it open; do not guess.
- Judge a resolver for every want-unknown residual (and whenever useful for value-missing):
  agent: another agent can settle it by reading or asking, e.g. locate a named benchmark result;
  operator: only Joe can supply the preference or authority, e.g. choose between two stated policies;
  source-author: the mission author/reviewer must clarify its contract, e.g. define an ambiguous acceptance bar.
- Judge actionability. Use "advanceable" only with both a bounded next_operation and an observable
  completion_predicate; use "required-operator" with resolver "operator" when Joe must decide;
  otherwise use "preparation". lineage_id and cites[id].anchor are optional judgments.
- Cite each residual: the exact file (path relative to ~/code), line range, the file's sha256, and the
  verbatim excerpt of those lines (copy, do not paraphrase). Put your paraphrase in "reading".
- Judgments record what the sources say, one per lens listed in "material" (exactly one each).
  standing is one of: source, reported, historical, proposed, open.
- Lens and facet must come from this vocabulary (lens: facets):
{FACETS}

Write {workdir}/draft.json with this shape:
{{"entry": {{"subject": "{item['form']}", "scope": "prose-to-hole/{item['id']}", "material": ["<lens>", ...],
   "judgments": [{{"lens": "...", "facet": "...", "standing": "...", "source": "<path>#<anchor>", "statement": "<clause>"}}],
   "receipts": [],
   "residuals": [{{"id": "<SHORT-id>", "lens": "...", "facet": "...", "kind": "<slug>", "close_with": "",
                  "question": "whether/which/how ...", "lineage_id": "<optional stable id>",
                  "resolver": "agent|operator|source-author", "actionability": "advanceable|preparation|required-operator",
                  "next_operation": "<bounded operation when advanceable>",
                  "completion_predicate": "<observable postcondition when advanceable>"}}]}},
 "cites": {{"<SHORT-id>": {{"path": "...", "lines": [first, last], "sha256": "...", "excerpt": "...",
                          "reading": "...", "hole": "value-missing|want-unknown", "anchor": "<optional heading>"}}}}}}
Then run:
  python3 {V2} finalize {workdir}/draft.json --adapter {workdir}/adapter.json --out {workdir}/record.json
  python3 {GATE} {workdir}/record.json
and correct draft.json until the gate prints PASS. If a cited source is dirty or uncommitted, do not
commit another person's file: return held and name that file.

Budget: about 15 minutes, at most {cores} core(s). No other agents.
End your reply with exactly one line (JSON on one line):
{RESULT_PREFIX}{{"outcome":"holes|held","record":"{workdir}/record.json","evidence":"N residuals: a value-missing, b want-unknown; one sentence on anything uncertain"}}"""


def rejudge_prompt(item, attempt, cores=1, last_error=None):
    """Re-judge a v1 record under v2: keep its citations, add the judgments v2 needs. Much cheaper
    than re-extracting: the worker reads only the cited passages (codex-23 round 3: a backfilled,
    defaulted residual is inadmissible until re-judged)."""
    workdir = WORK / item["id"]
    old = WORK / item["selector"].split(":", 1)[1]
    retry = (f"\nYour previous attempt failed with:\n{last_error}\nFix exactly that.\n" if last_error else "")
    return f"""Requisition: E-prose-to-hole — re-judge item {item['id']} under record v2
Re-judge {item['form']}, attempt {attempt}. You are a fresh session with no prior context.
{retry}
An earlier run wrote {old}/record.json: cited holes for this subject. A mechanical backfill made
{old}/v2/record-*.json from it, with judgment fields DEFAULTED (see each residual's "defaulted"), so
the War Machine cannot admit them. Your job is to supply those judgments, not to redo the extraction.

Steps:
1. Copy {old}/record.json to {workdir}/draft.json. Keep every residual, citation path, line range and
   excerpt unless step 3 applies. Do not add or drop residuals unless one plainly restates another.
2. For each residual, read its cited passage (and the surrounding section, nothing more) and add:
   - resolver, REQUIRED for want-unknown, optional for value-missing:
       agent: another agent can settle it by reading or asking (e.g. locate a named benchmark result);
       operator: only Joe can supply the preference or authority (e.g. choose between two stated policies);
       source-author: the mission's author/reviewer must clarify its own contract (e.g. an ambiguous bar).
     Do not default to operator: choose operator only when the prose says Joe decides or only Joe knows.
   - actionability: "advanceable" only with BOTH next_operation (a bounded action someone can take)
     and completion_predicate (an observable postcondition); "required-operator" only with resolver
     operator; otherwise "preparation".
   - lineage_id: "{item['form']}#<residual id>".
   - If a question merely restates its excerpt, rewrite it to name the missing value or decision.
3. Then run:
     python3 {V2} finalize {workdir}/draft.json --adapter {workdir}/adapter.json --out {workdir}/record.json
     python3 {GATE} {workdir}/record.json
   If finalize says an excerpt cannot be placed, the source changed since the earlier run: re-cite the
   same want from the current file (new lines and verbatim excerpt). If a source is dirty or
   uncommitted, return held and name the file; do not commit other people's files.
   Fix the draft until the gate prints PASS for every record.

Budget: about 10 minutes, at most {cores} core(s). Read only the cited files. No other agents, no
searches over ~/storage, ~/code or ~ as a whole.
End your reply with exactly one line (JSON on one line):
{RESULT_PREFIX}{{"outcome":"holes|held","record":"{workdir}/record.json","evidence":"N residuals re-judged: resolvers a agent, b operator, c source-author; d advanceable; one sentence on anything uncertain"}}"""


REVIEW_CHECKS = ("cite_matches_source", "operation_bounded", "predicate_observable", "not_invented")


def review_prompt(item, attempt, cores=1, last_error=None):
    """Independent review of a subject's advanceable residuals before WM admission (Joe 2026-12-20:
    all of them in, Kimi reviewing). The reviewer reads each proposal and the cited source lines and
    writes one disposition per residual; it admits nothing itself."""
    workdir = WORK / item["id"]
    retry = (f"\nYour previous attempt failed with:\n{last_error}\nFix exactly that.\n" if last_error else "")
    return f"""Requisition: E-prose-to-hole — admission review {item['id']}
Admission review {item['id']}, attempt {attempt}. You are a fresh session with no prior context.
{retry}
Subject: {item['form']}
Residuals to review, one JSON object per line: {workdir}/residuals.jsonl
Each line gives the proposal record path ("record"), its receipt_digest, the residual_key and
residual_id, the cited source file (source_path, relative to ~/code) and span, the question, the
next_operation and the completion_predicate.

You are the independent reviewer. Another agent proposed these residuals from the source prose; the
War Machine will take each one you admit as a concrete piece of work on this subject. The proposal gate
has ALREADY checked mechanically that each citation's excerpt is the source's text at those lines, so do
not re-read whole source files. Read each residual and its cited excerpt in the record (open the source
only if the excerpt is too short to judge), and ask two things:
- not_invented: does the residual ask only for what the excerpt states? The commonest fault is a proposer
  adding detail the source never asked for (extra paths, fields, gates, measurements, reports).
- operation_bounded / predicate_observable: is next_operation one piece of work an agent could finish
  (not a whole campaign), and is completion_predicate something a later reader could check in a file,
  commit, test or record?
Set cite_matches_source true unless the excerpt plainly does not support the residual's reading.
Admit only when all four checks hold; otherwise refuse with one sentence a person can act on. Be quick:
this is a filter for scope inflation, not an audit. Do not edit the records, the sources or anything
under ~/code.

Write {workdir}/review.jsonl, exactly one line per residual in residuals.jsonl, no others:
{{"receipt_digest": "...", "residual_key": "...", "residual_id": "...", "disposition": "admit|refuse",
 "reason": "<one sentence>", "checks": {{"cite_matches_source": true, "operation_bounded": true,
 "predicate_observable": true, "not_invented": true}}}}

Budget: about 5 minutes. Keep command output small (| head -c 4000). No other agents.
End your reply with exactly one line (JSON on one line):
{RESULT_PREFIX}{{"outcome":"reviewed","record":"{workdir}/review.jsonl","evidence":"N residuals: a admit, b refuse; one sentence on the commonest refusal"}}"""


def review_errors(workdir):
    """Why a review file cannot be accepted: it must cover each residual exactly once, with a
    disposition, a reason, all four checks, and admit only when every check holds."""
    want = [json.loads(l) for l in (workdir / "residuals.jsonl").read_text().splitlines() if l.strip()]
    keys = {(r["receipt_digest"], r["residual_key"]) for r in want}
    try:
        got = [json.loads(l) for l in (workdir / "review.jsonl").read_text().splitlines() if l.strip()]
    except (OSError, ValueError) as exc:
        return [f"review.jsonl unreadable: {exc}"]
    errors, seen = [], set()
    for g in got:
        k = (g.get("receipt_digest"), g.get("residual_key"))
        if k not in keys:
            errors.append(f"line for a residual not in residuals.jsonl: {k}")
        elif k in seen:
            errors.append(f"residual reviewed twice: {k}")
        seen.add(k)
        checks = g.get("checks") or {}
        if g.get("disposition") not in ("admit", "refuse"):
            errors.append(f"{k}: disposition must be admit or refuse")
        if not str(g.get("reason") or "").strip():
            errors.append(f"{k}: reason is empty")
        if any(not isinstance(checks.get(c), bool) for c in REVIEW_CHECKS):
            errors.append(f"{k}: checks must give true/false for each of {', '.join(REVIEW_CHECKS)}")
        elif g.get("disposition") == "admit" and not all(checks[c] for c in REVIEW_CHECKS):
            errors.append(f"{k}: admitted although a check is false")
    errors.extend(f"residual not reviewed: {k}" for k in sorted(keys - seen))
    return errors


def parse_result(text):
    lines = [l[len(RESULT_PREFIX):].strip() for l in (text or "").splitlines()
             if l.strip().startswith(RESULT_PREFIX)]
    if not lines:
        return None
    try:
        r = json.loads(lines[-1].strip().strip("`"))
    except ValueError:
        return None
    if r.get("outcome") not in OUTCOMES:
        return None
    if r["outcome"] == "split" and not r.get("children"):
        return None
    return r


# ---------------------------------------------------------------- spec queues

def load_spec(db):
    """The queue spec named by config `spec` (Joe 2026-12-22: Axolotl's queue lives in futon2, not here).

    A spec is a Python file in the repository that owns the work. It is re-read on every call, so an
    edit there takes effect at the next tick without touching ppq. It provides:
      prompt(item, attempt, cores, last_error, workdir) -> str     (required) the bell text
      accept(item, result, workdir) -> list[str]                    (optional) reasons to refuse a
          returned result; a refusal counts an attempt and the reasons go to the next prompt
      dispatchable(ready, running) -> list[item]                    (optional) which ready items may
          start now, in order (e.g. one integration at a time)
      seed(add, items) -> None                                      (optional) `ppq.py spec-seed`: add
          items from live data; add(form, kind, rank=0, selector=None, parent=None) returns the new id,
          or None when the form's latest item is still live (seed_item: finished forms re-seed as a
          new generation)
    Items are dicts of the items table. A split/fix result's children may name their own "kind".
    """
    path = Path(cfg(db, "spec"))
    if not path.is_absolute() or not path.is_file():
        raise SystemExit(f"ppq: config spec must be an absolute path to a file, got {str(path)!r}")
    loader = importlib.machinery.SourceFileLoader(f"ppq_spec_{abs(hash(str(path)))}", str(path))
    module = importlib.util.module_from_spec(importlib.util.spec_from_loader(loader.name, loader))
    loader.exec_module(module)
    if not callable(getattr(module, "prompt", None)):
        raise SystemExit(f"ppq: spec {path} defines no prompt(item, attempt, cores, last_error, workdir)")
    return module


# ---------------------------------------------------------------- tick

def provider_ok(db, provider, t):
    row = db.execute("select exhausted_until from providers where name=?", (provider,)).fetchone()
    return not row or row[0] <= t


def default_gate(record):
    spec = __import__("importlib.util").util.spec_from_file_location("prose_to_hole_gate", GATE)
    mod = __import__("importlib.util").util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.gate(record)


def default_finalize(draft, adapter):
    spec = __import__("importlib.util").util.spec_from_file_location("prose_to_hole_v2", V2)
    mod = __import__("importlib.util").util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.finalize(draft, adapter, require_judged=True)


def stale_fix(db, result, repo=None):
    """A 'fix' whose commit is already in the printer the places were counted at (config pass_ref)
    cannot clear them: the count was taken with that commit in. Returns the note for the next
    session, or None."""
    ref, sha = cfg(db, "pass_ref"), result.get("commit")
    if result.get("outcome") != "fix" or not ref or not sha:
        return None
    repo = repo or Path.home() / "code/mfuton-share"
    if subprocess.run(["git", "-C", str(repo), "merge-base", "--is-ancestor", sha, ref],
                      capture_output=True).returncode != 0:
        return None
    return (f"REJECTED EARLIER ATTEMPT: a session reported 'fix' citing commit {sha}, but {sha} is already "
            f"in printer {ref}, where these places were counted, so it cannot clear them. Find what the "
            f"printer still does wrong at the listed places and commit a change that is not in {ref}.")


def finish_run(db, run, job, agency, t, gate_fn=default_gate, finalize_fn=default_finalize):
    item = db.execute("select * from items where id=?", (run["item_id"],)).fetchone()
    text = job.get("result") or job.get("terminal-message") or job.get("error") or ""
    started = job.get("started-at") or run["started_at"]
    finished = job.get("finished-at") or now()
    wall = (_ts(finished) - _ts(started)).total_seconds() if started and finished else None
    session = run["session_id"]
    if not session or session == "pending":
        try:
            session = agency.session_id(run["seat"])
        except Exception:
            session = None
    reader = codex_tokens if run["provider"] == "codex" else claude_tokens
    toks = reader(session, started, finished) or job_usage(job) or {}
    db.execute("""update runs set finished_at=?, state=?, wall_s=?, session_id=?, tok_in=?,
                  tok_cache_write=?, tok_cache_read=?, tok_out=?, result=? where id=?""",
               (finished, job.get("state"), wall, session, toks.get("tok_in"), toks.get("tok_cache_write"),
                toks.get("tok_cache_read"), toks.get("tok_out"), text[-20000:], run["id"]))
    result = parse_result(text)
    if result is None and USAGE_LIMIT.search(text):
        db.execute("insert or replace into providers(name,exhausted_until) values(?,?)",
                   (run["provider"], t + EXHAUSTED_SECONDS))
        db.execute("update items set state='ready', updated_at=? where id=?", (now(), item["id"]))
        return "usage-limit"
    if result is None:
        attempts = item["attempts"] + 1
        state = "held" if attempts >= MAX_ATTEMPTS else "ready"
        db.execute("update items set state=?, attempts=?, evidence=?, updated_at=? where id=?",
                   (state, attempts, f"no {RESULT_PREFIX} line; job state {job.get('state')}", now(), item["id"]))
        return state
    split_limit = int(cfg(db, "max_split_depth"))
    if result["outcome"] == "split" and depth(db, item["id"]) >= split_limit:
        if not record_depth_question(db, item, run, result, split_limit):
            return "held"
        db.execute("""update items set state='held', outcome='split-depth-limit', evidence=?,
                      attempts=attempts+1, updated_at=? where id=?""",
                   (result.get("evidence"), now(), item["id"]))
        return "held"
    if cfg(db, "kind") == "spec" and callable(getattr(spec := load_spec(db), "accept", None)):
        try:
            errors = list(spec.accept(dict(item), result, WORK / item["id"]) or [])
        except Exception as exc:  # a spec that cannot judge must not accept by default
            errors = [f"spec accept raised {type(exc).__name__}: {exc}"]
        if errors:
            attempts = item["attempts"] + 1
            state = "held" if attempts >= MAX_ATTEMPTS else "ready"
            db.execute("update items set state=?, attempts=?, outcome='gate-failed', evidence=?, updated_at=? "
                       "where id=?", (state, attempts, "\n".join(errors)[:4000], now(), item["id"]))
            return state
    if cfg(db, "kind") == "prose-to-hole" and result["outcome"] == "holes":
        try:
            workdir = WORK / item["id"]
            draft = json.loads((workdir / "draft.json").read_text())
            adapter = json.loads((workdir / "adapter.json").read_text())
            adapter["raw_result_digest"] = hashlib.sha256(text.encode()).hexdigest()
            (workdir / "adapter.json").write_text(json.dumps(adapter, indent=2) + "\n")
            records = finalize_fn(draft, adapter)
            errors = []
            for record in records:
                errors.extend(gate_fn(record))
            if not errors:
                for n, record in enumerate(records, 1):
                    name = "record.v2.json" if len(records) == 1 else f"record.v2-{n}.json"
                    (workdir / name).write_text(json.dumps(record, ensure_ascii=False, indent=2) + "\n")
        except (OSError, ValueError, subprocess.CalledProcessError) as exc:
            errors = [f"record unreadable: {exc}"]
        if errors:
            attempts = item["attempts"] + 1
            state = "held" if attempts >= MAX_ATTEMPTS else "ready"
            db.execute("update items set state=?, attempts=?, outcome='gate-failed', evidence=?, updated_at=? "
                       "where id=?", (state, attempts, "\n".join(errors)[:4000], now(), item["id"]))
            return state
        db.execute("update items set state='done', outcome='holes', evidence=?, attempts=attempts+1, "
                   "updated_at=? where id=?", (result.get("evidence"), now(), item["id"]))
        return "done"
    if cfg(db, "kind") == "admission-review" and result["outcome"] == "reviewed":
        errors = review_errors(WORK / item["id"])
        if errors:
            attempts = item["attempts"] + 1
            state = "held" if attempts >= MAX_ATTEMPTS else "ready"
            db.execute("update items set state=?, attempts=?, outcome='review-invalid', evidence=?, updated_at=? "
                       "where id=?", (state, attempts, "\n".join(errors)[:4000], now(), item["id"]))
            return state
        (WORK / item["id"] / "reviewer.json").write_text(json.dumps(
            {"seat": run["seat"], "provider": run["provider"], "job": run["job_id"],
             "review_sha256": hashlib.sha256((WORK / item["id"] / "review.jsonl").read_bytes()).hexdigest()},
            indent=2) + "\n")
        db.execute("update items set state='done', outcome='reviewed', evidence=?, attempts=attempts+1, "
                   "updated_at=? where id=?", (result.get("evidence"), now(), item["id"]))
        return "done"
    if result["outcome"] == "split" and item["form"].startswith(BUNDLE):
        db.execute("update items set state='held', outcome='split-bundle-refused', evidence=?, attempts=attempts+1, "
                   "updated_at=? where id=?",
                   ("split refused for bundle: " + (result.get("evidence") or ""), now(), item["id"]))
        return "held"
    stale = stale_fix(db, result)
    if stale:
        attempts = item["attempts"] + 1
        state = "held" if attempts >= MAX_ATTEMPTS else "ready"
        db.execute("update items set state=?, attempts=?, outcome='fix-stale', selector=?, evidence=?, "
                   "updated_at=? where id=?", (state, attempts, (item["selector"] or "") + "\n" + stale,
                                                stale, now(), item["id"]))
        return state
    state = {"split": "split", "fix": "done", "false-positive": "done", "held": "held",
             "approved": "done", "refused": "done"}[result["outcome"]]
    review = 0
    if result["outcome"] == "fix":
        fixes = db.execute("select count(*) from items where outcome='fix'").fetchone()[0]
        review = int((fixes + 1) % REVIEW_EVERY == 1)
    db.execute("""update items set state=?, outcome=?, branch=?, commit_sha=?, evidence=?, review=?,
                  attempts=attempts+1, updated_at=? where id=?""",
               (state, result["outcome"], result.get("branch"), result.get("commit"),
                result.get("evidence"), review, now(), item["id"]))
    children = (result.get("children") or []) if result["outcome"] in ("split", "fix") else []
    if len(children) > MAX_CHILDREN:  # keep the largest, pack the rest into one remainder
        children = sorted(children, key=lambda c: -(c.get("places") or 0))
        rest = children[MAX_CHILDREN - 1:]
        children = children[:MAX_CHILDREN - 1] + [{
            "form": f"remainder: {len(rest)} subtypes", "pages": max(c.get("pages") or 0 for c in rest),
            "places": sum(c.get("places") or 0 for c in rest),
            "selector": "; ".join(f"{c.get('form')}: {c.get('selector')}" for c in rest)}]
    kind = "red-note" if item["gap_kind"] == "qc-read" else item["gap_kind"]  # a reader's finding is a repair
    kids = [(add_item(db, child.get("form", "?"), child.get("kind") or kind, child.get("pages"), child.get("places"),
                      item["rank"], item["board_page"], parent=item["id"], selector=child.get("selector")),
             child.get("places") or 0) for child in children]
    # Subtypes below the floor do not get a session each: they go into one bundle (Joe 2026-12-19).
    small = ([] if cfg(db, "kind") == "spec" else  # a spec's children are whole steps, not subtypes
             [k for k, places in kids if places < int(cfg(db, "min_child_places"))])
    if len(small) >= 2:
        bundle(db, small, f"small subtypes of {item['id']}: " + " ".join(small))
    return state


def _git(wt, *args, check=False):
    return subprocess.run(["git", "-C", str(wt), *args], capture_output=True, text=True, check=check)


def _union_json(wt, path):
    """Readings tables are flat {name: reading} maps that every fix appends to: merge by key union."""
    ours, theirs = (json.loads(_git(wt, "show", f":{n}:{path}").stdout or "{}") for n in (2, 3))
    clash = [k for k in theirs if k in ours and ours[k] != theirs[k]]
    merged = {**theirs, **ours}
    (Path(wt) / path).write_text(json.dumps(merged, indent=1, ensure_ascii=False) + "\n")
    _git(wt, "add", path)
    return clash


def integrate(db, item_id, sha, wt=None):
    """Merge one fix onto the integration branch as soon as it lands (a merge queue), so the next
    worker starts from every earlier fix. Readings-table conflicts are resolved by key union; any
    other conflict sends the item back to be rebased by a fresh session. Returns a short status."""
    wt = Path(wt or cfg(db, "integration_worktree") or "")
    if not str(wt) or not wt.exists() or not sha:
        return "no-integration"
    if _git(wt, "merge-base", "--is-ancestor", sha, "HEAD").returncode == 0:
        return "already"
    r = _git(wt, "merge", "--no-edit", "-q", sha)
    if r.returncode != 0:
        files = _git(wt, "diff", "--name-only", "--diff-filter=U").stdout.split()
        if files and all(f.endswith("-readings.json") for f in files):
            for f in files:
                _union_json(wt, f)
            r = _git(wt, "commit", "--no-edit", "-q")
        if r.returncode != 0:
            _git(wt, "merge", "--abort")
            head = _git(wt, "rev-parse", "--short", "HEAD").stdout.strip()
            db.execute("""update items set state='ready', outcome='rebase', selector=coalesce(selector,'')||?,
                          updated_at=? where id=?""",
                       (f"\nREBASE: your earlier fix {sha[:10]} conflicts with the integration branch in "
                        f"{', '.join(files)}. Start a fresh branch from {head}, re-apply the same change "
                        f"(git cherry-pick {sha[:10]} and resolve), keeping both sides' intent; report fix.",
                        now(), item_id))
            return "conflict: " + " ".join(files)
    broken = undefined_names(wt)
    if broken:
        # Two fixes can each be sound and still merge into a NameError (checkpoint 2: one removed a
        # local another still read; 91 declarations stopped printing). Undo the merge, send it back.
        _git(wt, "reset", "--hard", "-q", "HEAD^1")
        head = _git(wt, "rev-parse", "--short", "HEAD").stdout.strip()
        db.execute("""update items set state='ready', outcome='rebase', selector=coalesce(selector,'')||?,
                      updated_at=? where id=?""",
                   (f"\nREBASE: merging your fix {sha[:10]} into the integration branch leaves undefined "
                    f"names ({'; '.join(broken[:5])}). Start a fresh branch from {head}, re-apply the change "
                    f"so it works with what is there now, check with pyflakes; report fix.", now(), item_id))
        return "undefined names: " + "; ".join(broken[:3])
    head = _git(wt, "rev-parse", "--short", "HEAD").stdout.strip()
    db.execute("insert or replace into config values('base_ref',?)", (head,))
    return "integrated " + head


def undefined_names(wt):
    """pyflakes 'undefined name' findings in the .py files the last merge changed (a fraction of a
    second; no tests, no render). pyflakes also reports names in unreachable code; those count too
    (gap_class.py had one, removed on the integration branch)."""
    files = [f for f in _git(wt, "diff", "--name-only", "HEAD^1", "HEAD").stdout.split()
             if f.endswith(".py") and (Path(wt) / f).exists()]
    if not files:
        return []
    exe = shutil.which("pyflakes") or str(Path.home() / ".local/bin/pyflakes")
    if not Path(exe).exists():
        return []
    r = subprocess.run([exe, *files], cwd=wt, capture_output=True, text=True)
    return [ln for ln in r.stdout.splitlines() if "undefined name" in ln]


def claude_weekly_used_pct():
    try:
        with urllib.request.urlopen("http://localhost:8081/usage", timeout=20) as r:
            return float(json.load(r)["providers"]["claude"]["weekly_used_pct"])
    except Exception:  # noqa: BLE001 - no reading means no usage trigger, not a stop
        return None


CHECKPOINT_PROMPT = """ppq quality checkpoint ({why}). Dispatch is stopped (target_cores 0); running items finish.
1) Wait until `ppq.py status` shows 0 running. 2) `ppq.py ledger`: merge every PENDING fix onto a new branch
ppq/integration-2 off base_ref in a worktree under ~/worktrees/mfuton-share/ (never in ~/code/mfuton-share).
3) Render once, at most 4 cores: the 23-page sample plus each fix's expected pages, scored with the frozen
checker (~/storage/paperprinter-queue/room/roomlib-r1.py) and instance answers (room/instance_answers.sh).
4) Compare expected clears per fix, and any rises, against base. 5) Report to Joe: clears vs expected, rises,
usage %, and whether to resume (ppq.py target 24 --cores-per-item 2)."""


def checkpoint_due(db, t, usage_fn):
    if cfg(db, "checkpoint_fired"):
        return None
    at, pct = cfg(db, "checkpoint_at"), cfg(db, "checkpoint_usage_pct")
    if at and t >= float(at):
        return "time limit reached"
    if pct:
        used = usage_fn()
        if used is not None and used >= float(pct):
            return f"Claude weekly usage {used:.0f}% >= {pct}%"
    return None


def cycle_busy(db, t):
    """A cycle is running (config cycle_running = its start time) unless that is over 12 h old."""
    started = cfg(db, "cycle_running")
    return bool(started) and t - float(started) < 12 * 3600


def integration_head(db):
    """Short sha of the integration worktree's HEAD ('' if unknown): a drained queue is only
    re-measured when fixes have landed since the last pass (pass_ref)."""
    wt = cfg(db, "integration_worktree")
    if not wt:
        return ""
    return _git(Path(wt), "rev-parse", "--short=9", "HEAD").stdout.strip()


def launch_cycle(script, why):
    """Start the end-of-cycle script detached from the tick, in its own systemd unit."""
    subprocess.Popen(["systemd-run", "--user", "--collect", "--unit", f"ppq-cycle-{int(time.time())}",
                      "bash", script, why], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)


def spec_seed(db, spec):
    """Run the spec's seed(add, items); return the ids it actually inserted."""
    added = []
    def add(form, kind, rank=0, selector=None, parent=None):
        iid = seed_item(db, form, kind, rank, selector, parent)
        if iid:
            added.append(iid)
        return iid
    items = [dict(r) for r in db.execute("select * from items")]
    if "work_root" in inspect.signature(spec.seed).parameters:  # opt-in: the queue's items dir
        spec.seed(add, items, work_root=WORK)
    else:
        spec.seed(add, items)
    return added


def with_operator_note(selector, note):
    """Add an operator's note to a selector. A selector that is a JSON object (a review's) gets it
    under "operator_note" so it still parses; any other selector gets the note appended as text."""
    try:
        obj = json.loads(selector) if selector else None
    except ValueError:
        obj = None
    if isinstance(obj, dict):
        obj["operator_note"] = "\n".join(x for x in (obj.get("operator_note"), note) if x)
        return json.dumps(obj)
    return (selector or "") + "\n" + note


def author_seat(db, item_id):
    """The seat whose finished run returned the fix for this item (the latest such run), or None."""
    for run in db.execute("select seat, result from runs where item_id=? and finished_at is not null "
                          "order by finished_at desc, id desc", (item_id,)):
        r = parse_result(run["result"] or "")
        if r and r.get("outcome") == "fix":
            return run["seat"]
    return None


def pair_seats(db, seats, ready, limit):
    """Give each ready item, in order, the first free seat it may use. A review never goes to the seat
    that wrote the fix it reviews; it waits for another seat instead (claude-67 2026-12-27: the axolotl
    spec refused such reviews, and the first free seat was often the author's)."""
    free, pairs = list(seats), []
    for item in ready:
        if not free or len(pairs) >= limit:
            break
        barred = author_seat(db, item["parent"]) if item["gap_kind"] == "review" and item["parent"] else None
        seat = next((s for s in free if s["name"] != barred), None)
        if seat is None:
            continue
        free.remove(seat)
        pairs.append((seat, item))
    return pairs


def tick(db, agency, t=None, dry=False, gate_fn=default_gate, load_fn=None, usage_fn=None,
         finalize_fn=default_finalize, launch_fn=None, head_fn=None):
    t = t or time.time()
    log = []
    warning = tmp_pressure_warning()
    if warning:
        log.append(("ppq:", warning))
    for run in db.execute("select * from runs where finished_at is null").fetchall():
        job = agency.job(run["job_id"])
        if (job.get("state") or job.get("status")) in LIVE:
            continue
        state = finish_run(db, run, job, agency, t, gate_fn, finalize_fn)
        log.append((run["item_id"], state))
        if state == "done" and cfg(db, "integration_worktree"):
            row = db.execute("select outcome, commit_sha from items where id=?", (run["item_id"],)).fetchone()
            if row["outcome"] == "fix":
                log.append((run["item_id"], integrate(db, run["item_id"], row["commit_sha"])))
    if cfg(db, "kind") == "spec" and cfg(db, "auto_seed") == "1" and not dry:
        # The spec re-reads live data each tick (new census, accepted fixes awaiting integration).
        # A seed that fails is logged; it must not stop finished runs being recorded or dispatch.
        spec = load_spec(db)
        if callable(getattr(spec, "seed", None)):
            try:
                log.extend((iid, "seeded") for iid in spec_seed(db, spec))
            except Exception as exc:
                log.append(("-", f"spec seed raised {type(exc).__name__}: {exc}"))
            db.commit()
    why = checkpoint_due(db, t, usage_fn or claude_weekly_used_pct)
    script = cfg(db, "cycle_script")
    if script and not dry and not cycle_busy(db, t):
        # Measure and refill without waiting for anyone: on the checkpoint time, or as soon as
        # no repair item is left to dispatch (a drained queue must not sit idle).
        repair_ready = db.execute("select count(*) from items where state='ready' "
                                  "and coalesce(gap_kind,'')!='qc-read'" +
                                  (" and gap_kind='gapmark'" if cfg(db, "gapmark_only") == "1" else "")
                                  ).fetchone()[0]
        # Printed gap marks come first (Joe 2026-12-20): once this pass's gap-mark round has no
        # ready item left, measure again rather than wait for census items to drain too.
        round_form = f"%[render-{cfg(db, 'pass_ref')[:9]}]"
        round_seeded, round_ready = db.execute(
            "select count(*), coalesce(sum(state='ready'),0) from items where gap_kind='gapmark' "
            "and form like ?", (round_form,)).fetchone()
        drained = (int(cfg(db, "target_cores")) > 0
                   and (repair_ready == 0 or (round_seeded > 0 and round_ready == 0))
                   and (head_fn or integration_head)(db) not in ("", cfg(db, "pass_ref")))
        if why or drained:
            why = why or "queue drained"
            db.execute("insert or replace into config values('cycle_running',?)", (str(int(t)),))
            db.execute("insert or replace into config values('checkpoint_fired',?)", (why,))
            (launch_fn or launch_cycle)(script, why)
            log.append(("cycle", why))
    elif why and not dry and not script:
        for k, v in (("target_cores", "0"), ("checkpoint_fired", why)):
            db.execute("insert or replace into config values(?,?)", (k, v))
        if cfg(db, "checkpoint_agent"):
            agency.bell(cfg(db, "checkpoint_agent"), CHECKPOINT_PROMPT.format(why=why))
        log.append(("checkpoint", why))
    per = int(cfg(db, "cores_per_item"))
    running = db.execute("select count(*) from runs where finished_at is null").fetchone()[0]
    slots = max(0, int(cfg(db, "target_cores")) // per - running)
    if (load_fn or os.getloadavg)()[0] >= float(cfg(db, "max_load")):
        slots = 0  # record results, dispatch nothing until the machine has room
    busy = {r[0] for r in db.execute("select seat from runs where finished_at is null")}
    seats = [s for s in db.execute("select * from seats where enabled=1 order by name")
             if s["name"] not in busy and provider_ok(db, s["provider"], t)]
    # gapmark_only (Joe 2026-12-21): the checker census is ground for InkUp, not a target; with
    # Codex usage short, only printed-gap-mark items get seats.
    only_gm = cfg(db, "gapmark_only") == "1"
    n_ready = db.execute("select count(*) from items where state='ready'" +
                         (" and gap_kind='gapmark'" if only_gm else "")).fetchone()[0]
    mint_type = cfg(db, "mint_type")
    while mint_type and not dry and len(seats) < min(slots, n_ready) and provider_ok(db, mint_type, t):
        name = agency.mint(mint_type, cfg(db, "mint_model") or None)
        db.execute("insert or replace into seats(name,provider,enabled) values(?,?,1)", (name, mint_type))
        seats.append(db.execute("select * from seats where name=?", (name,)).fetchone())
        log.append((name, "minted"))
    # Children inherit their parent's board rank, so a split type's subtypes come next.
    ready = db.execute("""select * from items where state='ready'
                          order by rank, parent is null, places desc""").fetchall()
    # Proofreading (QC) is a thin stream beside the repairs: at most qc_max_running at once.
    qc_free = int(cfg(db, "qc_max_running") or 1) - db.execute(
        """select count(*) from runs r join items i on i.id=r.item_id
           where r.finished_at is null and i.gap_kind='qc-read'""").fetchone()[0]
    keep = []
    for it in ready:
        if only_gm and it["gap_kind"] != "gapmark":
            continue
        if it["gap_kind"] == "qc-read":
            if qc_free <= 0:
                continue
            qc_free -= 1
        keep.append(it)
    ready = keep
    spec = load_spec(db) if cfg(db, "kind") == "spec" and seats else None
    if spec is not None and callable(getattr(spec, "dispatchable", None)):
        running_items = [dict(r) for r in db.execute("select * from items where state='running'")]
        ready = spec.dispatchable([dict(r) for r in ready], running_items)
    for seat, item in pair_seats(db, seats, ready, slots):
        parent = item["parent"] and db.execute("select * from items where id=?", (item["parent"],)).fetchone()
        if spec is not None and dry:
            # A spec's prompt() may record the dispatch (Axolotl's bases.tsv), so a dry run
            # must not call it.
            log.append((item["id"], f"would dispatch to {seat['name']}"))
            continue
        if spec is not None:
            try:
                prompt = spec.prompt(dict(item), item["attempts"] + 1, per,
                                     item["evidence"] if item["outcome"] in {"gate-failed", "reopened"} else None,
                                     WORK / item["id"])
            except ValueError as exc:
                # The spec cannot state this item's work (Axolotl: no eligible integration batch,
                # or master and the dispatch base have diverged). Hold it with the reason. Letting
                # the raise through rolled the whole tick back, so the item was retried and raised
                # again every minute and nothing else in the queue was recorded or dispatched.
                why = f"prompt refused: {exc}"
                if item["evidence"]:  # keep the gate refusal that sent the item back
                    why += f"\nEarlier evidence:\n{item['evidence']}"
                db.execute("update items set state='held', outcome='held', evidence=?, updated_at=? where id=?",
                           (why, now(), item["id"]))
                log.append((item["id"], why))
                continue
        elif cfg(db, "kind") == "prose-to-hole":
            make = rejudge_prompt if (item["selector"] or "").startswith("rejudge:") else prose_prompt
            prompt = make(item, item["attempts"] + 1, per,
                          item["evidence"] if item["outcome"] == "gate-failed" else None)
        elif cfg(db, "kind") == "admission-review":
            prompt = review_prompt(item, item["attempts"] + 1, per,
                                   item["evidence"] if item["outcome"] == "review-invalid" else None)
        elif item["gap_kind"] == "qc-read":
            prompt = qc_prompt(item, item["attempts"] + 1, per)
        else:
            prompt = prompt_for({**dict(item), "cores": per}, parent, item["attempts"] + 1,
                                can_split=(depth(db, item["id"]) < int(cfg(db, "max_split_depth"))
                                           and not item["form"].startswith(BUNDLE)),
                                base=cfg(db, "base_ref"), pass_dir=cfg(db, "pass_dir"))
        if dry:
            log.append((item["id"], f"would dispatch to {seat['name']}"))
            continue
        (WORK / item["id"]).mkdir(parents=True, exist_ok=True)
        agency.reset_session(seat["name"])
        job = agency.bell(seat["name"], prompt)
        if cfg(db, "kind") == "prose-to-hole":
            code_rev = subprocess.run(["git", "-C", str(Path(__file__).resolve().parents[1]),
                                       "rev-parse", "HEAD"], check=True, capture_output=True,
                                      text=True).stdout.strip()
            adapter = {"queue": "prose-to-hole", "item": item["id"], "seat": seat["name"],
                       "job": job, "model": cfg(db, "mint_model") or seat["provider"],
                       "code_rev": code_rev,
                       "prompt_digest": hashlib.sha256(prompt.encode()).hexdigest(),
                       "raw_result_digest": "pending"}
            (WORK / item["id"] / "adapter.json").write_text(json.dumps(adapter, indent=2) + "\n")
        db.execute("""insert into runs(item_id,seat,provider,job_id,session_id,started_at)
                      values(?,?,?,?,?,?)""", (item["id"], seat["name"], seat["provider"], job, "pending", now()))
        db.execute("update items set state='running', updated_at=? where id=?", (now(), item["id"]))
        log.append((item["id"], f"dispatched {job} to {seat['name']}"))
    db.commit()
    return log


# ---------------------------------------------------------------- report

def status(db, out=sys.stdout):
    counts = dict(db.execute("select state, count(*) from items group by state").fetchall())
    running = db.execute("select count(*) from runs where finished_at is null").fetchone()[0]
    per = int(cfg(db, "cores_per_item"))
    out.write(f"target {cfg(db, 'target_cores')} cores at {per} per item; {running} running "
              f"({running * per} cores); load average {os.getloadavg()[0]:.1f}; "
              f"mint {cfg(db, 'mint_type') or 'off'} {cfg(db, 'mint_model')}\n")
    for p in db.execute("select * from providers where exhausted_until > ?", (time.time(),)):
        out.write(f"provider {p['name']} exhausted until "
                  f"{datetime.fromtimestamp(p['exhausted_until'], timezone.utc):%H:%M}Z\n")
    out.write("\nOperator questions:\n")
    questions = db.execute("""select * from operator_questions where status='open'
                              order by created_at, id""").fetchall()
    if not questions:
        out.write("  (none)\n")
    for q in questions:
        decision = " ".join(q["decision"].splitlines())
        out.write(f"  {q['item_id']} run={q['run_id']} job={q['job_id']} "
                  f"depth={q['split_depth']}/{q['limit_reached']} {decision}\n"
                  f"    evidence: {q['evidence_path']}  opened {q['created_at']}\n")
    out.write("\nitems: " + ", ".join(f"{k} {v}" for k, v in sorted(counts.items())) + "\n")
    out.write("\nitems:\n")
    for it in db.execute("select * from items order by rank, parent is not null, id"):
        ind = "  " if it["parent"] else ""
        out.write(f"{ind}{it['id']} {it['state']:8s} {it['outcome'] or '':14s} p={it['pages']} "
                  f"n={it['places']}{' REVIEW' if it['review'] else ''}  {it['form'][:70]}\n")
    out.write("\nruns:\n")
    for r in db.execute("select * from runs order by id"):
        wall = f"{r['wall_s'] / 60:5.1f}m" if r["wall_s"] else "  ...  "
        toks = (f"out={r['tok_out'] or 0:,} read={r['tok_cache_read'] or 0:,} "
                f"write={r['tok_cache_write'] or 0:,} in={r['tok_in'] or 0:,}") if r["finished_at"] else ""
        out.write(f"  {r['id']:3d} {r['item_id']} {r['seat']:10s} {r['state'] or 'running':8s} {wall} {toks}\n")
    tot = db.execute("""select count(*), sum(wall_s), sum(tok_out), sum(tok_cache_read), sum(tok_cache_write),
                        sum(tok_in) from runs where finished_at is not null""").fetchone()
    if tot[0]:
        out.write(f"\nfinished runs {tot[0]}: {(tot[1] or 0) / 60:.0f} min, out {tot[2] or 0:,}, "
                  f"cache read {tot[3] or 0:,}, cache write {tot[4] or 0:,}, in {tot[5] or 0:,}\n")


def board(db, out_dir=BOARD, checkpoint=Path.home() / "storage/paperprinter-queue/checkpoint-1/compare.out"):
    """Write ppq.html beside the gap board: each queued gap type with what its subtree has done.
    'Places' is the scope an item was given, not places cleared; clears are measured by renders."""
    items = [dict(r) for r in db.execute("select * from items")]
    kids = {}
    for it in items:
        kids.setdefault(it["parent"], []).append(it)
    def leaves(it):
        ch = [c for c in kids.get(it["id"], []) if c["state"] != "cancelled"]
        return [it] if not ch else [x for c in ch for x in leaves(c)]
    cols = ("fix", "false-positive", "held", "ready", "running")
    def cat(x):
        if x["state"] == "done":
            return x["outcome"] or "done"
        return "held" if x["state"] == "held" else ("running" if x["state"] == "running" else "ready")
    rows, tot = [], {c: 0 for c in cols}
    for it in items:
        if it["parent"] is not None or it["state"] == "cancelled":
            continue
        n = {c: 0 for c in cols}
        for x in leaves(it):
            c = cat(x)
            if c in n:
                n[c] += 1
                tot[c] += 1
        rows.append((it, n))
    rows.sort(key=lambda r: -(r[0]["places"] or 0))
    esc = html.escape
    def link(it):
        bp = it["board_page"] or ""
        name = esc(it["form"][:140])
        if bp.startswith(str(out_dir) + "/"):
            return f'<a href="{esc(bp[len(str(out_dir)) + 1:])}">{name}</a>'
        return name
    body = "".join(f"<tr><td>{link(it)}</td><td>{it['places']}</td>"
                   + "".join(f"<td>{n[c] or ''}</td>" for c in cols) + "</tr>" for it, n in rows)
    cp = esc(checkpoint.read_text()) if checkpoint.exists() else "(no checkpoint yet)"
    page = (f'<!doctype html><meta charset="utf-8"><title>PaperPrinter repair queue</title>'
            f'<style>body{{font-family:sans-serif;margin:2em}}td,th{{padding:2px 8px;text-align:left}}'
            f'tr:nth-child(even){{background:#f4f4f4}}pre{{font-size:12px}}</style>'
            f'<h1>PaperPrinter repair queue (ppq)</h1><p>Updated {now()}. <a href="index.html">Gap board</a> · '
            f'<a href="../paperprinter-aligned/current/">Aligned proofs</a></p>'
            f'<p>Each row is a gap type from the board as queued. Columns count the leaf items of its subtree '
            f'(after splits) by outcome. Totals: ' + ", ".join(f"{c} {tot[c]}" for c in cols) + '. '
            f'"Places" is the scope the type was given; fixes are checked by batch renders, not per item.</p>'
            f'<table><tr><th>gap type</th><th>places</th>' + "".join(f"<th>{c}</th>" for c in cols)
            + f'</tr>{body}</table><h2>Last checkpoint render (frozen checker r1)</h2><pre>{cp}</pre>')
    tmp = out_dir / "ppq.html.tmp"
    tmp.write_text(page)
    tmp.replace(out_dir / "ppq.html")
    idx = out_dir / "index.html"
    t = idx.read_text()
    if 'href="ppq.html"' not in t:
        t = t.replace('<a href="../paperprinter-aligned/current/">Aligned proofs</a></p>',
                      '<a href="../paperprinter-aligned/current/">Aligned proofs</a> · '
                      '<a href="ppq.html"><b>Repair queue progress (ppq)</b></a></p>', 1)
        idx.write_text(t)
    return len(rows)


def reopen_fix(db, iid, reason):
    """Withdraw a completed fix for rework, preserving attempt numbering and run history."""
    reason = reason.strip()
    if not reason:
        raise ValueError("reopen requires a nonblank reason")
    at = now()
    # Record the old fix before clearing it. The guarded INSERT takes the write
    # lock, and a failed withdrawal must not leave an event behind.
    db.execute("savepoint reopen_fix")
    try:
        event = db.execute("""insert into reopen_events(item_id, reopened_at, attempts, branch, commit_sha, reason)
            select id, ?, attempts, branch, commit_sha, ? from items
            where id=? and state='done' and outcome='fix' and not exists (
                select 1 from runs where item_id=items.id and finished_at is null
            )""", (at, reason, iid))
        if event.rowcount != 1:
            raise ValueError(f"{iid}: reopen requires a done fix with no unfinished run")
        updated = db.execute("""update items
            set state='ready', outcome='reopened', review=0, updated_at=?,
                evidence='Operator reopened fix ' || coalesce(commit_sha, '(unrecorded)') || ': ' || ?,
                branch=null, commit_sha=null
            where id=?""", (at, reason, iid))
        if updated.rowcount != 1:
            raise ValueError(f"{iid}: failed to withdraw fix")
    except Exception:
        db.execute("rollback to reopen_fix")
        db.execute("release reopen_fix")
        raise
    else:
        db.execute("release reopen_fix")


def ledger(db, out=sys.stdout, repo=None):
    """Every fix, its branch and commit, and whether base_ref already contains it."""
    repo = repo or cfg(db, "ledger_repo") or Path.home() / "code/mfuton-share"
    base = cfg(db, "base_ref")
    tip = _git(repo, "rev-parse", "--verify", "--end-of-options", f"{base}^{{commit}}")
    if tip.returncode:
        raise ValueError(f"cannot resolve ledger base {base!r} in {repo}")
    shallow = _git(repo, "rev-parse", "--is-shallow-repository")
    # In shallow history an ancestry proof is conclusive, but failure to find
    # one is not. Also fail closed if Git cannot identify the history mode.
    complete = shallow.returncode == 0 and shallow.stdout.strip() == "false"
    rows = db.execute("select id, form, branch, commit_sha from items "
                      "where outcome='fix' order by updated_at").fetchall()
    pending = unknown = 0
    for r in rows:
        rc = (_git(repo, "merge-base", "--is-ancestor", "--", r["commit_sha"], tip.stdout.strip()).returncode
              if r["commit_sha"] else 128)
        status = "in-base" if rc == 0 else "PENDING" if rc == 1 and complete else "UNKNOWN"
        pending += status == "PENDING"
        unknown += status == "UNKNOWN"
        out.write(f"{r['id']} {status:7s} {r['branch'] or '-':16s} "
                  f"{(r['commit_sha'] or '-')[:10]:10s} {r['form'][:50]}\n")
    suffix = f", {unknown} ancestry unknown" if unknown else ""
    out.write(f"{len(rows)} fixes, {pending} not yet in base {base}{suffix}\n")


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--db", type=Path, default=None)
    ap.add_argument("--queue", default="paperprinter",
                    help="queue name; paperprinter uses the original database, others live under " + str(QUEUE_ROOT))
    sub = ap.add_subparsers(dest="cmd", required=True)
    s = sub.add_parser("seed"); s.add_argument("--top", type=int, default=10)
    s.add_argument("--kind", action="append", help="hole, flag, reader, run (default all)")
    s = sub.add_parser("seat"); s.add_argument("action", choices=["add", "disable", "enable"])
    s.add_argument("name"); s.add_argument("--provider")
    s = sub.add_parser("tick"); s.add_argument("--dry-run", action="store_true")
    sub.add_parser("spec-seed", help="kind spec: add items from live data with the spec's seed()")
    sub.add_parser("status")
    s = sub.add_parser("bundle", help="pack small items into one item (members are cancelled)")
    s.add_argument("ids", nargs="+"); s.add_argument("--label")
    s = sub.add_parser("integrate", help="merge pending fixes onto the integration worktree now")
    sub.add_parser("board", help="write ppq.html (queue progress) beside the gap board")
    sub.add_parser("ledger", help="fixes made, and whether each is already in base_ref")
    s = sub.add_parser("target", help="set the core load-out; seats are minted to fit")
    s.add_argument("cores", type=int); s.add_argument("--cores-per-item", type=int)
    s.add_argument("--mint", help="seat type[:model] to mint when short of seats, or 'off'")
    s = sub.add_parser("add", help="add an item by hand, e.g. a cause shared across types")
    s.add_argument("form"); s.add_argument("--rank", type=int, default=0)
    s.add_argument("--selector"); s.add_argument("--parent"); s.add_argument("--kind")
    s.add_argument("--pages", type=int); s.add_argument("--places", type=int)
    s = sub.add_parser("config", help="set a config key, e.g. base_ref or max_split_depth")
    s.add_argument("key", choices=sorted(DEFAULTS)); s.add_argument("value")
    s = sub.add_parser("reopen", help="withdraw a completed fix for rework, preserving its runs")
    s.add_argument("id"); s.add_argument("--why", required=True)
    for name in ("requeue", "hold", "cancel"):
        s = sub.add_parser(name); s.add_argument("id"); s.add_argument("--why")
        s.add_argument("--subtree", action="store_true", help="also every descendant not yet running")
    a = ap.parse_args(argv)
    if a.cmd == "board" and a.queue != "paperprinter":
        ap.error("board is only for paperprinter; use ppq_view.py for other queues")
    global WORK
    path = a.db or (DB if a.queue == "paperprinter" else QUEUE_ROOT / a.queue / "queue.sqlite")
    WORK = Path(path).parent / "items"
    db = connect(path)
    if a.cmd == "seed":
        # Most widespread first, as the board's index ranks them (queue.tsv's own
        # rank column orders by sole blockers).
        rows = sorted((r for r in board_rows() if not a.kind or r["gap_kind"] in a.kind),
                      key=lambda r: (-r["pages"], -r["places"]))[:a.top]
        for rank, r in enumerate(rows, 1):
            add_item(db, r["form"], r["gap_kind"], r["pages"], r["places"], rank, r["board_page"])
        db.commit(); print(f"seeded {len(rows)}")
    elif a.cmd == "seat":
        if a.action == "add":
            provider = a.provider or re.sub(r"-\d+$", "", a.name)
            db.execute("insert or replace into seats(name,provider,enabled) values(?,?,1)", (a.name, provider))
        else:
            db.execute("update seats set enabled=? where name=?", (int(a.action == "enable"), a.name))
        db.commit()
    elif a.cmd == "spec-seed":
        spec = load_spec(db)
        if not callable(getattr(spec, "seed", None)):
            raise SystemExit("ppq: this spec has no seed(add, items)")
        added = spec_seed(db, spec)
        db.commit(); print(f"seeded {len(added)}", *added)
    elif a.cmd == "tick":
        for iid, what in tick(db, Agency(), dry=a.dry_run):
            print(iid, what)
        if a.queue == "paperprinter" and not a.dry_run and BOARD.is_dir():
            board(db)  # keep the public progress page current, once a minute with the timer
    elif a.cmd == "target":
        sets = {"target_cores": a.cores}
        if a.cores_per_item:
            sets["cores_per_item"] = a.cores_per_item
        if a.mint:
            kind, _, model = ("" if a.mint == "off" else a.mint).partition(":")
            sets.update(mint_type=kind, mint_model=model)
        for k, v in sets.items():
            db.execute("insert or replace into config values(?,?)", (k, str(v)))
        db.commit()
    elif a.cmd == "add":
        print(add_item(db, a.form, a.kind, a.pages, a.places, a.rank, None, a.parent, a.selector))
        db.commit()
    elif a.cmd == "status":
        status(db)
    elif a.cmd == "bundle":
        print(bundle(db, a.ids, a.label)); db.commit()
    elif a.cmd == "integrate":
        for r in db.execute("select id, commit_sha from items where outcome='fix' order by updated_at").fetchall():
            print(r["id"], integrate(db, r["id"], r["commit_sha"]))
        db.commit()
    elif a.cmd == "board":
        print(board(db), "gap types on", BOARD / "ppq.html")
    elif a.cmd in {"ledger", "reopen"}:
        try:
            if a.cmd == "ledger":
                ledger(db)
            else:
                reopen_fix(db, a.id, a.why)
                db.commit()
                print(f"reopened {a.id}")
        except ValueError as exc:
            print(f"ppq: {exc}", file=sys.stderr)
            return 1
    elif a.cmd == "config":
        db.execute("insert or replace into config values(?,?)", (a.key, a.value)); db.commit()
    else:
        state = {"requeue": "ready", "hold": "held", "cancel": "cancelled"}[a.cmd]
        ids, frontier = [a.id], [a.id]
        while a.subtree and frontier:
            frontier = [r[0] for f in frontier for r in db.execute("select id from items where parent=?", (f,))]
            ids += frontier
        for iid in ids:
            row = db.execute("select selector from items where id=?", (iid,)).fetchone()
            selector = row["selector"] if row else None
            if a.why and a.cmd == "requeue":
                selector = with_operator_note(selector, f"Operator note ({a.cmd}): {a.why}")
            db.execute("""update items set state=?, attempts=0, evidence=coalesce(?, evidence), updated_at=?,
                          selector=? where id=? and state not in ('running','split','done')""",
                       (state, a.why, now(), selector, iid))
        db.commit()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
