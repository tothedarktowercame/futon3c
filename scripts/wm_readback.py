#!/usr/bin/env python3
"""wm-readback: systematic read-back of War Machine tick records (R2).

Hazel Notice-room closure iteration 5, zai-21, 2026-11-30.  The R2
'Structured observation' hole on Cascade Live says the WM trace store is
never read back ("the watcher re-reads repos; most acts are not read
back", a draft process link 'no source records it').  This script is the
smallest viable systematic read-back path, built on the existing
machinery: the WM tick grammar of the cascade-live observable catalogue
(sources.py::ticks), the cascade-live storage convention for typed
records, and (unchanged here) the xiang turn readings.

An ACT is one main tick run record (a click's route-ledger entry) under
~/code/futon2/data/wm-runs.  Reading an act back writes one typed record
with full provenance to ~/storage/cascade-live/wm-readback/records.jsonl.

Watermark semantics (no 25-act creep, no silent omission):
  - The cursor records the newest act seen.  A normal run reads back ONLY
    acts strictly newer than the cursor.
  - On the FIRST run the cursor is initialised to the newest act and the
    pre-existing backlog (every act at or before it) is DECLARED, not
    read: its size and refs go to backlog.json.  Backlog acts are read
    only by an explicit `--backlog N` run (oldest first), which moves
    them into records.jsonl.  Every run reports backlog-remaining.

Entrypoint: invocable (this script); idempotent (a run with no new acts
writes no records and changes no counts).  Scheduling is left to the R10
watcher (Giraffe watcher, 30 min) on review -- see README.

Read-only everywhere except ~/storage/cascade-live/wm-readback/.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import os
import re
import sys

WM_RUNS = os.path.expanduser("~/code/futon2/data/wm-runs")
ACT_RE = re.compile(r"tick-run-record-(\d{4}-\d{2}-\d{2})[^.]*\.edn")
STATE_DIR = os.path.expanduser("~/storage/cascade-live/wm-readback")
RECORDS = os.path.join(STATE_DIR, "records.jsonl")
CURSOR = os.path.join(STATE_DIR, "cursor.json")
BACKLOG = os.path.join(STATE_DIR, "backlog.json")


def acts() -> list[str]:
    out = [n for n in os.listdir(WM_RUNS) if ACT_RE.fullmatch(n)]
    out.sort(key=lambda n: (ACT_RE.fullmatch(n).group(1), n))
    return out


def provenance(ref: str) -> dict:
    path = os.path.join(WM_RUNS, ref)
    st = os.stat(path)
    with open(path, "rb") as f:
        sha = hashlib.sha256(f.read()).hexdigest()
    return {"act": ref, "date": ACT_RE.fullmatch(ref).group(1),
            "sha256": sha, "size": st.st_size,
            "mtime-utc": dt.datetime.fromtimestamp(
                st.st_mtime, dt.timezone.utc).isoformat()}


def read_state() -> tuple[set, str | None, list[str]]:
    done: set[str] = set()
    cursor_newest = None
    backlog: list[str] = []
    if os.path.exists(RECORDS):
        with open(RECORDS) as f:
            for line in f:
                if line.strip():
                    done.add(json.loads(line)["act"])
    if os.path.exists(CURSOR):
        with open(CURSOR) as f:
            cursor_newest = json.load(f).get("newest-act")
    if os.path.exists(BACKLOG):
        with open(BACKLOG) as f:
            backlog = json.load(f).get("backlog", [])
    return done, cursor_newest, backlog


def append_records(recs: list[dict]) -> None:
    os.makedirs(STATE_DIR, exist_ok=True)
    with open(RECORDS, "a") as f:
        for r in recs:
            f.write(json.dumps(r) + "\n")


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--backlog", type=int, default=0,
                    help="explicitly read N oldest backlog acts")
    args = ap.parse_args()

    all_acts = acts()
    done, cursor_newest, backlog = read_state()
    run_at = dt.datetime.now(dt.timezone.utc).isoformat()

    if cursor_newest is None:
        # First run: initialise the watermark at the newest act and
        # DECLARE the pre-existing backlog.  Nothing is silently read.
        cursor_newest = all_acts[-1]
        backlog = [a for a in all_acts if a <= cursor_newest]
        chosen: list[str] = []
    else:
        chosen = [a for a in all_acts
                  if a > cursor_newest and a not in done]

    backlog_read: list[str] = []
    if args.backlog > 0 and backlog:
        backlog_read = backlog[:args.backlog]
        backlog = [a for a in backlog if a not in backlog_read]

    new_records = [{
        "type": "wm-readback/record",
        "run-at": run_at,
        "watermark-before": cursor_newest,
        "how": "new-act" if r in chosen else "explicit-backlog",
        **provenance(r),
    } for r in chosen + backlog_read]
    if new_records:
        append_records(new_records)
    done |= set(chosen) | set(backlog_read)

    os.makedirs(STATE_DIR, exist_ok=True)
    cursor_newest = max(cursor_newest, all_acts[-1])
    with open(CURSOR, "w") as f:
        json.dump({"type": "wm-readback/cursor", "run-at": run_at,
                   "newest-act": cursor_newest,
                   "acts-known": len(all_acts),
                   "acts-read-back": len(done)}, f, indent=1)
        f.write("\n")
    with open(BACKLOG, "w") as f:
        json.dump({"type": "wm-readback/backlog",
                   "declared-at": run_at,
                   "note": ("pre-existing acts at or before the initial "
                            "watermark; read only by explicit --backlog N"),
                   "backlog": backlog}, f, indent=1)
        f.write("\n")

    unread = [a for a in all_acts if a not in done]
    assert len(done) + len(unread) == len(all_acts)
    certificate = {
        "certificate/type": "wm-readback/run",
        "run-at": run_at,
        "input-root": WM_RUNS,
        "acts-total": len(all_acts),
        "acts-read-back": len(done),
        "acts-unread": len(unread),
        "backlog-declared-remaining": len(backlog),
        "read-this-run": {"new-acts": len(chosen),
                          "explicit-backlog": len(backlog_read)},
        "newest-act": cursor_newest,
        "records-file": RECORDS,
    }
    print(json.dumps(certificate, indent=1), file=sys.stderr)


if __name__ == "__main__":
    main()
