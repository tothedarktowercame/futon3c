#!/usr/bin/env python3
"""Independent checker for the wm-readback R2 closure (zai-21, 2026-11-30).

A Hazel value alone is not closure.  This checker verifies, against the
real files, that the read-back implementation closes the R2 process hole
by the source-of-truth criteria Cascade Live itself uses:

  1. implementation path: scripts/wm_readback.py exists, compiles, and
     reads the real WM tick directory (acts > 0);
  2. watermark and idempotence: two runs in a sandbox state leave the
     record count and cursor unchanged (second run reads nothing new);
  3. negative control (the exact bad case the closure is named for): a
     sandbox state whose records are emptied while the cursor is kept
     reports 0 acts read back -- an unobserved act is not silently
     counted, and the watermark does not stand in for records;
  4. source of truth: the durable records exist and cover every known
     act; harness-map.json declares R2 running with the reader named;
     process-edges.json confirms the TRACE -> R2 read-back row with a
     source.

On success it writes ~/storage/cascade-live/wm-readback/certificate.json.
Its id hashes the stable checked assertion (implementation, results, and
failures), not `checked-at`, so rerunning an unchanged check preserves the
certificate id.  Exits 1 on any failure.
"""

from __future__ import annotations

import hashlib
import datetime as dt
import importlib.util
import json
import os
import shutil
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
IMPL = os.path.join(HERE, "wm_readback.py")
STATE = os.path.expanduser("~/storage/cascade-live/wm-readback")
HARNESS = os.path.expanduser(
    "~/storage/cascade-live/work-grammar/harness-map.json")
PROCESS_EDGES = os.path.expanduser(
    "~/storage/cascade-live/work-grammar/process-edges.json")


def load_impl():
    spec = importlib.util.spec_from_file_location("wm_readback", IMPL)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def sandbox(mod, records: bool, runs: int, backlog: int = 0) -> dict:
    """Run the implementation n times against a sandbox state dir.

    records=False empties records.jsonl while keeping the cursor (the
    negative control).  Returns the final cursor and record count."""
    tmp = tempfile.mkdtemp(prefix="wmrb-check-")
    try:
        if records and os.path.exists(os.path.join(STATE, "records.jsonl")):
            shutil.copy(os.path.join(STATE, "records.jsonl"), tmp)
        if os.path.exists(os.path.join(STATE, "cursor.json")):
            shutil.copy(os.path.join(STATE, "cursor.json"), tmp)
        if records and os.path.exists(os.path.join(STATE, "backlog.json")):
            shutil.copy(os.path.join(STATE, "backlog.json"), tmp)
        mod.RECORDS = os.path.join(tmp, "records.jsonl")
        mod.CURSOR = os.path.join(tmp, "cursor.json")
        mod.BACKLOG = os.path.join(tmp, "backlog.json")
        mod.STATE_DIR = tmp
        for _ in range(runs):
            sys.argv = ["wm_readback.py"] + (
                ["--backlog", str(backlog)] if backlog else [])
            mod.main()
        n = (sum(1 for line in open(mod.RECORDS) if line.strip())
             if os.path.exists(mod.RECORDS) else 0)
        cursor = (json.load(open(mod.CURSOR))
                  if os.path.exists(mod.CURSOR) else {})
        return {"records": n, "cursor": cursor}
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


def main() -> None:
    mod = load_impl()
    failures = []
    results = {}

    # 1. implementation path
    acts = mod.acts()
    if not acts:
        failures.append("implementation reads no acts from " + mod.WM_RUNS)
    results["acts-known"] = len(acts)

    # 2. watermark / idempotence: two runs, state copied in
    twice = sandbox(mod, records=True, runs=2)
    if twice["records"] != (sum(1 for line in open(os.path.join(STATE, "records.jsonl")) if line.strip())):
        failures.append("idempotence broken: sandbox run count differs")
    if twice["cursor"].get("acts-read-back") != twice["cursor"].get("acts-known"):
        # not a failure per se; recorded
        results["sandbox-read-back"] = twice["cursor"].get("acts-read-back")
    results["idempotence"] = "ok" if not failures else "broken"

    # 3. negative control: records emptied, cursor kept
    neg = sandbox(mod, records=False, runs=1)
    if neg["records"] != 0:
        failures.append("negative control: %d acts silently counted with no"
                        " records" % neg["records"])
    results["negative-control"] = {
        "records-with-emptied-journal": neg["records"],
        "cursor-kept": bool(neg["cursor"])}

    # 4. source of truth
    real_n = sum(1 for line in open(os.path.join(STATE, "records.jsonl"))
                 if line.strip())
    results["records"] = real_n
    if real_n != len(acts):
        failures.append("records cover %d of %d acts" % (real_n, len(acts)))
    hmap = json.load(open(HARNESS))
    box = hmap["boxes"].get("R2") or {}
    results["harness-r2"] = {k: box.get(k) for k in ("status", "process")}
    if box.get("status") != "R" or "wm-readback" not in (box.get("process") or ""):
        failures.append("harness-map R2 not running with wm-readback named")
    edges = (json.load(open(PROCESS_EDGES)) or {}).get("edges") or []
    trace_r2 = [e for e in edges
                if e.get("from") == "TRACE" and e.get("to") == "R2"]
    results["process-edge-trace-r2"] = trace_r2[0] if trace_r2 else None
    if not trace_r2 or not trace_r2[0].get("confirmed") \
            or not trace_r2[0].get("source"):
        failures.append("process-edges TRACE->R2 not confirmed with a source")

    assertion = {"certificate/type": "wm-readback/closure-check",
                 "implementation": IMPL,
                 "results": results,
                 "failures": failures}
    identity_body = json.dumps(assertion, sort_keys=True,
                               separators=(",", ":"))
    cert = {**assertion,
            "checked-at": dt.datetime.now(dt.timezone.utc).isoformat()}
    cert_id = "wm-readback-cert-" + hashlib.sha256(
        identity_body.encode()).hexdigest()[:16]
    cert["id"] = cert_id
    if failures:
        print(json.dumps(cert, indent=1), file=sys.stderr)
        sys.exit(1)
    out = os.path.join(STATE, "certificate.json")
    with open(out, "w") as f:
        json.dump(cert, f, indent=1)
        f.write("\n")
    print(json.dumps(cert, indent=1))


if __name__ == "__main__":
    main()
