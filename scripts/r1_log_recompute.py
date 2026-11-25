#!/usr/bin/env python3
"""Recompute R1 from Cascade Live's record log when the log changes (claude-5, 2026-11-25).

Wires cascade_records.recompute to claude-14's R1 computation (scripts/r1_from_log.bb, which
runs futon2.aif.r1-belief from babashka). When the hash of the records, A, types and prior has
changed since the last run:
  1. run r1_from_log.bb (60 s timeout; a failure or timeout raises and nothing is written, so
     the hash is not advanced and the next run tries again);
  2. write ~/storage/cascade-live/r1-from-log.json: {log-hash, A-version, computed-at, beliefs};
  3. append R1's change events, in r1-entity-events format (scripts/r1_entity_events.py), to
     ~/storage/cascade-live/r1-from-log-events.jsonl. A separate file from r1-entity-events.jsonl,
     which logs R1-draft.md's beliefs: both name benefit:B17, and one stream holding two R1s
     would read as one belief flipping between them.
  4. append, for each benefit whose belief changed or appeared, a DEDUCED record
     (cascade_records.append_deduced, records/deduced.jsonl) with its derivation: the ids of
     the records that moved it and of those with no channel, the A version, the log hash, and
     the commits of r1_from_log.bb and futon2.aif.r1-belief. R1's output is a deduced claim
     (claude-14 after R. S. Cox, 2026-11-25); the log's union never feeds it back into R1.
Event kinds as in r1_entity_events: "state" when a benefit's belief (its distribution over
rungs) moved, appeared or disappeared; "evidence" when the belief is unchanged but the records
that moved it, or the records with no channel, changed. The A version is checked: the output
must name the A version the log holds now, or nothing is written.

  python3 scripts/r1_log_recompute.py            # prints one line; exit 0 when unchanged
"""
import datetime, json, os, subprocess, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cascade_records as R
import r1_entity_events as E

HOME = os.path.expanduser("~")
CL = os.path.join(HOME, "storage/cascade-live")
OUT = os.path.join(CL, "r1-from-log.json")
EVENTS = os.path.join(CL, "r1-from-log-events.jsonl")
FUTON2 = os.path.join(HOME, "code/futon2")
BB = os.path.join(os.path.dirname(os.path.abspath(__file__)), "r1_from_log.bb")


def run_bb(timeout=60):
    p = subprocess.run(["bb", BB], capture_output=True, text=True, timeout=timeout)
    if p.returncode != 0:
        raise RuntimeError(f"r1_from_log.bb failed ({p.returncode}): {p.stderr.strip()[-400:]}")
    return json.loads(p.stdout)


def _last_commit(repo, path):
    def git(*a):
        return subprocess.run(["git", "-C", repo, *a], capture_output=True, text=True,
                              timeout=20).stdout.strip()
    sha = git("log", "-1", "--format=%H", "--", path)
    return sha + ("+dirty" if git("status", "--porcelain", "--", path) else "") if sha else None


def program_shas():
    """The commits of the code that computed R1 (+dirty if the working file differs)."""
    here = os.path.dirname(os.path.abspath(__file__))
    return {"scripts/r1_from_log.bb (futon3c)": _last_commit(os.path.dirname(here),
                                                             "scripts/r1_from_log.bb"),
            "futon2.aif.r1-belief": _last_commit(FUTON2, "src/futon2/aif/r1_belief.clj")}


def _ids(names, records):
    """r1_from_log.bb names records by key when they have one, else by id: map to ids."""
    out = []
    for n in names:
        hit = [r["id"] for r in records if r.get("key") == n or r["id"] == n]
        out += hit or [n]
    return sorted(set(out))


def as_entities(beliefs):
    """r1_entity_events' shape: {entity: {state, modality, evidence, pin}}."""
    out = {}
    for b in beliefs:
        out[b["benefit"]] = {
            "state": json.dumps(b["belief"], sort_keys=True),
            "modality": f"computed:record-log {b['A-version']}",
            "evidence": {"moved-by": sorted(b.get("moved-by", [])),
                         "no-channel": sorted(b.get("no-channel", []))},
            "pin": f"A:{b['A-version']}"}   # not the log hash: that moves on every append
    return out


def step(d=R.DIR, out=OUT, events=EVENTS, compute=run_bb, now=None, programs=program_shas):
    """One recompute; returns a summary dict. compute() returns r1_from_log.bb's output."""
    summary = {"changed": False}

    def fn(h):
        beliefs = compute()
        want = R.load_A(d)["version"]
        got = {b["A-version"] for b in beliefs}
        if got and got != {want}:
            raise RuntimeError(f"R1 used A {sorted(got)}, the log holds {want}")
        at = now or datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds")
        old = {}
        if os.path.exists(out):
            prev = R._jload(out)
            old = as_entities(prev["beliefs"])
        new = as_entities(beliefs)
        sources = {"records-log-hash": h, "A-version": want}
        seen = E.known_keys(events)
        fresh = [ev for ev in E.diff_entities(old, new, sources, at) if ev["key"] not in seen]
        # events first, then the output, then (in recompute) the hash: a crash between any two
        # repeats the step, and the event keys keep a repeated event out of the log
        with open(events, "a") as f:
            for ev in fresh:
                f.write(json.dumps(ev, sort_keys=True, ensure_ascii=False) + "\n")
        changed = [b for b in beliefs
                   if old.get(b["benefit"], {}).get("state") != new[b["benefit"]]["state"]]
        deduced = 0
        if changed:
            recs, progs = R.load(d), programs()
            for b in changed:
                r = R.append_deduced({
                    "type": "r1 belief", "benefit": b["benefit"], "belief": b["belief"],
                    "derivation": {"moved-by": _ids(b.get("moved-by", []), recs),
                                   "no-channel": _ids(b.get("no-channel", []), recs),
                                   "A-version": want, "log-hash": h, "programs": progs,
                                   "rule": "futon2.aif.r1-belief via scripts/r1_from_log.bb"}},
                    d, now=at)
                deduced += r["status"] == "appended"
        E.write_atomic(out, {"log-hash": h, "A-version": want, "computed-at": at,
                             "beliefs": beliefs})
        summary.update(changed=True, events=len(fresh), deduced=deduced, benefits=len(beliefs), hash=h[:12])

    R.recompute(d, fn)
    return summary


if __name__ == "__main__":
    s = step()
    print("r1 from log: unchanged" if not s["changed"] else
          f"r1 from log: {s['benefits']} benefits, {s['events']} new events, log {s['hash']}")
