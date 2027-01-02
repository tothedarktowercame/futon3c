#!/usr/bin/env python3
"""Build the structure-learning pilot ratings table from the live turn store.

M-winged-serpent, job P1. Read-only on the store: reads
~/.emacs-graph/session-turn-analysis/turn-*.json (excluding *.analysis.json
and *.candidates.json) and writes ratings.jsonl, redirect-pairs.jsonl and
summary.json under ~/storage/claude-1/pilot/. Stdlib only.

A rating is an operator record (origin "operator"; authors starting with
"proof-" are matrix proof runs and are skipped) whose pattern_choice offered
candidate ids, whose pattern_use names one of those candidates, and whose
pattern_use.outcome is non-null.
"""

import glob
import json
import os
import sys
from collections import Counter, defaultdict

STORE = os.path.expanduser("~/.emacs-graph/session-turn-analysis")
OUT_DIR = os.path.expanduser("~/storage/claude-1/pilot")
SPLIT_CUT = "2026-12-29T00:00:00Z"


def record_files(store):
    return sorted(
        f
        for f in glob.glob(os.path.join(store, "turn-*.json"))
        if not f.endswith((".analysis.json", ".candidates.json"))
    )


def load_records(store):
    """All turn records as (filename, dict), skipping non-map files."""
    out = []
    for f in record_files(store):
        try:
            with open(f, encoding="utf-8") as fh:
                d = json.load(fh)
        except (OSError, ValueError):
            continue
        if isinstance(d, dict):
            # turn_id is not unique across records; the file name is.
            d["_record_id"] = os.path.basename(f)[:-len(".json")]
            out.append((f, d))
    return out


def is_operator(d):
    author = d.get("author")
    if isinstance(author, str) and author.startswith("proof-"):
        return False
    return d.get("origin") == "operator"


def rating_of(d):
    """The rating triple, or None if this record carries no rating."""
    pc = d.get("pattern_choice") or {}
    pu = d.get("pattern_use") or {}
    candidates = pc.get("candidate_ids") or []
    if not candidates:
        return None
    used = pu.get("pattern")
    if used not in candidates:
        return None
    if pu.get("outcome") is None:
        return None
    at = pu.get("at") or pc.get("at")
    return {"candidates": list(candidates), "used": used,
            "outcome": pu["outcome"], "at": at, "pu": pu, "pc": pc}


def family(pattern):
    return pattern.split("/", 1)[0] if isinstance(pattern, str) else None


def analysis_for(fname):
    af = fname + ".analysis.json"
    if not os.path.exists(af):
        return None
    try:
        with open(af, encoding="utf-8") as fh:
            a = json.load(fh)
    except (OSError, ValueError):
        return None
    return a if isinstance(a, dict) else None


def analysis_intents(a):
    intents = []
    for sent in a.get("sentences") or []:
        for frag in sent.get("fragments") or []:
            intent = frag.get("intent")
            if intent is not None:
                intents.append(intent)
    return intents


def reply_pointers(d):
    """"<mark>: <paragraph>" pointers from a turn's reply_to, if any."""
    rt = d.get("reply_to")
    if not isinstance(rt, dict):
        return []
    out = []
    for r in rt.get("replies") or []:
        if isinstance(r, dict) and r.get("paragraph") is not None:
            out.append("%s: %s" % (r.get("mark"), r["paragraph"]))
    for r in rt.get("declared_intents") or []:
        if isinstance(r, dict) and r.get("mark") is not None:
            out.append(str(r["mark"]))
    return out


def build_rows(records):
    """One row per rated operator turn, with judged entries."""
    by_session = defaultdict(list)
    for fname, d in records:
        if is_operator(d):
            by_session[d.get("session_id")].append((fname, d))
    rows = []
    for session, turns in by_session.items():
        turns.sort(key=lambda t: t[1].get("created_at") or "")
        for i, (fname, d) in enumerate(turns):
            r = rating_of(d)
            if r is None:
                continue
            judged = [{
                "judge": d.get("agent_id"),
                "channel": "agent-line",
                "outcome": r["outcome"],
                "reason": r["pu"].get("text"),
                "rejection_kind": r["pu"].get("rejection_kind"),
            }]
            # Joe's next-turn reading, when the next operator turn exists
            # and has an analysis. Absent either way is no reading, never
            # a failure.
            if i + 1 < len(turns):
                nf, nd = turns[i + 1]
                a = analysis_for(nf)
                if a is not None:
                    judged.append({
                        "judge": "joe",
                        "channel": "next-turn",
                        "intents": analysis_intents(a),
                        "pointers": reply_pointers(nd),
                    })
            pm = d.get("pattern_maintenance") or {}
            at = r["at"]
            rows.append({
                "occasion": {"session": session,
                             "turn": d.get("turn_id"),
                             "record": d.get("_record_id"),
                             "at": at},
                "offered": r["candidates"],
                "used": r["pc"].get("pattern"),
                "rated": r["used"],
                "judged": judged,
                "family": family(r["used"]),
                "text_sha256": pm.get("shown-sha256"),
                "source": "live",
                "split": "train" if (at or "") < SPLIT_CUT else "heldout",
                "outcome": r["outcome"],  # convenience for pairs/summary
                "rejection_kind": r["pu"].get("rejection_kind"),
                "reason": r["pu"].get("text"),
                "created_at": d.get("created_at"),
            })
    rows.sort(key=lambda x: (x["occasion"]["session"] or "",
                             x["created_at"] or ""))
    return rows


def redirect_pairs(records):
    """Turn k rejected p and the next operator turn k+1 in the same session
    applied or adapted q != p (both turns rated)."""
    by_session = defaultdict(list)
    for fname, d in records:
        if is_operator(d):
            by_session[d.get("session_id")].append(d)
    pairs = []
    for session, turns in by_session.items():
        turns.sort(key=lambda d: d.get("created_at") or "")
        for k in range(len(turns) - 1):
            ra, rb = rating_of(turns[k]), rating_of(turns[k + 1])
            if (ra is not None and rb is not None
                    and ra["outcome"] == "rejected"
                    and rb["outcome"] in ("applied", "adapted")
                    and rb["used"] != ra["used"]):
                pairs.append({
                    "session": session,
                    "from_turn": turns[k].get("turn_id"),
                    "to_turn": turns[k + 1].get("turn_id"),
                    "from_record": turns[k].get("_record_id"),
                    "to_record": turns[k + 1].get("_record_id"),
                    "p": ra["used"],
                    "q": rb["used"],
                    "p_family": family(ra["used"]),
                    "q_family": family(rb["used"]),
                    "reason_p": ra["pu"].get("text"),
                })
    return pairs


def summarise(rows, pairs):
    by_outcome = Counter(r["outcome"] for r in rows)
    by_split = Counter(r["split"] for r in rows)
    by_family = Counter(r["family"] for r in rows)
    by_pattern = Counter(r["rated"] for r in rows)
    pat_pairs = Counter((p["p"], p["q"]) for p in pairs)
    fam_pairs = Counter((p["p_family"], p["q_family"]) for p in pairs)
    return {
        "rows": len(rows),
        "by_outcome": dict(by_outcome),
        "by_split": dict(by_split),
        "families": len(by_family),
        "by_family": dict(by_family.most_common()),
        "patterns": len(by_pattern),
        "patterns_ge5": sum(1 for n in by_pattern.values() if n >= 5),
        "patterns_ge10": sum(1 for n in by_pattern.values() if n >= 10),
        "rows_with_next_turn": sum(
            1 for r in rows
            if any(j["channel"] == "next-turn" for j in r["judged"])),
        "rows_with_pointers": sum(
            1 for r in rows
            if any(j.get("pointers") for j in r["judged"])),
        "rows_with_hash": sum(1 for r in rows if r["text_sha256"]),
        "pairs": len(pairs),
        "pairs_by_pattern": {
            "%s -> %s" % k: n for k, n in pat_pairs.most_common()},
        "pairs_by_family": {
            "%s -> %s" % k: n for k, n in fam_pairs.most_common()},
    }


def strip_private(row):
    """Drop helper fields (outcome/reason/created_at) from output rows."""
    return {k: v for k, v in row.items()
            if k not in ("outcome", "rejection_kind", "reason", "created_at")}


def main(store=STORE, out_dir=OUT_DIR):
    records = load_records(store)
    rows = build_rows(records)
    pairs = redirect_pairs(records)
    summary = summarise(rows, pairs)
    os.makedirs(out_dir, exist_ok=True)
    with open(os.path.join(out_dir, "ratings.jsonl"), "w") as fh:
        for row in rows:
            fh.write(json.dumps(strip_private(row), ensure_ascii=False) + "\n")
    with open(os.path.join(out_dir, "redirect-pairs.jsonl"), "w") as fh:
        for p in pairs:
            fh.write(json.dumps(p, ensure_ascii=False) + "\n")
    with open(os.path.join(out_dir, "summary.json"), "w") as fh:
        json.dump(summary, fh, indent=1, ensure_ascii=False, sort_keys=True)
    print(json.dumps({k: summary[k] for k in
                      ("rows", "by_outcome", "by_split", "families",
                       "patterns", "patterns_ge5", "patterns_ge10",
                       "rows_with_next_turn", "rows_with_pointers",
                       "rows_with_hash", "pairs")}, indent=1, sort_keys=True))


if __name__ == "__main__":
    main(*sys.argv[1:])
