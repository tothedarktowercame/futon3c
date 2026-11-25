#!/usr/bin/env python3
"""Copy benefits-v1/evidence.json's claim records into Cascade Live's record log (claude-5, 2026-11-25).

Each claim (benefit, doc, date, reader, quote, names) becomes one verified record: "document D
states something about benefit B". It is verified in the log's sense because a script can re-read
the sha-pinned copy and find the quote. Which benefit the quote is about is the reader's choice,
so it goes in roles.about (relevant to), not in an A row: these records move no R1 until A has a
row for "source states benefit". The names and the licensing verdict stay with the licensing
test (benefit_licensing.py); evidence.json is left in place, since that test still reads it.

`at` is the date the copy was taken (evidence.json: the documents' own dates are not recorded).
Idempotent: a second run appends nothing (ids are content hashes).

  python3 scripts/migrate_benefit_claims.py [--dir D] [--evidence F]
"""
import argparse, hashlib, json, os, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cascade_records as R

EVIDENCE = os.path.expanduser("~/storage/cascade-live/benefits-v1/evidence.json")
TYPE = "source states benefit"
TYPE_DECL = {"subject-kind": "source", "verb": "states", "object-kind": "benefit",
             "channel": "source",
             "where": "sha-pinned document copies listed in benefits-v1/evidence.json documents"}


def sha(path):
    with open(path, "rb") as f:
        return hashlib.sha256(f.read()).hexdigest()


def claims_to_records(ev, ev_path):
    docs, ev_sha = ev["documents"], sha(ev_path)
    out = []
    for c in ev["records"]:
        if c.get("kind") != "claim":
            continue
        doc = docs[c["doc"]]
        out.append({
            "at": c["date"], "type": TYPE, "modality": "verified",
            "sentence": {"subject": f"source:doc/{c['doc']}", "verb": "states",
                         "object": f"benefit:{c['benefit']}"},
            "roles": {"about": [f"benefit:{c['benefit']}"]},
            "evidence": {"pin": f"{doc['path']}@sha256:{doc['sha256'][:16]}",
                         "quote": c["quote"], "names": c["names"], "reader": c["reader"],
                         "audience": doc.get("audience"),
                         "from": f"benefits-v1/evidence.json@sha256:{ev_sha[:16]}"},
            "note": "at = date the copy was taken; the document's own date is not recorded"})
    return out


def declare_type(d):
    p = os.path.join(d, "types.json")
    types = R._jload(p) if os.path.exists(p) else {}
    if TYPE in types and types[TYPE] != TYPE_DECL:
        raise R.Refused(f"{TYPE!r} is declared differently in {p}")
    if TYPE not in types:
        types[TYPE] = TYPE_DECL
        with open(p, "w") as f:
            json.dump(types, f, indent=1, ensure_ascii=False)


def migrate(d=R.DIR, evidence=EVIDENCE, writer="claude-5"):
    declare_type(d)
    recs = claims_to_records(R._jload(evidence), evidence)
    return [R.append(r, writer, d) for r in recs]


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--dir", default=R.DIR)
    ap.add_argument("--evidence", default=EVIDENCE)
    a = ap.parse_args()
    res = migrate(a.dir, a.evidence)
    n = sum(r["status"] == "appended" for r in res)
    print(f"benefit claims: {len(res)} claims, {n} appended, {len(res) - n} already in the log")
    if n and os.path.realpath(a.dir) == os.path.realpath(R.DIR):
        import r1_log_recompute
        print(r1_log_recompute.step())
