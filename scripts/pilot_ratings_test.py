#!/usr/bin/env python3
"""Fixture-tree tests for pilot_ratings.py. Run: python3 pilot_ratings_test.py"""

import json
import os
import shutil
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pilot_ratings as pr


def turn(turn_id, session, created_at, origin="operator", author=None,
         agent="agent-1", candidates=None, used=None, outcome=None,
         choice_pattern=None, pu_at=None, reply_to=None, extra=None):
    d = {
        "turn_id": turn_id,
        "session_id": session,
        "created_at": created_at,
        "origin": origin,
        "agent_id": agent,
        "pattern_choice": {
            "at": created_at,
            "candidate_ids": candidates or [],
            "pattern": choice_pattern,
        },
        "pattern_use": {
            "pattern": used,
            "at": pu_at or created_at,
            "outcome": outcome,
            "text": "reason for " + turn_id,
        },
        "pattern_maintenance": {"shown-sha256": "abc123"},
    }
    if author is not None:
        d["author"] = author
    if reply_to is not None:
        d["reply_to"] = reply_to
    if extra:
        d.update(extra)
    return d


def analysis(intents):
    return {"version": 2, "sentences": [
        {"id": "s1", "fragments": [{"intent": i, "text": "x"} for i in intents]}]}


def write(store, name, obj):
    with open(os.path.join(store, name), "w") as fh:
        json.dump(obj, fh)


def build_fixture(root):
    store = os.path.join(root, "store")
    os.makedirs(store)
    S1, S2 = "session-one", "session-two"
    # session one: rated turn, then next operator turn with an analysis
    write(store, "turn-a1.json", turn(
        "t1", S1, "2026-12-20T10:00:00Z",
        candidates=["fam-a/p-one", "fam-b/p-two"], used="fam-a/p-one",
        outcome="rejected", choice_pattern="fam-a/p-one",
        extra={"pattern_use": {
            "pattern": "fam-a/p-one", "at": "2026-12-20T10:00:01Z",
            "outcome": "rejected", "text": "not this one",
            "rejection_kind": "text"}}))
    write(store, "turn-a2.json", turn(
        "t2", S1, "2026-12-20T11:00:00Z",
        candidates=["fam-b/p-two"], used="fam-b/p-two",
        outcome="applied", choice_pattern="fam-b/p-two",
        reply_to={"replies": [{"mark": "🈭", "paragraph": "the second para"}],
                  "declared_intents": [{"index": 0, "mark": "🈯"}]}))
    write(store, "turn-a2.json.analysis.json", analysis(["approve", "qualify"]))
    # a proof-* author with a full rating: skipped
    write(store, "turn-b1.json", turn(
        "t3", S1, "2026-12-20T12:00:00Z", author="proof-run-7",
        candidates=["fam-a/p-one"], used="fam-a/p-one", outcome="applied"))
    # a non-operator record with a full rating: skipped
    write(store, "turn-b2.json", turn(
        "t4", S1, "2026-12-20T13:00:00Z", origin="agent",
        candidates=["fam-a/p-one"], used="fam-a/p-one", outcome="applied"))
    # a line naming a non-candidate: skipped
    write(store, "turn-b3.json", turn(
        "t5", S1, "2026-12-20T14:00:00Z",
        candidates=["fam-a/p-one"], used="fam-c/p-nine", outcome="applied"))
    # heldout side of the cut; last operator turn in session, no next turn
    write(store, "turn-c1.json", turn(
        "t6", S1, "2026-12-30T10:00:00Z",
        candidates=["fam-a/p-one"], used="fam-a/p-one",
        outcome="adapted", pu_at="2026-12-30T10:00:05Z"))
    # session two: a rejected->applied adjacency here must NOT pair with
    # session one's turns
    write(store, "turn-d1.json", turn(
        "t7", S2, "2026-12-21T10:00:00Z",
        candidates=["fam-c/p-three"], used="fam-c/p-three",
        outcome="applied"))
    # a rated turn whose next turn has no analysis: no next-turn entry
    write(store, "turn-d2.json", turn(
        "t8", S2, "2026-12-21T11:00:00Z",
        candidates=["fam-b/p-two"], used="fam-b/p-two", outcome="rejected"))
    # non-map file: skipped without error
    write(store, "turn-e1.json", ["not", "a", "map"])
    return store


def main():
    root = tempfile.mkdtemp(prefix="pilot-ratings-test-")
    try:
        store = build_fixture(root)
        records = pr.load_records(store)
        rows = pr.build_rows(records)
        pairs = pr.redirect_pairs(records)
        by_turn = {r["occasion"]["turn"]: r for r in rows}

        assert len(rows) == 5, "expected 5 rows, got %d" % len(rows)
        assert set(by_turn) == {"t1", "t2", "t6", "t7", "t8"}

        # proof-* author, non-operator, non-candidate and non-map skipped
        assert "t3" not in by_turn, "proof-* author not skipped"
        assert "t4" not in by_turn, "non-operator not skipped"
        assert "t5" not in by_turn, "non-candidate line not skipped"

        # split at the cut
        assert by_turn["t1"]["split"] == "train"
        assert by_turn["t6"]["split"] == "heldout"

        # judged: agent-line always, next-turn only with an analysis
        j1 = by_turn["t1"]["judged"]
        assert j1[0] == {"judge": "agent-1", "channel": "agent-line",
                         "outcome": "rejected", "reason": "not this one",
                         "rejection_kind": "text"}, j1
        assert len(j1) == 2 and j1[1]["judge"] == "joe"
        assert j1[1]["intents"] == ["approve", "qualify"]
        assert j1[1]["pointers"] == ["🈭: the second para", "🈯"]
        assert len(by_turn["t6"]["judged"]) == 1, "last turn: no next-turn"
        assert len(by_turn["t7"]["judged"]) == 1, \
            "next turn without analysis: no next-turn entry"

        # one redirect pair inside session one (t1 rejected, t2 applied).
        # t8 (session two, rejected) is followed globally by t6 (session
        # one, adapted, q != p): that pair appears only if the session
        # check is missing.
        assert len(pairs) == 1, pairs
        p = pairs[0]
        assert p["session"] == "session-one"
        assert p["from_turn"] == "t1" and p["to_turn"] == "t2"
        assert p["p"] == "fam-a/p-one" and p["q"] == "fam-b/p-two"
        assert p["p_family"] == "fam-a" and p["q_family"] == "fam-b"
        assert p["reason_p"] == "not this one"

        # row fields
        r1 = by_turn["t1"]
        assert r1["offered"] == ["fam-a/p-one", "fam-b/p-two"]
        assert r1["used"] == "fam-a/p-one"
        assert r1["rated"] == "fam-a/p-one"
        assert r1["family"] == "fam-a"
        assert r1["text_sha256"] == "abc123"
        assert r1["source"] == "live"
        assert r1["occasion"] == {"session": "session-one", "turn": "t1",
                                  "record": "turn-a1",
                                  "at": "2026-12-20T10:00:01Z"}
        print("ok: all fixture assertions passed")
    finally:
        shutil.rmtree(root, ignore_errors=True)


if __name__ == "__main__":
    main()
