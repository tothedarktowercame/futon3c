#!/usr/bin/env python3
"""Tests for pilot_reduction.py: the constructed cases of
EVIDENCE-COMPARISON.md section 5 (the test of record), the held-out
exclusion, and the reduced-posterior guard.

Run: python3 pilot_reduction_test.py
"""

import json
import os
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pilot_reduction as pr

FAILED = []


def check(label, got, want, tol=0.005):
    ok = got is not None and abs(got - want) <= tol
    print("%s constructed %-28s want %8.2f got %s  %s"
          % ("ok " if ok else "FAIL", label, want,
             "%.4f" % got if got is not None else None,
             "" if ok else "<-- MISMATCH"))
    if not ok:
        FAILED.append(label)


def constructed_cases():
    a = [1.0, 1.0, 1.0, 1.0]
    # (a) uninformative, K=500 at one quarter each
    reduced = [125.0, 125.0, 125.0, 125.0]
    post = [11.0, 11.0, 11.0, 11.0]           # 40 ratings, 10 of each
    check("(a) fires, 10 of each", pr.deltaF(post, reduced, a), -3.76)
    post2 = [1.0, 1.0, 41.0, 1.0]             # 40 all "rejected"
    check("(a) not, 40 rejected", pr.deltaF(post2, reduced, a), 41.88)
    # (b) received alike
    n = [20, 20, 16, 4]                        # 60 each, identical
    check("(b) fires, 60 a side", pr.separate_vs_shared(a, n, n), -3.76)
    check("(b) not, opposed", pr.separate_vs_shared(a, [30, 0, 0, 0],
                                                    [0, 0, 30, 0]), 32.69)
    n30 = [10, 10, 8, 2]                       # 30 each, identical
    check("(b) not, 30 a side", pr.separate_vs_shared(a, n30, n30), -2.82)
    # (c) redirected-to: two 2-outcome columns, a = [1, 1]
    a2 = [1.0, 1.0]
    check("(c) fires, 12 of 12", pr.separate_vs_shared(a2, [12, 0],
                                                       [3, 197]), 35.35)
    check("(c) not, 1 of 8", pr.separate_vs_shared(a2, [1, 7], [3, 197]),
          -0.18)
    check("(c) 1 of 1 passes formula", pr.separate_vs_shared(a2, [1, 0],
                                                             [3, 197]), 3.23)
    check("(c) 2 of 2 passes formula", pr.separate_vs_shared(a2, [2, 0],
                                                             [3, 197]), 6.53)


def min_pair_seen_exclusion():
    """The 1-of-1 and 2-of-2 cases pass the formula but must be excluded
    by MIN_PAIR_SEEN: test_redirects puts them in the rare table."""
    rows = []
    # build a tiny ratings table: p rejected once, q applied once, plus
    # background so 'otherwise' column is nonempty
    def row(turn, outcome, rated):
        return {"occasion": {"session": "s", "turn": turn,
                             "at": "2026-12-20T00:00:0%sZ" % turn},
                "family": rated.split("/")[0], "rated": rated,
                "judged": [{"channel": "agent-line", "outcome": outcome}]}
    rows.append(row("1", "rejected", "f/p"))
    rows.append(row("2", "applied", "f/q"))
    for i in range(3, 203):
        rows.append(row(str(i), "obvious", "f/r%d" % i))
    pairs = [{"session": "s", "from_turn": "1", "to_turn": "2",
              "p": "f/p", "q": "f/q", "p_family": "f", "q_family": "f"}]
    tested, rare = pr.test_redirects(pairs, rows, "pattern", "agent", 1.0)
    assert tested == [], "seen-once pair must not be tested"
    assert len(rare) == 1 and rare[0]["seen"] == 1
    assert rare[0]["accepted"] is True, \
        "the formula passes; only MIN_PAIR_SEEN keeps it out"
    print("ok  constructed 1-of-1 pair excluded by MIN_PAIR_SEEN "
          "(formula dF %.4f > 3, in rare table)" % rare[0]["deltaF"])


def heldout_never_read():
    """train_rows drops held-out rows before any counting, and says how
    many it dropped."""
    rows = [
        {"occasion": {"at": "2026-12-28T23:59:59Z"}, "family": "f",
         "rated": "f/p", "judged": []},
        {"occasion": {"at": "2026-12-29T00:00:00Z"}, "family": "f",
         "rated": "f/p", "judged": []},
        {"occasion": {"at": "2027-01-01T12:00:00Z"}, "family": "f",
         "rated": "f/p", "judged": []},
    ]
    with tempfile.NamedTemporaryFile("w", suffix=".jsonl",
                                     delete=False) as fh:
        for r in rows:
            fh.write(json.dumps(r) + "\n")
        path = fh.name
    try:
        train, dropped = pr.train_rows(path)
    finally:
        os.unlink(path)
    assert len(train) == 1 and dropped == 2, (len(train), dropped)
    assert train[0]["occasion"]["at"] < pr.CUT
    print("ok  held-out rows dropped at the door (1 train, 2 dropped)")


def reduced_posterior_guard():
    """A non-positive reduced posterior entry is 'not tested', not a
    number."""
    post = [1.0, 5.0]
    prior = [1.0, 1.0]
    reduced = [0.5, 3.0]   # rp entry 1 = 1 + 0.5 - 1 = 0.5 > 0: tested
    assert pr.deltaF(post, reduced, prior) is not None
    reduced_bad = [0.0, 3.0]  # rp entry 1 = 0: not positive
    assert pr.deltaF(post, reduced_bad, prior) is None
    reduced_neg = [-1.0, 3.0]
    assert pr.deltaF(post, reduced_neg, prior) is None
    # and through test_uninformative: a family whose others are empty in
    # an outcome gives reduced entry 0 only if pooled is empty; force via
    # direct call shape instead
    print("ok  non-positive reduced posterior reported as not tested")


def joe_classes():
    row = {"judged": [{"channel": "agent-line", "outcome": "applied"}]}
    assert pr.joe_class(row) is None
    row["judged"].append({"channel": "next-turn", "intents": ["approve"]})
    assert pr.joe_class(row) == "approve"
    row["judged"][1] = {"channel": "next-turn",
                        "intents": ["approve", "redirect"]}
    assert pr.joe_class(row) == "problem"
    row["judged"][1] = {"channel": "next-turn", "intents": ["qualify"]}
    assert pr.joe_class(row) == "other"
    print("ok  joe classes: approve / problem / other / no-reading")


def main():
    constructed_cases()
    min_pair_seen_exclusion()
    heldout_never_read()
    reduced_posterior_guard()
    joe_classes()
    if FAILED:
        print("\n%d constructed case(s) FAILED: %s" % (len(FAILED), FAILED))
        sys.exit(1)
    print("\nall tests passed")


if __name__ == "__main__":
    main()
