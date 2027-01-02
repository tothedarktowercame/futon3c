#!/usr/bin/env python3
"""Tests for pilot_heldout.py. Run: python3 pilot_heldout_test.py"""

import json
import math
import os
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pilot_reduction as pr
import pilot_heldout as ph


def mk_row(family, outcome, at="2026-12-30T00:00:00Z", joe=None):
    judged = [{"channel": "agent-line", "outcome": outcome}]
    if joe is not None:
        judged.append({"channel": "next-turn", "intents": joe})
    return {"occasion": {"session": "s", "turn": "t-%s-%s" % (family, at),
                         "at": at},
            "family": family, "rated": family + "/p",
            "judged": judged}


# Fixture, channel "agent", starting count 1, space = the 4 outcomes.
# Train: A has applied+adapted, B has rejected. Held-out: A applied,
# B obvious, C (no train rows) adapted.
TRAIN = [mk_row("A", "applied", at="2026-12-20T00:00:00Z"),
         mk_row("A", "adapted", at="2026-12-20T01:00:00Z"),
         mk_row("B", "rejected", at="2026-12-20T02:00:00Z")]
HELD = [mk_row("A", "applied"), mk_row("B", "obvious"),
        mk_row("C", "adapted")]
SPACE = pr.outcome_space("agent")

# Hand arithmetic (starting count 1, prior [1,1,1,1]):
#   frozen A: counts [1,1,0,0] -> post [2,2,1,1], mean applied = 2/6
#   frozen B: counts [0,0,1,0] -> post [1,1,2,1], mean obvious = 1/5
#   frozen C: no train rows      -> prior mean adapted = 1/4
#   popularity: pooled [1,1,1,0] -> post [2,2,2,1]:
#     applied 2/7, obvious 1/7, adapted 2/7
#   reduced with (b) pair A-B accepted: pooled [1,1,1,0] + prior
#     -> [2,2,2,1]/7 shared by A and B; C untouched.
EXP_FROZEN = [math.log(2 / 6), math.log(1 / 5), math.log(1 / 4)]
EXP_POP = [math.log(2 / 7), math.log(1 / 7), math.log(2 / 7)]
EXP_REDUCED_B = [math.log(2 / 7), math.log(1 / 7), math.log(1 / 4)]


def close(a, b, tol=5e-5):
    return abs(a - b) <= tol


def test_hand_arithmetic():
    counts = ph.train_family_counts(TRAIN, "agent")
    fz = ph.frozen_means(counts, SPACE, 1)
    pop = ph.popularity_mean(counts, SPACE, 1)
    acc_none = {"a": set(), "b": []}
    means, _ = ph.posterior_means(counts, SPACE, 1, acc_none)
    scored = ph.score(HELD, "agent", fz, means, pop, SPACE, 1)
    assert len(scored) == 3
    for i, r in enumerate(scored):
        assert close(r["frozen"], EXP_FROZEN[i]), ("frozen", i, r)
        assert close(r["reduced"], EXP_FROZEN[i]), \
            "no reductions accepted: reduced must equal frozen"
        assert close(r["popularity"], EXP_POP[i]), ("popularity", i, r)
    mean_frozen = sum(EXP_FROZEN) / 3
    got = sum(r["frozen"] for r in scored) / 3
    assert close(got, mean_frozen)
    print("ok  hand arithmetic: frozen/reduced(=frozen)/popularity match "
          "to 4 decimals (mean frozen %.4f)" % mean_frozen)


def test_b_pair_pools():
    counts = ph.train_family_counts(TRAIN, "agent")
    fz = ph.frozen_means(counts, SPACE, 1)
    pop = ph.popularity_mean(counts, SPACE, 1)
    acc_b = {"a": set(), "b": [("A", "B")]}
    means, notes = ph.posterior_means(counts, SPACE, 1, acc_b)
    scored = ph.score(HELD, "agent", fz, means, pop, SPACE, 1)
    for i, r in enumerate(scored):
        assert close(r["reduced"], EXP_REDUCED_B[i]), ("b pooled", i, r)
        assert close(r["frozen"], EXP_FROZEN[i]), \
            ("frozen must stay unpooled when (b) is accepted", i, r)
    assert notes["components"] == [["A", "B"]]
    # an unaccepted pair does not pool
    means2, notes2 = ph.posterior_means(counts, SPACE, 1,
                                        {"a": set(), "b": []})
    scored2 = ph.score(HELD, "agent", fz, means2, pop, SPACE, 1)
    for i, r in enumerate(scored2):
        assert close(r["reduced"], EXP_FROZEN[i])
    assert notes2["components"] == []
    print("ok  accepted (b) pair pools counts; unaccepted pair does not")


def test_late_rows_dropped():
    rows = [mk_row("A", "applied", at="2026-12-20T00:00:00Z"),   # train
            mk_row("A", "applied", at="2026-12-30T00:00:00Z"),   # held-out
            mk_row("B", "obvious", at="2027-01-02T00:00:00Z"),   # late
            mk_row("B", "obvious", at="2027-01-03T09:00:00Z")]   # late
    with tempfile.NamedTemporaryFile("w", suffix=".jsonl",
                                     delete=False) as fh:
        for r in rows:
            fh.write(json.dumps(r) + "\n")
        path = fh.name
    try:
        held, dropped = ph.heldout_rows(path)
    finally:
        os.unlink(path)
    assert len(held) == 1 and dropped == 2, (len(held), dropped)
    assert all(r["occasion"]["at"] < ph.LATE_CUT for r in held)
    print("ok  rows dated 2027-01-02+ dropped at the door and counted "
          "(1 held-out, 2 dropped)")


def test_bootstrap_deterministic():
    scored = [{"frozen": -1.0, "reduced": -0.9, "popularity": -1.2},
              {"frozen": -2.0, "reduced": -1.1, "popularity": -0.8},
              {"frozen": -1.5, "reduced": -1.4, "popularity": -1.6},
              {"frozen": -0.7, "reduced": -0.8, "popularity": -1.9}]
    b1 = ph.bootstrap(scored, n=2000, seed=20270102)
    b2 = ph.bootstrap(scored, n=2000, seed=20270102)
    assert b1 == b2, "same seed must give the same interval twice"
    for name, b in b1.items():
        assert b["ci95"][0] <= b["mean"] <= b["ci95"][1], name
    print("ok  bootstrap with fixed seed reproduces its interval")


def main():
    test_hand_arithmetic()
    test_b_pair_pools()
    test_late_rows_dropped()
    test_bootstrap_deterministic()
    print("\nall tests passed")


if __name__ == "__main__":
    main()
