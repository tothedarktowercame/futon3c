"""Planted cases for cascade_records.py (B17 acceptance cases 1-6, claude-14/claude-5 2026-11-25).

Every test builds its own record directory under a temp dir; nothing reads or writes
~/storage. Case 1 checks the partition the log hands to R1 (which records have an A entry)
and, as a cross-check only, recomputes the Lean's 3/34 with exact fractions; the R1
computation itself is futon2.aif.r1-belief's (claude-14's half).
"""
import json, os, sys, tempfile, unittest
from fractions import Fraction as F

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cascade_records as R

HERE = os.path.dirname(os.path.abspath(__file__))
B17 = os.path.join(HERE, "cascade_records_b17.json")


def dump(obj, path):
    with open(path, "w") as f:
        json.dump(obj, f)


def bayes(prior, lik):
    z = sum(prior[k] * lik[k] for k in prior)
    return {k: prior[k] * lik[k] / z for k in prior}


class Base(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = self.tmp.name
        fx = R._jload(B17)
        self.types, self.A, self.records = fx["types"], fx["A"], fx["records"]
        dump(self.types, os.path.join(self.dir, "types.json"))
        os.makedirs(os.path.join(self.dir, "A"))
        dump(self.A, os.path.join(self.dir, "A", self.A["version"] + ".json"))

    def tearDown(self):
        self.tmp.cleanup()

    def append_all(self, recs, writer="claude-5"):
        return [R.append(dict(r), writer, self.dir) for r in recs]

    def rec(self, key):
        return dict(next(r for r in self.records if r["key"] == key))


class Acceptance(Base):
    def test_1_b17_only_o6_moves_r1_and_the_rest_are_listed(self):
        self.append_all(self.records)
        moving, unmoved = R.partition(R.load(self.dir), R.load_A(self.dir), "benefit:B17")
        self.assertEqual([r["key"] for r in moving], ["o6"])
        self.assertEqual(sorted(r["key"] for r in unmoved), ["o1", "o2", "o3", "o4", "o4-agrees", "o5", "o7"])
        # cross-check against R1DeepTemporalB17.noTrace_realised (the computation is r1-belief's)
        row = R.A_row(R.load_A(self.dir), moving[0])
        lik = {k: 1 - F(v) for k, v in row["seen-given-rung"].items()}
        post = bayes({k: F(1, 5) for k in R.RUNGS}, lik)
        self.assertEqual(post["realised"], F(3, 34))
        self.assertEqual(row["origin"], "placeholder")

    def test_2_same_observation_from_two_writers_counts_once(self):
        o6 = self.rec("o6")
        a = R.append(dict(o6), "claude-5", self.dir)
        b = R.append(dict(o6), "wm", self.dir)
        self.assertEqual((a["status"], b["status"]), ("appended", "exists"))
        self.assertEqual(a["id"], b["id"])
        self.assertEqual(len([r for r in R.load(self.dir) if r["key"] == "o6"]), 1)
        self.assertFalse(os.path.exists(os.path.join(self.dir, "wm.jsonl")))  # a no-op leaves no file

    def test_3_order_does_not_change_the_union_or_its_hash(self):
        d2 = tempfile.TemporaryDirectory()
        try:
            for f in ("types.json",):
                dump(self.types, os.path.join(d2.name, f))
            os.makedirs(os.path.join(d2.name, "A"))
            dump(self.A, os.path.join(d2.name, "A", self.A["version"] + ".json"))
            self.append_all(self.records, "claude-5")
            for i, r in enumerate(reversed(self.records)):
                R.append(dict(r), "joe" if i % 2 else "wm", d2.name)
            self.assertEqual(R.log_hash(self.dir), R.log_hash(d2.name))
            self.assertEqual([r["id"] for r in R.load(self.dir)], [r["id"] for r in R.load(d2.name)])
        finally:
            d2.cleanup()

    def test_4_absence_over_a_no_channel_type_is_refused(self):
        o6 = self.rec("o6")
        o6["type"] = "product made-under way"                      # declared channel none
        o6["sentence"] = {"subject": "product:github.com/tothedarktowercame/mathse-xtdb-benchmark",
                          "verb": "made-under", "object": "way:any"}
        with self.assertRaisesRegex(R.Refused, "no-channel"):
            R.append(o6, "claude-5", self.dir)
        o6 = self.rec("o6")
        del o6["absence"]["searched"]
        with self.assertRaisesRegex(R.Refused, "searched"):
            R.append(o6, "claude-5", self.dir)
        o6 = self.rec("o6")
        del o6["absence"]["source"]
        with self.assertRaisesRegex(R.Refused, "source searched"):
            R.append(o6, "claude-5", self.dir)

    def test_5_argued_record_without_reliability_is_refused(self):
        o4b = self.rec("o4-agrees")
        self.assertEqual(o4b["modality"], "argued")
        del o4b["reliability"]
        with self.assertRaisesRegex(R.Refused, "reliability"):
            R.append(o4b, "claude-5", self.dir)
        o4b = self.rec("o4-agrees")
        o4b["reliability"] = {"value": 0.8}
        with self.assertRaisesRegex(R.Refused, "origin"):
            R.append(o4b, "claude-5", self.dir)

    def test_6_bpw_returns_the_benchmark_and_way_not_recorded(self):
        self.append_all(self.records)
        out = R.bpw(R.load(self.dir), self.types, R.load_A(self.dir), "benefit:B17")
        bench = "product:github.com/tothedarktowercame/mathse-xtdb-benchmark"
        self.assertEqual([p["product"] for p in out["products"]], [bench])
        o6 = next(r["id"] for r in R.load(self.dir) if r["key"] == "o6")
        self.assertEqual(out["products"][0]["via"], [o6])
        self.assertEqual(out["products"][0]["ways"], [])
        self.assertEqual(out["products"][0]["way-verdict"], "not recorded (no-channel)")
        self.assertEqual(out["A"], "A-v1")

    def test_6b_a_context_only_product_is_never_returned_as_a_product(self):
        # planted: the sidecar is linked to B17 only through roles.about (o2, o3, o4-agrees)
        self.append_all(self.records)
        recs = R.load(self.dir)
        out = R.bpw(recs, self.types, R.load_A(self.dir), "benefit:B17")
        side = "product:futon1b@ea696ce..706f16d"
        self.assertNotIn(side, [p["product"] for p in out["products"]])
        ids = {r["key"]: r["id"] for r in recs}
        self.assertEqual([c["product"] for c in out["context"]], [side])
        self.assertEqual(sorted(out["context"][0]["via"]),
                         sorted([ids["o2"], ids["o3"], ids["o4-agrees"]]))
        # an explicit delivers sentence promotes it, and only for the benefit it names
        types = dict(self.types, **{"product delivers benefit": {
            "subject-kind": "product", "verb": "delivers", "object-kind": "benefit",
            "channel": "none", "channel-to-build": "planted"}})
        d = {"key": "d", "at": "2026-07-20", "type": "product delivers benefit", "modality": "argued",
             "reliability": {"value": 0.5, "origin": "placeholder"},
             "sentence": {"subject": side, "verb": "delivers", "object": "benefit:B99"},
             "evidence": {"pin": "planted"}}
        R.append(d, "claude-5", self.dir, types)
        out = R.bpw(R.load(self.dir), types, R.load_A(self.dir), "benefit:B17")
        self.assertNotIn(side, [p["product"] for p in out["products"]])
        R.append(dict(d, sentence=dict(d["sentence"], object="benefit:B17")), "claude-5", self.dir, types)
        out = R.bpw(R.load(self.dir), types, R.load_A(self.dir), "benefit:B17")
        self.assertIn(side, [p["product"] for p in out["products"]])
        self.assertEqual(out["context"], [])

    def test_6c_a_record_about_another_benefit_does_not_move_this_one(self):
        # planted: an o6-like absence about B99 only, under B17's row and under a B99 row
        o6 = self.rec("o6")
        o6["roles"] = dict(o6["roles"], about=["benefit:B99"])
        R.append(o6, "claude-5", self.dir)
        A = {"version": "A-x", "rows": [self.A["rows"][0],
                                        dict(self.A["rows"][0], benefit="benefit:B99")]}
        recs = [r for r in R.load(self.dir)]
        self.assertEqual(R.bpw(recs, self.types, A, "benefit:B17")["products"], [])
        self.assertEqual(R.partition(recs, A, "benefit:B17"), ([], []))
        self.assertEqual(len(R.bpw(recs, self.types, A, "benefit:B99")["products"]), 1)
        self.assertEqual(len(R.partition(recs, A, "benefit:B99")[0]), 1)
        # a record about both benefits, with a row for B99 only, moves B99 and not B17
        both = self.rec("o6")
        both["roles"] = dict(both["roles"], about=["benefit:B17", "benefit:B99"])
        both["note"] = "about both"
        R.append(both, "claude-5", self.dir)
        A99 = {"version": "A-y", "rows": [dict(self.A["rows"][0], benefit="benefit:B99")]}
        recs = R.load(self.dir)
        self.assertEqual(R.bpw(recs, self.types, A99, "benefit:B17")["products"], [])
        self.assertEqual(R.partition(recs, A99, "benefit:B17")[0], [])

    def test_6d_an_A_row_without_a_benefit_is_refused(self):
        row = dict(self.A["rows"][0])
        del row["benefit"]
        dump({"version": "A-v2", "rows": [row]}, os.path.join(self.dir, "A", "A-v2.json"))
        with self.assertRaisesRegex(R.Refused, "without a benefit"):
            R.load_A(self.dir)


class ClaimsNotBeliefs(Base):
    """claude-14 after R. S. Cox (2026-11-25): R1's output is a deduced claim, kept out of
    what R1 reads; writers cannot append anything belief-shaped."""

    def deduced_about_b17(self):
        # a deduced record dressed as o6 would be: o6's type and about, with a belief
        o6 = self.rec("o6")
        return R.append_deduced({"benefit": "benefit:B17", "type": o6["type"],
                                 "sentence": o6["sentence"], "roles": o6["roles"],
                                 "polarity": "absent", "at": o6["at"],
                                 "belief": {"realised": "1/2", "none": "1/2"},
                                 "derivation": {"moved-by": [], "no-channel": [], "A-version": "A-v1",
                                                "log-hash": "x", "programs": {}}}, self.dir)

    def test_a_deduced_record_about_b17_moves_nothing(self):
        self.append_all([r for r in self.records if r["key"] != "o6"])
        h = R.log_hash(self.dir)
        self.assertEqual(self.deduced_about_b17()["status"], "appended")
        A = R.load_A(self.dir)
        self.assertEqual(R.log_hash(self.dir), h)              # not in the hash: no recompute
        self.assertNotIn("deduced", {r["source"] for r in R.load(self.dir)})
        everything = R.load(self.dir) + R.load_deduced(self.dir)  # even if handed to them
        moves, rest = R.partition(everything, A, "benefit:B17")
        self.assertEqual(moves, [])
        self.assertNotIn("deduced", {r.get("kind") for r in rest})   # not even as no-channel
        self.assertFalse(any(R.bears_on(r, A, "benefit:B17") for r in R.load_deduced(self.dir)))
        self.assertEqual(R.bpw(everything, self.types, A, "benefit:B17")["products"], [])
        self.assertEqual(len(R.load_deduced(self.dir)), 1)
        self.assertEqual(self.deduced_about_b17()["status"], "exists")

    def test_cli_list_the_union_r1_reads_has_no_deduced_record(self):
        import contextlib, io
        self.deduced_about_b17()
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            R.main(["list", "--dir", self.dir])
        self.assertEqual(buf.getvalue(), "")

    def refused(self, rec, writer="claude-5", why="belief-shaped"):
        with self.assertRaisesRegex(R.Refused, why):
            R.append(rec, writer, self.dir)
        self.assertFalse(os.path.exists(os.path.join(self.dir, writer + ".jsonl")))

    def test_belief_shapes_are_refused(self):
        o6 = self.rec("o6")
        dist = {"none": "9/34", "available": "9/34", "used": "7/34", "witnessed": "3/17",
                "realised": "3/34"}
        self.refused(dict(o6, evidence=dict(o6["evidence"], r1=dist)), why="rung distribution")
        self.refused(dict(o6, evidence=dict(o6["evidence"], r1={"used": 0.5, "realised": 0.5})),
                     why="rung distribution")
        self.refused(dict(o6, belief="REALISED"), why="'belief' key")
        self.refused(dict(o6, evidence=dict(o6["evidence"], posterior=[0.1, 0.9])), why="'posterior' key")
        self.refused(dict(o6, roles=dict(o6["roles"], extra=[{"prior": 0.2}])), why="'prior' key")
        for m in ("deduced", "computed", "believed"):
            self.refused(dict(o6, modality=m), why=f"modality '{m}'")
        self.refused(dict(o6, kind="deduced"), why="kind field")
        self.refused(dict(o6, kind="observed"), why="kind field")
        self.refused(self.rec("o6"), writer="deduced", why="'deduced' is R1's")
        # review of 7f2ca57ad: these were appended before the closed field list
        self.refused(dict(o6, evidence=dict(o6["evidence"], r1={"realised": 1})),
                     why="rung distribution")
        self.refused(dict(o6, evidence=dict(o6["evidence"], r1={"REALISED": 0.9, "USED": 0.1})),
                     why="rung distribution")
        self.refused(dict(o6, evidence=dict(o6["evidence"], Belief="REALISED")), why="'Belief' key")
        self.refused(dict(o6, credence=0.8), why="unknown field")
        self.refused(dict(o6, estimate={"realised": 0.9, "used": 0.1, "note": "m"}),
                     why="unknown field")
        # a retraction is no way round it
        self.refused({"retracts": "abc", "belief": {"none": 1, "realised": 0}}, why="'belief' key")
        # and the B17 records themselves are claims
        self.assertEqual([R.belief_shaped(r) for r in self.records], [None] * len(self.records))


class Format(Base):
    def test_unknown_type_or_prefix_is_refused(self):
        r = self.rec("o1")
        r["type"] = "agent:x frobs item:y"
        with self.assertRaisesRegex(R.Refused, "type"):
            R.append(r, "claude-5", self.dir)
        r = self.rec("o1")
        r["roles"] = {"about": ["bnf:B17"]}
        with self.assertRaisesRegex(R.Refused, "prefix"):
            R.append(r, "claude-5", self.dir)

    def test_sentence_must_match_its_type(self):
        r = self.rec("o1")
        r["sentence"] = dict(r["sentence"], verb="closes")
        with self.assertRaisesRegex(R.Refused, "does not match type"):
            R.append(r, "claude-5", self.dir)
        r = self.rec("o1")
        r["sentence"] = dict(r["sentence"], subject="item:M-x")
        with self.assertRaisesRegex(R.Refused, "does not match type"):
            R.append(r, "claude-5", self.dir)

    def test_retraction_removes_from_the_union_and_changes_the_hash(self):
        self.append_all(self.records)
        h0 = R.log_hash(self.dir)
        o6 = next(r for r in R.load(self.dir) if r["key"] == "o6")
        R.append({"retracts": o6["id"], "note": "planted"}, "claude-5", self.dir)
        self.assertNotIn(o6["id"], [r["id"] for r in R.load(self.dir)])
        self.assertNotEqual(R.log_hash(self.dir), h0)

    def test_credit_needs_the_cause_window_to_end_before_the_effect_begins(self):
        o3, o4 = self.rec("o3"), self.rec("o4")
        self.assertTrue(R.cause_before(o3, o4))
        self.assertFalse(R.cause_before(o4, o3))
        a = {"at": {"from": "2026-08-24", "to": "2026-09-03"}}
        b = {"at": {"from": "2026-09-01", "to": "2026-09-10"}}
        self.assertFalse(R.cause_before(a, b))   # overlap: no credit, not a trial

    def test_recompute_runs_only_when_the_hash_changes(self):
        self.append_all(self.records[:2])
        calls = []
        self.assertTrue(R.recompute(self.dir, lambda h: calls.append(h)))
        self.assertFalse(R.recompute(self.dir, lambda h: calls.append(h)))
        self.append_all(self.records[2:3])
        self.assertTrue(R.recompute(self.dir, lambda h: calls.append(h)))
        self.assertEqual(len(calls), 2)

    def test_A_version_change_triggers_recompute(self):
        self.append_all(self.records)
        R.recompute(self.dir, lambda h: None)
        A2 = dict(self.A, version="A-v2")
        dump(A2, os.path.join(self.dir, "A", "A-v2.json"))
        self.assertTrue(R.recompute(self.dir, lambda h: None))


if __name__ == "__main__":
    unittest.main()
