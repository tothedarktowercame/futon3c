"""Planted cases for r1_log_recompute.py; a fake compute stands in for r1_from_log.bb, and
everything is under a temp dir."""
import io, json, os, sys, tempfile, unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cascade_records as R
import r1_log_recompute as L

B17 = os.path.join(os.path.dirname(os.path.abspath(__file__)), "cascade_records_b17.json")


def dump(obj, path):
    with open(path, "w") as f:
        json.dump(obj, f)


def belief(realised, moved, nochan, A="A-v1"):
    return [{"benefit": "benefit:B17", "A-version": A, "moved-by": moved, "no-channel": nochan,
             "belief": {"realised": realised}}]


class Base(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        t = self.tmp.name
        self.d, self.out, self.ev = os.path.join(t, "records"), os.path.join(t, "r1.json"), \
            os.path.join(t, "events.jsonl")
        os.makedirs(os.path.join(self.d, "A"))
        fx = R._jload(B17)
        dump(fx["types"], os.path.join(self.d, "types.json"))
        dump(fx["A"], os.path.join(self.d, "A", "A-v1.json"))
        self.recs = fx["records"]
        for r in self.recs[:7]:
            R.append(dict(r), "claude-5", self.d)

    def tearDown(self):
        self.tmp.cleanup()



class Recompute(Base):
    def step(self, out_beliefs):
        calls = []
        def compute():
            calls.append(1)
            return out_beliefs
        s = L.step(self.d, self.out, self.ev, compute, now="2026-11-25T17:00:00+00:00",
                   programs=lambda: {"r1_from_log.bb": "bbsha", "r1-belief": "f2sha"})
        return s, len(calls)

    def events(self):
        if not os.path.exists(self.ev):
            return []
        with open(self.ev) as f:
            return [json.loads(l) for l in f if l.strip()]

    def test_first_run_writes_output_and_one_appearance_event(self):
        s, n = self.step(belief("3/34", ["o6"], ["o1"]))
        self.assertEqual((s["changed"], n), (True, 1))
        o = R._jload(self.out)
        self.assertEqual((o["A-version"], o["log-hash"]), ("A-v1", R.log_hash(self.d)))
        ev = self.events()
        self.assertEqual([(e["kind"], e["entity"], e["from"]) for e in ev], [("state", "benefit:B17", None)])
        [ded] = R.load_deduced(self.d)
        ids = {r.get("key"): r["id"] for r in R.load(self.d)}
        self.assertEqual((ded["kind"], ded["benefit"], ded["belief"]),
                         ("deduced", "benefit:B17", {"realised": "3/34"}))
        self.assertEqual(ded["derivation"]["moved-by"], [ids["o6"]])
        self.assertEqual(ded["derivation"]["no-channel"], [ids["o1"]])
        self.assertEqual((ded["derivation"]["A-version"], ded["derivation"]["log-hash"]),
                         ("A-v1", o["log-hash"]))
        self.assertEqual(ded["derivation"]["programs"], {"r1_from_log.bb": "bbsha", "r1-belief": "f2sha"})
        self.assertEqual(R.log_hash(self.d), o["log-hash"])   # writing it did not move the log

    def test_unchanged_log_does_not_compute_or_log(self):
        self.step(belief("3/34", ["o6"], ["o1"]))
        s, n = self.step(belief("3/34", ["o6"], ["o1"]))
        self.assertEqual((s["changed"], n), (False, 0))
        self.assertEqual(len(self.events()), 1)

    def test_a_moved_belief_is_one_state_event(self):
        self.step(belief("3/34", ["o6"], ["o1"]))
        R.append(dict(self.recs[7]), "claude-5", self.d)
        self.step(belief("1/10", ["o6", "o9"], ["o1"]))
        ev = self.events()
        self.assertEqual([e["kind"] for e in ev], ["state", "state"])
        self.assertIn("3/34", ev[1]["from"]["state"])
        self.assertIn("1/10", ev[1]["to"]["state"])
        self.assertEqual(sorted(d["belief"]["realised"] for d in R.load_deduced(self.d)),
                         ["1/10", "3/34"])

    def test_same_belief_new_no_channel_record_is_an_evidence_event(self):
        self.step(belief("3/34", ["o6"], ["o1"]))
        R.append(dict(self.recs[7]), "claude-5", self.d)
        self.step(belief("3/34", ["o6"], ["o1", "o7"]))
        self.assertEqual([e["kind"] for e in self.events()], ["state", "evidence"])
        self.assertEqual(len(R.load_deduced(self.d)), 1)   # the belief did not change

    def test_a_log_change_that_moves_nothing_logs_nothing(self):
        self.step(belief("3/34", ["o6"], ["o1"]))
        R.append(dict(self.recs[7]), "claude-5", self.d)
        s, n = self.step(belief("3/34", ["o6"], ["o1"]))
        self.assertEqual((s["changed"], n), (True, 1))
        self.assertEqual(len(self.events()), 1)

    def test_failed_compute_writes_nothing_and_retries_next_time(self):
        def boom():
            raise RuntimeError("bb failed")
        with self.assertRaises(RuntimeError):
            L.step(self.d, self.out, self.ev, boom)
        self.assertFalse(os.path.exists(self.out))
        s, n = self.step(belief("3/34", ["o6"], ["o1"]))
        self.assertEqual((s["changed"], n), (True, 1))

    def test_crash_after_the_events_does_not_log_them_twice(self):
        real = L.E.write_atomic
        def crash(*a):
            raise OSError("planted crash")
        L.E.write_atomic = crash
        try:
            with self.assertRaises(OSError):
                self.step(belief("3/34", ["o6"], ["o1"]))
        finally:
            L.E.write_atomic = real
        self.assertEqual(len(self.events()), 1)
        self.assertEqual(len(R.load_deduced(self.d)), 1)
        s, n = self.step(belief("3/34", ["o6"], ["o1"]))
        self.assertEqual((s["changed"], n), (True, 1))
        self.assertEqual(len(self.events()), 1)
        self.assertEqual(len(R.load_deduced(self.d)), 1)   # same content, same id: not twice

    def test_output_naming_another_A_version_is_refused(self):
        with self.assertRaisesRegex(RuntimeError, "A-v0"):
            self.step(belief("3/34", ["o6"], ["o1"], A="A-v0"))
        self.assertFalse(os.path.exists(self.out))

    def test_A_v10_is_later_than_A_v9(self):
        for v in ("A-v9", "A-v10"):
            dump({"version": v, "rows": []}, os.path.join(self.d, "A", v + ".json"))
        self.assertEqual(R.load_A(self.d)["version"], "A-v10")


class Trigger(Base):
    """append's CLI path calls r1_log_recompute.step on the live log (here: a temp dir standing
    in for it), not on any other dir; a refused record triggers nothing; a failed recompute
    keeps the record and exits 3."""
    def cli(self, rec, d=None, step=None):
        calls, real = [], (R.DIR, L.step, sys.stdin, sys.stdout)
        R.DIR = self.d
        L.step = step or (lambda: calls.append(1) or {"changed": True})
        sys.stdin, sys.stdout = io.StringIO(json.dumps(rec)), io.StringIO()
        try:
            rc = R.main(["append", "--writer", "claude-5", "--dir", d or self.d])
            out = json.loads(sys.stdout.getvalue())
        finally:
            R.DIR, L.step, sys.stdin, sys.stdout = real
        return rc, out, len(calls)

    def test_append_to_the_live_log_recomputes(self):
        rc, out, n = self.cli(self.recs[7])
        self.assertEqual((rc, out["status"], n), (0, "appended", 1))

    def test_append_elsewhere_does_not(self):
        other = os.path.join(self.tmp.name, "other")
        os.makedirs(os.path.join(other, "A"))
        dump(R._jload(B17)["types"], os.path.join(other, "types.json"))
        rc, out, n = self.cli(self.recs[7], d=other)
        self.assertEqual((rc, n), (0, 0))

    def test_refused_record_triggers_nothing(self):
        bad = dict(self.recs[7], modality="guessed")
        rc, out, n = self.cli(bad)
        self.assertEqual((rc, out["status"], n), (2, "refused", 0))

    def test_failed_recompute_keeps_the_record_and_exits_3(self):
        def boom():
            raise RuntimeError("bb failed")
        rc, out, _ = self.cli(self.recs[7], step=boom)
        self.assertEqual((rc, out["status"]), (3, "appended"))
        self.assertIn("bb failed", out["r1-error"])
        self.assertIn(out["id"], [r["id"] for r in R.load(self.d)])


if __name__ == "__main__":
    unittest.main()
