import io, json, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
import ppq


class FakeAgency:
    def __init__(self):
        self.jobs, self.resets, self.n = {}, [], 0
    def reset_session(self, seat): self.resets.append(seat)
    def bell(self, seat, prompt):
        self.n += 1; jid = f"job-{self.n}"
        self.jobs[jid] = {"state": "running", "seat": seat, "prompt": prompt}
        return jid
    def job(self, jid): return self.jobs[jid]
    def session_id(self, seat): return None
    def mint(self, kind, model=None):
        self.minted = getattr(self, "minted", 0) + 1
        return f"{kind}-{100 + self.minted}"
    def finish(self, jid, text, state="done"):
        self.jobs[jid].update(state=state, result=text,
                              **{"started-at": "2026-12-19T10:00:00Z", "finished-at": "2026-12-19T10:20:00Z"})


def result(**kw):
    return "prose\n" + ppq.RESULT_PREFIX + json.dumps(kw)


class PpqTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        ppq.WORK = Path(self.tmp.name) / "items"
        self.db = ppq.connect(Path(self.tmp.name) / "q.sqlite")
        self.a = ppq.add_item(self.db, "TYPE A", "hole", 300, 9000, 1)
        self.b = ppq.add_item(self.db, "TYPE B", "flag", 200, 500, 2)
        self.db.execute("insert into seats values('claude-90','claude',1)")
        self.ag = FakeAgency()
        self.load = 0.0  # the machine's real load must not decide these tests
        self._getloadavg, ppq.os.getloadavg = ppq.os.getloadavg, lambda: (self.load,) * 3

    def tearDown(self):
        ppq.os.getloadavg = self._getloadavg

    def state(self, iid):
        return self.db.execute("select state, attempts, outcome from items where id=?", (iid,)).fetchone()

    def test_tmp_pressure_warns_without_stopping_tick(self):
        expected = ('WARNING /tmp is 95% full (3.2 GB free of 64 GB); '
                    'a full /tmp makes Agency unusable. Tidy your scratch '
                    '(see ~/code/CLAUDE.md "Tidy /tmp when the job ends").')
        blocks = 16_777_200  # about 64 GiB; percentage fixtures are exact
        with patch.dict(ppq.os.environ, {"FUTON_TMP_WARN_PCT": "90"}):
            for available, warnings in [(5, [("ppq:", expected)]), (50, [])]:
                with self.subTest(available=available):
                    fs = SimpleNamespace(f_blocks=blocks, f_bavail=blocks * available // 100,
                                         f_frsize=4096)
                    with patch("os.statvfs", return_value=fs) as stat:
                        log = ppq.tick(self.db, self.ag)
                    stat.assert_called_once_with("/tmp")
                    self.assertEqual([entry for entry in log if entry[0] == "ppq:"], warnings)
                    self.assertEqual(self.ag.n, 1)

    def test_dispatch_resets_session_and_takes_top_rank(self):
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.ag.resets, ["claude-90"])
        self.assertIn("TYPE A", self.ag.jobs["job-1"]["prompt"])
        self.assertIn("| head -c 4000", self.ag.jobs["job-1"]["prompt"])  # output kept out of context
        self.assertEqual(self.state(self.a)[0], "running")
        ppq.tick(self.db, self.ag)  # seat busy: no second dispatch
        self.assertEqual(self.ag.n, 1)

    def test_proofreading_items_run_as_a_thin_stream(self):
        q1 = ppq.add_item(self.db, "QC read a01J02", "qc-read", 1, 1, 0)
        q2 = ppq.add_item(self.db, "QC read a01J04", "qc-read", 1, 1, 0)
        for n in range(91, 95):
            self.db.execute("insert into seats values(?, 'claude', 1)", (f"claude-{n}",))
        self.db.execute("insert or replace into config values('target_cores','20')")
        ppq.tick(self.db, self.ag)
        qc = [self.state(q)[0] for q in (q1, q2)]
        self.assertEqual(sorted(qc), ["ready", "running"])           # one QC read at a time
        self.assertEqual(self.state(self.a)[0], "running")           # repairs still fill the rest
        self.assertEqual(self.state(self.b)[0], "running")

    def test_split_creates_children_that_run_next(self):
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(outcome="split", evidence="two owners", children=[
            {"form": "A/eq", "selector": "owner in Eq.*", "pages": 8, "places": 28},
            {"form": "A/linarith", "selector": "linarith slots", "pages": 3, "places": 8}]))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.state(self.a)[0], "split")
        kids = self.db.execute("select form from items where parent=?", (self.a,)).fetchall()
        self.assertEqual({k[0] for k in kids}, {"A/eq", "A/linarith"})
        self.assertIn("A/eq", self.ag.jobs["job-2"]["prompt"])  # larger child before TYPE B
        self.assertIn("subtype of the gap type: TYPE A", self.ag.jobs["job-2"]["prompt"])

    def test_proofreading_findings_come_back_as_repair_items(self):
        q = ppq.add_item(self.db, "QC read a01J02", "qc-read", 1, 1, 0)
        ppq.tick(self.db, self.ag)
        self.assertIn("scholia.jsonl", self.ag.jobs["job-1"]["prompt"])      # the reading prompt, not repair
        self.assertIn("pages/a01J02.html", self.ag.jobs["job-1"]["prompt"])
        self.ag.finish("job-1", result(outcome="split", evidence="two defects", children=[
            {"form": "citation names the wrong fact", "selector": "a01J02 l.31 C3", "pages": 1, "places": 1}]))
        ppq.tick(self.db, self.ag)
        kid = self.db.execute("select gap_kind from items where parent=?", (q,)).fetchone()
        self.assertEqual(kid[0], "red-note")  # not another reading, so the stream stays thin
        self.assertIn("subtype of the gap type: QC read a01J02", self.ag.jobs["job-2"]["prompt"])

    def test_usage_limit_requeues_without_attempt_and_pauses_provider(self):
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", "Exit 1: You've hit your usage limit.", state="failed")
        ppq.tick(self.db, self.ag)
        self.assertEqual(tuple(self.state(self.a)), ("ready", 0, None))
        self.assertEqual(self.ag.n, 1)  # provider paused, nothing dispatched
        ppq.tick(self.db, self.ag, t=__import__("time").time() + ppq.EXHAUSTED_SECONDS + 1)
        self.assertEqual(self.ag.n, 2)

    def test_two_unparseable_results_hold_the_item(self):
        for jid in ("job-1", "job-2"):
            ppq.tick(self.db, self.ag)
            self.ag.finish(jid, "I did some things", state="failed")
        ppq.tick(self.db, self.ag)
        self.assertEqual(tuple(self.state(self.a))[:2], ("held", 2))
        self.assertIn("TYPE B", self.ag.jobs["job-3"]["prompt"])  # no recovery task, moves on

    def test_fix_records_tokens_from_job_usage(self):
        ppq.tick(self.db, self.ag)
        self.ag.jobs["job-1"]["usage"] = {"input_tokens": 5, "output_tokens": 700,
                                          "cache_read_input_tokens": 90000}
        self.ag.finish("job-1", result(outcome="fix", branch="ppq/x", commit="abc", evidence="ok"))
        ppq.tick(self.db, self.ag)
        run = self.db.execute("select wall_s, tok_out, tok_cache_read from runs").fetchone()
        self.assertEqual(tuple(run), (1200.0, 700, 90000))
        self.assertEqual(tuple(self.state(self.a)), ("done", 1, "fix"))

    def test_target_cores_mints_seats_to_fill_slots_and_caps_dispatch(self):
        for i in range(5):
            ppq.add_item(self.db, f"T{i}", "flag", 10, 10, 10 + i)
        self.db.executemany("insert or replace into config values(?,?)",
                            [("target_cores", "12"), ("cores_per_item", "4"), ("mint_type", "claude")])
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.ag.n, 3)         # 12 cores / 4 = 3 items at once
        self.assertEqual(self.ag.minted, 2)    # one seat existed, two minted
        self.assertIn("at most 4 cores", self.ag.jobs["job-1"]["prompt"])
        self.db.execute("update config set value='4' where key='target_cores'")
        self.ag.finish("job-1", result(outcome="held", evidence="x"))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.ag.n, 3)         # ramped down: 2 still running >= 1 slot

    def test_load_at_max_records_results_but_dispatches_nothing(self):
        self.db.executemany("insert or replace into config values(?,?)",
                            [("target_cores", "8"), ("cores_per_item", "4"), ("max_load", "26")])
        self.db.execute("insert into seats values('claude-91','claude',1)")
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.ag.n, 2)
        self.load = 26.0
        self.ag.finish("job-1", result(outcome="held", evidence="x"))
        ppq.add_item(self.db, "TYPE C", "flag", 5, 5, 3)
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.state(self.a)[0], "held")   # result recorded
        self.assertEqual(self.ag.n, 2)                     # nothing new dispatched
        self.load = 20.0
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.ag.n, 3)

    def test_fix_packet_forbids_per_fix_renders(self):
        ppq.tick(self.db, self.ag)
        prompt = self.ag.jobs["job-1"]["prompt"]
        self.assertIn("Do NOT verify it by rendering", prompt)
        self.assertIn("no dump.py, no score.py", prompt)
        self.assertNotIn("negative control", prompt)

    def test_bundle_cancels_members_lists_them_and_cannot_split(self):
        kids = [ppq.add_item(self.db, f"A/s{i}", "hole", 3, 10 + i, 1, parent=self.a, selector=f"sel{i}")
                for i in range(3)]
        self.db.execute("update items set state='split' where id=?", (self.a,))
        self.db.execute("update items set state='held' where id=?", (self.b,))
        bid = ppq.bundle(self.db, kids, "three")
        self.assertEqual([self.state(k)[0] for k in kids], ["cancelled"] * 3)
        ppq.tick(self.db, self.ag)
        prompt = self.ag.jobs["job-1"]["prompt"]
        self.assertIn(bid, prompt)
        for i in range(3):
            self.assertIn(f"sel{i}", prompt)
        self.assertIn("split is not available", prompt)
        self.ag.finish("job-1", result(outcome="split", evidence="x", children=[{"form": "y", "selector": "z"}]))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.state(bid)[0], "held")

    def test_small_split_children_are_bundled(self):
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(outcome="split", evidence="x", children=[
            {"form": "big", "selector": "s1", "places": 500},
            {"form": "tiny1", "selector": "s2", "places": 5},
            {"form": "tiny2", "selector": "s3", "places": 19}]))
        ppq.tick(self.db, self.ag)
        rows = {r["form"]: r["state"] for r in self.db.execute("select form, state from items where parent=?", (self.a,))}
        self.assertEqual(rows, {"big": "running", "tiny1": "cancelled", "tiny2": "cancelled"})
        b = self.db.execute("select selector from items where form like 'bundle: small subtypes%'").fetchone()
        self.assertIn("s2", b[0]); self.assertIn("s3", b[0])

    def test_fix_with_remainder_creates_children_capped(self):
        ppq.tick(self.db, self.ag)
        self.assertIn("Several causes in one item are NORMAL", self.ag.jobs["job-1"]["prompt"])
        kids = [{"form": f"r{i}", "selector": f"s{i}", "places": 100 + i} for i in range(8)]
        self.ag.finish("job-1", result(outcome="fix", branch="ppq/x", commit="abc", evidence="e", children=kids))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.state(self.a)[0], "done")
        forms = [r[0] for r in self.db.execute("select form from items where parent=?", (self.a,))]
        self.assertEqual(len(forms), ppq.MAX_CHILDREN)
        rem = self.db.execute("select selector, places from items where form like 'remainder:%'").fetchone()
        self.assertIn("s0", rem[0]); self.assertEqual(rem[1], 100 + 101 + 102 + 103)

    def test_checkpoint_on_usage_stops_dispatch_and_bells_once(self):
        self.db.executemany("insert or replace into config values(?,?)",
                            [("checkpoint_usage_pct", "40"), ("checkpoint_agent", "claude-44")])
        ppq.tick(self.db, self.ag, usage_fn=lambda: 39.0)
        self.assertEqual(self.ag.n, 1)                     # below the limit: normal dispatch
        ppq.tick(self.db, self.ag, usage_fn=lambda: 41.0)
        bells = [j for j in self.ag.jobs.values() if j["seat"] == "claude-44"]
        self.assertEqual(len(bells), 1)
        self.assertIn("quality checkpoint", bells[0]["prompt"])
        self.assertEqual(ppq.cfg(self.db, "target_cores"), "0")
        n = self.ag.n
        self.ag.finish("job-1", result(outcome="held", evidence="x"))
        ppq.tick(self.db, self.ag, usage_fn=lambda: 45.0)
        self.assertEqual(self.ag.n, n)                     # no new dispatch, no second bell

    def test_checkpoint_on_time(self):
        self.db.executemany("insert or replace into config values(?,?)", [("checkpoint_at", "100")])
        ppq.tick(self.db, self.ag, t=200.0, usage_fn=lambda: None)
        self.assertEqual(self.ag.n, 0)
        self.assertEqual(ppq.cfg(self.db, "checkpoint_fired"), "time limit reached")

    def _repo(self):
        import subprocess as sp
        d = Path(self.tmp.name) / "repo"; d.mkdir()
        g = lambda *a: sp.run(["git", "-C", str(d), *a], capture_output=True, text=True, check=True).stdout.strip()
        g("init", "-q", "-b", "main"); g("config", "user.email", "t@t"); g("config", "user.name", "t")
        (d / "x-readings.json").write_text(json.dumps({"a": "A"}, indent=1) + "\n")
        (d / "code.py").write_text("x = 1\n")
        g("add", "."); g("commit", "-qm", "base")
        def branch(name, edit):
            g("checkout", "-q", "-b", name, "main"); edit(d); g("commit", "-qam", name)
            sha = g("rev-parse", "HEAD"); g("checkout", "-q", "main"); return sha
        def add_reading(k):
            def f(d):
                m = json.loads((d / "x-readings.json").read_text()); m[k] = k.upper()
                (d / "x-readings.json").write_text(json.dumps(m, indent=1) + "\n")
            return f
        def code(v):
            return lambda d: (d / "code.py").write_text(f"x = {v}\n")
        return d, g, branch, add_reading, code

    def test_drained_queue_or_checkpoint_launches_one_cycle_and_never_idles(self):
        put = lambda k, v: self.db.execute("insert or replace into config values(?,?)", (k, v))
        launched = []
        tick = lambda t, head="h2": ppq.tick(self.db, self.ag, t=t, usage_fn=lambda: None,
                                             launch_fn=lambda s, w: launched.append(w),
                                             head_fn=lambda db: head)
        put("cycle_script", "/x/cycle.sh"); put("pass_ref", "h1"); put("target_cores", "4")
        tick(100.0)                                     # repair items ready: no cycle
        self.assertEqual(launched, [])
        self.db.execute("update items set state='done'")
        ppq.add_item(self.db, "QC read p", "qc-read", 1, 0, 9)   # proofreading does not count
        tick(200.0)
        self.assertEqual(launched, ["queue drained"])
        tick(300.0)                                     # cycle running: not launched twice
        self.assertEqual(launched, ["queue drained"])
        put("cycle_running", "")
        tick(400.0, head="h1")                          # nothing new since the last pass
        self.assertEqual(len(launched), 1)
        put("checkpoint_at", "450"); put("checkpoint_fired", "")
        tick(500.0, head="h1")                          # the checkpoint time still launches one
        self.assertEqual(launched[-1], "time limit reached")

    def test_finished_gapmark_round_launches_a_cycle_while_census_items_are_still_ready(self):
        put = lambda k, v: self.db.execute("insert or replace into config values(?,?)", (k, v))
        launched = []
        tick = lambda t: ppq.tick(self.db, self.ag, t=t, usage_fn=lambda: None,
                                  launch_fn=lambda s, w: launched.append(w), head_fn=lambda db: "h2")
        put("cycle_script", "/x/cycle.sh"); put("pass_ref", "h1"); put("target_cores", "4")
        g = ppq.add_item(self.db, "GAP R2.1.1: x [render-h1]", "gapmark", 1, 3, 0)
        old = ppq.add_item(self.db, "GAP R2.1.1: x [render-h0]", "gapmark", 1, 3, 0)   # an older round
        self.db.execute("update items set state='done' where id=?", (old,))
        tick(100.0)                                     # this round's item still ready: no cycle
        self.assertEqual(launched, [])
        self.db.execute("update items set state='running' where id=?", (g,))
        tick(200.0)                                     # census items ready, round dispatched: cycle
        self.assertEqual(launched, ["queue drained"])

    def test_gapmark_only_dispatches_no_census_item(self):
        self.db.execute("insert or replace into config values('gapmark_only','1')")
        self.db.execute("update items set state='done'")
        census = ppq.add_item(self.db, "H_SOMETHING", "hole", 3, 900, 1)
        state = lambda i: self.db.execute("select state from items where id=?", (i,)).fetchone()[0]
        ppq.tick(self.db, self.ag, t=100.0, usage_fn=lambda: None, load_fn=lambda: (0.0,))
        self.assertEqual(state(census), "ready")          # a free seat, and still not dispatched
        gm = ppq.add_item(self.db, "GAP R2.1.1: x [render-h1]", "gapmark", 1, 3, 0)
        ppq.tick(self.db, self.ag, t=200.0, usage_fn=lambda: None, load_fn=lambda: (0.0,))
        self.assertEqual(state(gm), "running")
        self.db.execute("insert or replace into config values('gapmark_only','')")
        self.db.execute("insert into seats values('claude-91','claude',1)")   # gm holds the first
        ppq.tick(self.db, self.ag, t=300.0, usage_fn=lambda: None, load_fn=lambda: (0.0,))
        self.assertEqual(state(census), "running")        # switched off: census items run again

    def test_fix_citing_a_commit_already_in_the_counted_printer_is_sent_back(self):
        d, g, branch, add_reading, code = self._repo()
        old = g("rev-parse", "HEAD")                      # in the printer the places were counted at
        new = branch("ppq/new", code(2))                  # a genuine new change
        self.db.execute("insert or replace into config values(?,?)", ("pass_ref", "main"))
        self.assertIsNone(ppq.stale_fix(self.db, {"outcome": "fix", "commit": new}, repo=d))
        self.assertIsNone(ppq.stale_fix(self.db, {"outcome": "false-positive", "commit": old}, repo=d))
        note = ppq.stale_fix(self.db, {"outcome": "fix", "commit": old}, repo=d)
        self.assertIn(old, note)
        self.db.execute("insert or replace into config values(?,?)", ("pass_ref", ""))
        self.assertIsNone(ppq.stale_fix(self.db, {"outcome": "fix", "commit": old}, repo=d))

    def test_integrate_unions_readings_and_requeues_code_conflicts(self):
        d, g, branch, add_reading, code = self._repo()
        r1, r2 = branch("r1", add_reading("b")), branch("r2", add_reading("c"))
        c1, c2 = branch("c1", code(2)), branch("c2", code(3))
        self.db.execute("insert or replace into config values('integration_worktree',?)", (str(d),))
        for iid, sha in (("i1", r1), ("i2", r2), ("i3", c1), ("i4", c2)):
            ppq.add_item(self.db, iid, "hole", 1, 1, 9)
        ids = [r[0] for r in self.db.execute("select id from items where form in ('i1','i2','i3','i4') order by form")]
        out = [ppq.integrate(self.db, i, sha) for i, sha in zip(ids, (r1, r2, c1, c2))]
        self.assertTrue(out[0].startswith("integrated")); self.assertTrue(out[1].startswith("integrated"))
        self.assertTrue(out[2].startswith("integrated")); self.assertTrue(out[3].startswith("conflict"))
        self.assertEqual(json.loads((d / "x-readings.json").read_text()), {"a": "A", "b": "B", "c": "C"})
        st = self.db.execute("select state, outcome, selector from items where id=?", (ids[3],)).fetchone()
        self.assertEqual((st[0], st[1]), ("ready", "rebase")); self.assertIn("REBASE", st[2])
        self.assertEqual(g("status", "--porcelain"), "")             # no merge left half-done
        self.assertEqual(ppq.cfg(self.db, "base_ref"), g("rev-parse", "--short", "HEAD"))

    def test_integrate_undoes_a_clean_merge_that_leaves_an_undefined_name(self):
        # checkpoint 2: fix A dropped a local that fix B still read; both merged without conflict
        d, g, branch, add_reading, code = self._repo()
        base = "expected = 2\n\n\ndef f(steps):\n    return len(steps)\n\n\ndef h():\n    return 0\n"
        (d / "f.py").write_text(base); g("add", "f.py"); g("commit", "-qm", "f")
        drop = branch("drop", lambda d: (d / "f.py").write_text(base.replace("expected = 2\n", "")))
        use = branch("use", lambda d: (d / "f.py").write_text(base + "\n\ndef g(steps):\n    return expected\n"))
        self.db.execute("insert or replace into config values('integration_worktree',?)", (str(d),))
        ppq.add_item(self.db, "drop", "hole", 1, 1, 9); ppq.add_item(self.db, "use", "hole", 1, 1, 9)
        ids = dict(self.db.execute("select form, id from items where form in ('drop','use')").fetchall())
        before = g("rev-parse", "HEAD")
        self.assertTrue(ppq.integrate(self.db, ids["drop"], drop).startswith("integrated"))
        tip = g("rev-parse", "HEAD")
        out = ppq.integrate(self.db, ids["use"], use)
        self.assertTrue(out.startswith("undefined names"), out)
        self.assertEqual(g("rev-parse", "HEAD"), tip)                 # the bad merge is undone
        self.assertNotEqual(tip, before)
        st = self.db.execute("select state, outcome, selector from items where id=?", (ids["use"],)).fetchone()
        self.assertEqual((st[0], st[1]), ("ready", "rebase")); self.assertIn("undefined", st[2])

    def test_split_below_max_depth_is_refused_and_prompt_says_so(self):
        self.db.execute("insert or replace into config values('max_split_depth','1')")
        kid = ppq.add_item(self.db, "A/sub", "hole", 5, 50, 1, parent=self.a)
        self.db.execute("update items set state='split' where id=?", (self.a,))
        ppq.tick(self.db, self.ag)
        prompt = self.ag.jobs["job-1"]["prompt"]
        self.assertIn("A/sub", prompt)
        self.assertIn("split is not available", prompt)
        self.ag.finish("job-1", result(outcome="split", evidence="more causes",
                                       children=[{"form": "A/sub/x", "selector": "s"}]))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.state(kid)[0], "held")
        self.assertEqual(self.db.execute("select count(*) from items where parent=?", (kid,)).fetchone()[0], 0)

    def test_depth_limit_split_records_one_operator_question_and_surfaces_it(self):
        self.db.execute("insert or replace into config values('max_split_depth','2')")
        self.db.execute("update items set state='split' where id=?", (self.a,))
        self.db.execute("update items set state='held' where id=?", (self.b,))
        middle = ppq.add_item(self.db, "A/middle", "hole", 5, 50, 1, parent=self.a)
        self.db.execute("update items set state='split' where id=?", (middle,))
        kid = ppq.add_item(self.db, "A/depth-limit", "hole", 5, 50, 1, parent=middle)

        ppq.tick(self.db, self.ag)
        self.assertEqual(self.ag.n, 1)
        self.ag.finish("job-1", result(
            outcome="split", evidence="items/A/depth-limit/step2.md",
            evidence_path="items/A/depth-limit/step2.md",
            operator_question={"decision": "authorize the missing binary proof family"},
            children=[{"form": "A/depth-limit/x", "selector": "typed child"}]))
        ppq.tick(self.db, self.ag)

        self.assertEqual(tuple(self.state(kid)), ("held", 1, "split-depth-limit"))
        self.assertEqual(self.db.execute(
            "select count(*) from items where parent=?", (kid,)).fetchone()[0], 0)
        questions = self.db.execute("select * from operator_questions").fetchall()
        self.assertEqual(len(questions), 1)
        q = questions[0]
        self.assertEqual((q["item_id"], q["run_id"], q["job_id"], q["split_depth"],
                          q["limit_reached"], q["decision"], q["evidence_path"], q["status"]),
                         (kid, 1, "job-1", 2, 2,
                          "authorize the missing binary proof family",
                          "items/A/depth-limit/step2.md", "open"))
        self.assertRegex(q["created_at"], r"^2026-\d\d-\d\dT\d\d:\d\d:\d\dZ$")
        rendered = io.StringIO(); ppq.status(self.db, rendered)
        text = rendered.getvalue()
        self.assertLess(text.index("Operator questions"), text.index("items:"))
        self.assertIn(f"{kid} run=1 job=job-1 depth=2/2", text)
        self.assertIn("authorize the missing binary proof family", text)

        # Reconciliation is idempotent and does not notify or enqueue.
        run = self.db.execute("select * from runs where item_id=?", (kid,)).fetchone()
        ppq.finish_run(self.db, run, self.ag.job("job-1"), self.ag, 0)
        self.assertEqual(self.db.execute("select count(*) from operator_questions").fetchone()[0], 1)
        self.assertEqual(tuple(self.state(kid)), ("held", 1, "split-depth-limit"))
        self.assertEqual(self.db.execute(
            "select count(*) from items where parent=?", (kid,)).fetchone()[0], 0)
        self.assertEqual(self.ag.n, 1)

    def test_depth_limit_question_falls_back_to_split_evidence(self):
        self.db.execute("insert or replace into config values('max_split_depth','1')")
        self.db.execute("update items set state='split' where id=?", (self.a,))
        self.db.execute("update items set state='held' where id=?", (self.b,))
        kid = ppq.add_item(self.db, "A/fallback", "hole", 5, 50, 1, parent=self.a)
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(
            outcome="split", evidence="the worker lacks an approved row owner",
            evidence_path="items/A/fallback/step2.md",
            children=[{"form": "A/fallback/x", "selector": "typed child"}]))
        ppq.tick(self.db, self.ag)
        q = self.db.execute("select * from operator_questions").fetchone()
        self.assertEqual(q["decision"],
                         "split at depth 1 refused: the worker lacks an approved row owner")
        self.assertEqual(q["evidence_path"], "items/A/fallback/step2.md")

    def test_bundle_split_refusal_has_its_own_tag_and_no_question(self):
        self.db.execute("update items set state='held'")
        bundled = ppq.add_item(self.db, ppq.BUNDLE + "small subtypes", "hole", 5, 50, 0)
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(
            outcome="split", evidence="still too broad",
            children=[{"form": "bundle/x", "selector": "typed child"}]))
        ppq.tick(self.db, self.ag)
        self.assertEqual(tuple(self.state(bundled)), ("held", 1, "split-bundle-refused"))
        self.assertEqual(self.db.execute("select count(*) from operator_questions").fetchone()[0], 0)
        self.assertEqual(self.db.execute(
            "select count(*) from items where parent=?", (bundled,)).fetchone()[0], 0)

    def test_prose_queue_gates_the_record_and_feeds_back_its_errors(self):
        self.db.execute("insert or replace into config values('kind','prose-to-hole')")
        workdir = ppq.WORK / self.a
        workdir.mkdir(parents=True); (workdir / "draft.json").write_text('{"worker":"draft"}')
        verdicts = [["IZ-route: excerpt is not the text of x lines 1-2"], []]
        gate = lambda record: verdicts.pop(0)
        finalized = []
        def finish(draft, adapter):
            finalized.append((draft, adapter.copy()))
            return [{"computed": True}]
        ppq.tick(self.db, self.ag, gate_fn=gate, finalize_fn=finish)
        self.assertIn("CITED HOLES", self.ag.jobs["job-1"]["prompt"])
        self.assertIn("resolver for every want-unknown", self.ag.jobs["job-1"]["prompt"])
        self.assertIn("source-author: the mission author/reviewer", self.ag.jobs["job-1"]["prompt"])
        self.assertIn("prose_to_hole_v2.py", self.ag.jobs["job-1"]["prompt"])
        adapter = json.loads((workdir / "adapter.json").read_text())
        self.assertEqual((adapter["item"], adapter["seat"], adapter["job"]),
                         (self.a, "claude-90", "job-1"))
        self.assertEqual(adapter["prompt_digest"],
                         __import__("hashlib").sha256(self.ag.jobs["job-1"]["prompt"].encode()).hexdigest())
        (workdir / "record.json").write_text('{"worker":"untrusted"}')
        text1 = result(outcome="holes", record=str(workdir / "record.json"), evidence="3 residuals")
        self.ag.finish("job-1", text1)
        ppq.tick(self.db, self.ag, gate_fn=gate, finalize_fn=finish)
        self.assertEqual(tuple(self.state(self.a)), ("running", 1, "gate-failed"))
        self.assertIn("IZ-route: excerpt is not", self.ag.jobs["job-2"]["prompt"])
        text2 = result(outcome="holes", record=str(workdir / "record.json"), evidence="3 residuals")
        self.ag.finish("job-2", text2)
        ppq.tick(self.db, self.ag, gate_fn=gate, finalize_fn=finish)
        self.assertEqual(tuple(self.state(self.a)), ("done", 2, "holes"))
        self.assertEqual(finalized[-1][0], {"worker": "draft"})
        self.assertEqual(finalized[-1][1]["raw_result_digest"],
                         __import__("hashlib").sha256(text2.encode()).hexdigest())
        self.assertEqual(json.loads((workdir / "record.v2.json").read_text()), {"computed": True})

    def test_admission_review_must_cover_each_residual_once_and_admit_only_when_all_checks_hold(self):
        self.db.execute("insert or replace into config values('kind','admission-review')")
        workdir = ppq.WORK / self.a
        workdir.mkdir(parents=True)
        rs = [{"receipt_digest": "r1", "residual_key": "k1", "residual_id": "A"},
              {"receipt_digest": "r1", "residual_key": "k2", "residual_id": "B"}]
        (workdir / "residuals.jsonl").write_text("".join(json.dumps(r) + "\n" for r in rs))
        ok = dict.fromkeys(ppq.REVIEW_CHECKS, True)
        line = lambda k, disp, checks, reason="cite and operation checked": json.dumps(
            {"receipt_digest": "r1", "residual_key": k, "disposition": disp, "reason": reason, "checks": checks})
        ppq.tick(self.db, self.ag)
        self.assertIn("Requisition: E-prose-to-hole", self.ag.jobs["job-1"]["prompt"])
        self.assertIn("residuals.jsonl", self.ag.jobs["job-1"]["prompt"])
        # k2 missing, and k1 admitted although one check failed
        (workdir / "review.jsonl").write_text(line("k1", "admit", {**ok, "not_invented": False}) + "\n")
        self.ag.finish("job-1", result(outcome="reviewed", evidence="1 admit"))
        ppq.tick(self.db, self.ag)
        self.assertEqual(tuple(self.state(self.a)), ("running", 1, "review-invalid"))
        self.assertIn("admitted although a check is false", self.ag.jobs["job-2"]["prompt"])
        self.assertIn("residual not reviewed: ('r1', 'k2')", self.ag.jobs["job-2"]["prompt"])
        (workdir / "review.jsonl").write_text(
            line("k1", "admit", ok) + "\n" + line("k2", "refuse", {**ok, "operation_bounded": False},
                                                   "the operation is the whole mission") + "\n")
        self.ag.finish("job-2", result(outcome="reviewed", evidence="1 admit, 1 refuse"))
        ppq.tick(self.db, self.ag)
        self.assertEqual(tuple(self.state(self.a)), ("done", 2, "reviewed"))
        reviewer = json.loads((workdir / "reviewer.json").read_text())
        self.assertEqual((reviewer["seat"], reviewer["job"]), ("claude-90", "job-2"))
        self.assertEqual(reviewer["review_sha256"],
                         __import__("hashlib").sha256((workdir / "review.jsonl").read_bytes()).hexdigest())

    def test_prose_finish_writes_each_computed_source_record(self):
        self.db.execute("insert or replace into config values('kind','prose-to-hole')")
        workdir = ppq.WORK / self.a
        workdir.mkdir(parents=True); (workdir / "draft.json").write_text("{}")
        ppq.tick(self.db, self.ag, gate_fn=lambda record: [],
                 finalize_fn=lambda draft, adapter: [{"source": 1}, {"source": 2}])
        self.ag.finish("job-1", result(outcome="holes", evidence="two sources"))
        ppq.tick(self.db, self.ag, gate_fn=lambda record: [],
                 finalize_fn=lambda draft, adapter: [{"source": 1}, {"source": 2}])
        self.assertEqual(json.loads((workdir / "record.v2-1.json").read_text()), {"source": 1})
        self.assertEqual(json.loads((workdir / "record.v2-2.json").read_text()), {"source": 2})

    def test_prose_finalize_failure_returns_item_with_error(self):
        self.db.execute("insert or replace into config values('kind','prose-to-hole')")
        workdir = ppq.WORK / self.a
        workdir.mkdir(parents=True); (workdir / "draft.json").write_text("{}")
        fail = lambda draft, adapter: (_ for _ in ()).throw(ValueError("dirty source r/doc.md"))
        ppq.tick(self.db, self.ag, finalize_fn=fail)
        self.ag.finish("job-1", result(outcome="holes", evidence="x"))
        ppq.tick(self.db, self.ag, finalize_fn=fail)
        self.assertEqual(tuple(self.state(self.a)), ("running", 1, "gate-failed"))
        self.assertIn("dirty source r/doc.md", self.ag.jobs["job-2"]["prompt"])

    def test_result_line_must_be_well_formed(self):
        self.assertIsNone(ppq.parse_result(ppq.RESULT_PREFIX + '{"outcome":"done"}'))
        self.assertIsNone(ppq.parse_result(ppq.RESULT_PREFIX + '{"outcome":"split","children":[]}'))
        self.assertEqual(ppq.parse_result(ppq.RESULT_PREFIX + '{"outcome":"held"}')["outcome"], "held")


if __name__ == "__main__":
    unittest.main()


class RejudgePromptTest(unittest.TestCase):
    def test_rejudge_prompt_points_at_old_record_and_forbids_operator_default(self):
        old = ppq.WORK
        try:
            ppq.WORK = Path("/q/items")
            text = ppq.rejudge_prompt({"id": "gNEW", "form": "mission:M-x", "selector": "rejudge:gOLD"}, 1)
        finally:
            ppq.WORK = old
        self.assertIn("/q/items/gOLD/record.json", text)
        self.assertIn("/q/items/gNEW/draft.json", text)
        self.assertIn("Do not default to operator", text)


def test_gapmark_seed_counts_a_proof_that_does_not_print(tmp_path):
    import json as _json
    import ppq_gapmark_seed as seed
    recs = [
        {"declaration": "a", "proof": "Hence \\grammargap{D2.8}{argument goal not typed}.", "proof_error": None},
        {"declaration": "b", "proof": None, "proof_error": "RecursionError",
         "proof_error_where": ["render.py:17953 _head_reading"], "proof_error_message": "maximum recursion"},
    ]
    (tmp_path / "p1.records.jsonl").write_text("\n".join(_json.dumps(r) for r in recs) + "\n")
    places = seed.scan(tmp_path)
    assert places["UNPRINTED: RecursionError in _head_reading"] == [
        ("p1", "b", "maximum recursion", "render.py:17953 _head_reading")]
    assert len(places["GAP D2.8: argument goal not typed"]) == 1


SPEC = '''
def prompt(item, attempt, cores, last_error, workdir):
    return (f"Requisition: M-test - {item['id']}: {item['form']}\\n"
            f"kind={item['gap_kind']} attempt={attempt} error={last_error}")

def accept(item, result, workdir):
    if item["gap_kind"] == "boom":
        raise RuntimeError("cannot judge")
    if result["outcome"] == "fix" and not result.get("commit"):
        return ["fix without a commit"]
    return []

def dispatchable(ready, running):
    if any(r["gap_kind"] == "integrate" for r in running):
        return []
    return [r for r in ready if r["gap_kind"] != "integrate"] + [r for r in ready if r["gap_kind"] == "integrate"][:1]

def seed(add, items):
    have = {i["form"] for i in items}
    for rank, form in enumerate(["gap/seqs", "gap/maps"], 1):
        if form not in have:
            add(form, "step1", rank)
'''


class SpecQueueTest(unittest.TestCase):
    """kind spec: prompts, acceptance and seeding come from a file in another repository."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = Path(self.tmp.name)
        ppq.WORK = root / "items"
        self.spec = root / "other-repo" / "queue_spec.py"
        self.spec.parent.mkdir()
        self.spec.write_text(SPEC)
        self.db = ppq.connect(root / "q.sqlite")
        for k, v in (("kind", "spec"), ("spec", str(self.spec)), ("cores_per_item", "1"), ("target_cores", "1")):
            self.db.execute("insert or replace into config values(?,?)", (k, v))
        self.db.execute("insert into seats values('kimi-90','kimi',1)")
        self.ag = FakeAgency()
        self._getloadavg, ppq.os.getloadavg = ppq.os.getloadavg, lambda: (0.0,) * 3

    def tearDown(self):
        ppq.os.getloadavg = self._getloadavg

    def state(self, iid):
        return self.db.execute("select state, attempts, outcome from items where id=?", (iid,)).fetchone()

    def test_prompt_comes_from_the_spec_file(self):
        a = ppq.add_item(self.db, "gap/seqs", "step1", rank=1)
        ppq.tick(self.db, self.ag)
        self.assertTrue(self.ag.jobs["job-1"]["prompt"].startswith(f"Requisition: M-test - {a}: gap/seqs"))

    def test_dry_run_does_not_call_the_spec_prompt(self):
        marker = self.spec.parent / "prompted"
        self.spec.write_text(SPEC.replace("def prompt(item, attempt, cores, last_error, workdir):",
            "def prompt(item, attempt, cores, last_error, workdir):\n    open(%r, 'a').write('x')" % str(marker)))
        a = ppq.add_item(self.db, "gap/seqs", "step1", rank=1)
        log = ppq.tick(self.db, self.ag, dry=True)
        self.assertFalse(marker.exists())
        self.assertIn((a, "would dispatch to kimi-90"), log)
        ppq.tick(self.db, self.ag)
        self.assertTrue(marker.exists())

    def test_auto_seed_runs_the_spec_seed_on_a_tick(self):
        ppq.tick(self.db, self.ag, dry=True)
        self.assertEqual(self.db.execute("select count(*) from items").fetchone()[0], 0)
        ppq.tick(self.db, self.ag)  # auto_seed off by default
        self.assertEqual(self.db.execute("select count(*) from items").fetchone()[0], 0)
        self.db.execute("insert or replace into config values('auto_seed','1')")
        log = ppq.tick(self.db, self.ag)
        forms = {r[0] for r in self.db.execute("select form from items")}
        self.assertEqual(forms, {"gap/seqs", "gap/maps"})
        self.assertEqual(sum(1 for _, w in log if w == "seeded"), 2)

    def test_a_seed_that_asks_for_work_root_gets_the_queue_items_dir(self):
        self.spec.write_text(SPEC.replace("def seed(add, items):",
            "def seed(add, items, *, work_root):\n    add('root ' + str(work_root), 'step1')\n    return\n"
            "def _old_seed(add, items):"))
        ppq.spec_seed(self.db, ppq.load_spec(self.db))
        forms = {r[0] for r in self.db.execute("select form from items")}
        self.assertEqual(forms, {"root " + str(ppq.WORK)})

    def test_auto_seed_that_raises_does_not_stop_the_tick(self):
        a = ppq.add_item(self.db, "gap/seqs", "step1", rank=1)
        self.spec.write_text(SPEC.replace("def seed(add, items):", "def seed(add, items):\n    raise RuntimeError('census missing')"))
        self.db.execute("insert or replace into config values('auto_seed','1')")
        log = ppq.tick(self.db, self.ag)
        self.assertTrue(any("census missing" in w for _, w in log))
        self.assertEqual(self.state(a)[0], "running")

    def test_a_prompt_that_raises_holds_the_item_and_does_not_stop_the_tick(self):
        """A spec prompt() that cannot be built (Axolotl: "no currently eligible ... integration batch")
        must hold that item with the reason, not kill the tick: a raise rolled the whole tick back,
        so the same item was retried and raised every minute (2026-12-26)."""
        self.db.execute("insert or replace into config values('target_cores','2')")
        self.db.execute("insert into seats values('kimi-91','kimi',1)")
        self.spec.write_text(SPEC.replace("def prompt(item, attempt, cores, last_error, workdir):",
            "def prompt(item, attempt, cores, last_error, workdir):\n"
            "    if item['form'] == 'gap/bad':\n        raise ValueError('no eligible batch')"))
        bad = ppq.add_item(self.db, "gap/bad", "step1", rank=0)
        self.db.execute("update items set evidence='gate census: 2 new defects' where id=?", (bad,))
        good = ppq.add_item(self.db, "gap/seqs", "step1", rank=1)
        log = ppq.tick(self.db, self.ag)
        state, _, outcome = self.state(bad)
        self.assertEqual((state, outcome), ("held", "held"))
        self.assertIn("no eligible batch", self.db.execute("select evidence from items where id=?", (bad,)).fetchone()[0])
        self.assertTrue(any(i == bad and "no eligible batch" in w for i, w in log))
        self.assertIn("gate census: 2 new defects",
                      self.db.execute("select evidence from items where id=?", (bad,)).fetchone()[0])
        self.assertEqual(self.state(good)[0], "running")

    def test_spec_edits_apply_at_the_next_tick(self):
        ppq.add_item(self.db, "gap/seqs", "step1", rank=1)
        self.spec.write_text(SPEC.replace("Requisition: M-test", "Requisition: M-edited"))
        ppq.tick(self.db, self.ag)
        self.assertIn("M-edited", self.ag.jobs["job-1"]["prompt"])

    def test_refused_result_returns_with_its_reasons_then_holds(self):
        a = ppq.add_item(self.db, "gap/seqs", "step2", rank=1)
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(outcome="fix", branch="b", evidence="done"))
        ppq.tick(self.db, self.ag)                       # refused, and redispatched with the reason
        self.assertEqual(self.state(a)[1:], (1, "gate-failed"))
        self.assertIn("error=fix without a commit", self.ag.jobs["job-2"]["prompt"])
        self.ag.finish("job-2", result(outcome="fix", branch="b", evidence="done"))
        ppq.tick(self.db, self.ag)
        self.assertEqual(tuple(self.state(a)), ("held", 2, "gate-failed"))

    def test_accepted_fix_is_done(self):
        a = ppq.add_item(self.db, "gap/seqs", "step2", rank=1)
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(outcome="fix", branch="b", commit="abc", evidence="done"))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.state(a)[0], "done")

    def test_reopen_withdraws_fix_preserves_history_and_routes_reason(self):
        a = ppq.add_item(self.db, "gap/seqs", "step2", rank=1, selector="path/to/step2.md")
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(outcome="fix", branch="b", commit="abc", evidence="done"))
        ppq.tick(self.db, self.ag)
        with self.assertRaisesRegex(ValueError, "nonblank"):
            ppq.reopen_fix(self.db, a, " ")
        ppq.reopen_fix(self.db, a, "independent witness found a mismatch")
        self.assertEqual(tuple(self.state(a)), ("ready", 1, "reopened"))
        self.assertEqual(tuple(self.db.execute(
            "select selector, branch, commit_sha, review from items where id=?", (a,)).fetchone()),
            ("path/to/step2.md", None, None, 0))
        self.assertIn('"commit": "abc"', self.db.execute(
            "select result from runs where job_id='job-1'").fetchone()[0])
        with self.assertRaisesRegex(ValueError, "done fix"):
            ppq.reopen_fix(self.db, a, "again")
        ppq.tick(self.db, self.ag)
        self.assertIn("error=Operator reopened fix abc: independent witness found a mismatch",
                      self.ag.jobs["job-2"]["prompt"])
        self.assertEqual(tuple(self.state(a)), ("running", 1, "reopened"))
        self.ag.finish("job-2", result(outcome="fix", branch="b2", commit="def", evidence="replacement"))
        ppq.tick(self.db, self.ag)
        self.assertEqual(tuple(self.state(a)), ("done", 2, "fix"))
        self.assertEqual(self.db.execute("select evidence from items where id=?", (a,)).fetchone()[0],
                         "replacement")
        ppq.reopen_fix(self.db, a, "second mismatch")
        self.db.commit()
        # Reopen the database to check durability, including successive events.
        persisted = ppq.connect(Path(self.tmp.name) / "q.sqlite")
        try:
            events = persisted.execute("""select item_id, attempts, branch, commit_sha, reason
                                           from reopen_events order by id""").fetchall()
            self.assertEqual([tuple(row) for row in events], [
                (a, 1, "b", "abc", "independent witness found a mismatch"),
                (a, 2, "b2", "def", "second mismatch"),
            ])
        finally:
            persisted.close()

    def test_reopen_withdrawal_failure_rolls_back_event(self):
        a = ppq.add_item(self.db, "gap/seqs", "step2", rank=1)
        self.db.execute("update items set state='done', outcome='fix', commit_sha='abc' where id=?", (a,))
        self.db.commit()
        self.db.execute("""create trigger refuse_withdrawal before update on items
            when new.outcome='reopened' begin select raise(ignore); end""")
        with self.assertRaisesRegex(ValueError, "failed to withdraw fix"):
            ppq.reopen_fix(self.db, a, "reason")
        self.assertEqual(tuple(self.state(a)), ("done", 0, "fix"))
        self.assertEqual(self.db.execute("select count(*) from reopen_events").fetchone()[0], 0)

    def test_reopen_refuses_nonfix_and_unfinished_run(self):
        a = ppq.add_item(self.db, "gap/seqs", "step2", rank=1)
        self.db.execute("update items set state='done', outcome='false-positive' where id=?", (a,))
        with self.assertRaisesRegex(ValueError, "done fix"):
            ppq.reopen_fix(self.db, a, "reason")
        self.db.execute("update items set outcome='fix' where id=?", (a,))
        self.db.execute("insert into runs(item_id, started_at) values(?, 'now')", (a,))
        with self.assertRaisesRegex(ValueError, "unfinished run"):
            ppq.reopen_fix(self.db, a, "reason")
        self.assertEqual(tuple(self.state(a)), ("done", 0, "fix"))

    def test_ledger_resolves_configured_repo_and_distinguishes_unknown(self):
        repo = Path(self.tmp.name) / "ledger-repo"
        repo.mkdir()
        ppq._git(repo, "init", "-b", "master", check=True)
        ppq._git(repo, "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
                 "commit", "--allow-empty", "-m", "base", check=True)
        head = ppq._git(repo, "rev-parse", "HEAD", check=True).stdout.strip()
        self.db.executemany("insert into config values(?,?)", [("ledger_repo", str(repo)), ("base_ref", "master")])
        for form, sha in [("present", head), ("missing object", "0" * len(head))]:
            iid = ppq.add_item(self.db, form, "step2")
            self.db.execute("update items set state='done', outcome='fix', commit_sha=? where id=?", (sha, iid))
        out = io.StringIO()
        ppq.ledger(self.db, out)
        self.assertIn("in-base", out.getvalue())
        self.assertIn("UNKNOWN", out.getvalue())
        self.assertIn("0 not yet in base master, 1 ancestry unknown", out.getvalue())
        self.db.execute("update config set value='gone' where key='base_ref'")
        with self.assertRaisesRegex(ValueError, "cannot resolve ledger base"):
            ppq.ledger(self.db, io.StringIO())

    def test_ledger_shallow_negative_is_unknown_even_with_both_objects(self):
        repo = Path(self.tmp.name) / "ledger-shallow"
        repo.mkdir()
        ppq._git(repo, "init", "-b", "master", check=True)

        def commit(message):
            ppq._git(repo, "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
                     "commit", "--allow-empty", "-m", message, check=True)
            return ppq._git(repo, "rev-parse", "HEAD", check=True).stdout.strip()

        parent = commit("parent")
        base = commit("base")
        unmerged = commit("unmerged")
        ppq._git(repo, "branch", "ledger-base", base, check=True)
        self.db.execute("insert into config values('base_ref', 'ledger-base')")
        items = {}
        for form, sha in [("parent", parent), ("base", base), ("unmerged", unmerged)]:
            iid = items[form] = ppq.add_item(self.db, form, "step2")
            self.db.execute("update items set state='done', outcome='fix', commit_sha=? where id=?", (sha, iid))

        out = io.StringIO()
        ppq.ledger(self.db, out, repo)
        self.assertIn(f"{items['parent']} in-base", out.getvalue())
        self.assertIn(f"{items['unmerged']} PENDING", out.getvalue())
        self.assertIn("3 fixes, 1 not yet in base ledger-base", out.getvalue())

        # Retain the parent object, but cut off traversal past the base.
        (repo / ".git" / "shallow").write_text(base + "\n")
        ppq._git(repo, "cat-file", "-e", f"{parent}^{{commit}}", check=True)
        self.assertEqual(ppq._git(repo, "merge-base", "--is-ancestor", parent, base).returncode, 1)
        out = io.StringIO()
        ppq.ledger(self.db, out, repo)
        self.assertIn(f"{items['parent']} UNKNOWN", out.getvalue())
        self.assertIn(f"{items['base']} in-base", out.getvalue())
        self.assertNotIn("PENDING", out.getvalue())
        self.assertIn("3 fixes, 0 not yet in base ledger-base, 2 ancestry unknown", out.getvalue())

    def test_review_verdicts_finish_the_item_with_their_outcome(self):
        for i, verdict in enumerate(("approved", "refused"), 1):
            a = ppq.add_item(self.db, f"review g{i}", "review", rank=1)
            ppq.tick(self.db, self.ag)
            self.ag.finish(f"job-{i}", result(outcome=verdict, evidence="checked the plant"))
            ppq.tick(self.db, self.ag)
            self.assertEqual(tuple(self.state(a)), ("done", 1, verdict))

    def test_a_spec_that_raises_does_not_accept(self):
        a = ppq.add_item(self.db, "gap/x", "boom", rank=1)
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(outcome="fix", branch="b", commit="abc", evidence="done"))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.state(a)[2], "gate-failed")

    def test_children_take_the_kind_they_name_and_are_not_bundled(self):
        a = ppq.add_item(self.db, "gap/seqs", "step1", rank=1)
        ppq.tick(self.db, self.ag)
        self.ag.finish("job-1", result(outcome="split", evidence="cause found", children=[
            {"form": "gap/seqs: step 2", "kind": "step2", "selector": "items/x/step2.md"}]))
        ppq.tick(self.db, self.ag)
        kid = self.db.execute("select gap_kind, state from items where parent=?", (a,)).fetchall()
        self.assertEqual([tuple(k) for k in kid], [("step2", "running")])
        self.assertIn("kind=step2", self.ag.jobs["job-2"]["prompt"])

    def test_dispatchable_holds_work_while_an_integration_runs(self):
        self.db.execute("insert into seats values('kimi-91','kimi',1)")
        self.db.execute("insert or replace into config values('target_cores','2')")
        i = ppq.add_item(self.db, "integrate batch", "integrate", rank=0)
        ppq.add_item(self.db, "gap/seqs", "step2", rank=1)
        self.db.execute("update items set state='running' where id=?", (i,))
        ppq.tick(self.db, self.ag)
        self.assertEqual(self.ag.n, 0)

    def test_requeue_note_keeps_a_json_selector_parseable(self):
        self.spec.write_text(SPEC.replace("def prompt(item, attempt, cores, last_error, workdir):",
            "def prompt(item, attempt, cores, last_error, workdir):\n"
            "    if item['gap_kind'] == 'review':\n"
            "        sel = __import__('json').loads(item['selector'])\n"
            "        return 'Requisition: M-test - review ' + sel['commit'] + ' note=' + sel['operator_note']"))
        r = ppq.add_item(self.db, "review gX", "review", rank=0, selector='{"commit": "abc"}')
        t = ppq.add_item(self.db, "gap/seqs", "step1", rank=1)
        self.db.execute("update items set state='held' where id in (?,?)", (r, t))
        self.db.commit()
        path = str(Path(self.tmp.name) / "q.sqlite")
        ppq.main(["--db", path, "requeue", r, "--why", "base moved"])
        ppq.main(["--db", path, "requeue", t, "--why", "retry"])
        db = ppq.connect(Path(path))
        sel = json.loads(db.execute("select selector from items where id=?", (r,)).fetchone()[0])
        self.assertEqual(sel, {"commit": "abc", "operator_note": "Operator note (requeue): base moved"})
        self.assertTrue(db.execute("select selector from items where id=?", (t,)).fetchone()[0]
                        .endswith("\nOperator note (requeue): retry"))  # plain text: appended as before
        ppq.tick(db, self.ag)
        self.assertEqual(self.ag.jobs["job-1"]["prompt"],
                         "Requisition: M-test - review abc note=Operator note (requeue): base moved")

    def test_review_is_not_dispatched_to_the_fix_author(self):
        fix = ppq.add_item(self.db, "gap/seqs", "step2", rank=1)
        self.db.execute("update items set state='done', outcome='fix' where id=?", (fix,))
        self.db.execute("insert into runs(item_id, seat, provider, job_id, started_at, finished_at, result) "
                        "values(?, 'kimi-90', 'kimi', 'job-0', '2026-12-27', '2026-12-27', ?)",
                        (fix, result(outcome="fix", branch="b", commit="abc", evidence="done")))
        rev = ppq.add_item(self.db, f"review {fix}", "review", rank=0, parent=fix)
        ppq.tick(self.db, self.ag)                 # only the author's seat is free: wait
        self.assertEqual((self.ag.n, self.state(rev)[0]), (0, "ready"))
        self.db.execute("insert into seats values('kimi-91','kimi',1)")
        ppq.tick(self.db, self.ag)
        self.assertEqual((self.ag.n, self.ag.jobs["job-1"]["seat"]), (1, "kimi-91"))

    def test_spec_seed_adds_live_items_once(self):
        self.db.commit()
        ppq.main(["--db", str(Path(self.tmp.name) / "q.sqlite"), "spec-seed"])
        ppq.main(["--db", str(Path(self.tmp.name) / "q.sqlite"), "spec-seed"])
        forms = sorted(r[0] for r in ppq.connect(Path(self.tmp.name) / "q.sqlite").execute("select form from items"))
        self.assertEqual(forms, ["gap/maps", "gap/seqs"])

    def test_relative_spec_path_is_refused(self):
        self.db.execute("insert or replace into config values('spec','queue_spec.py')")
        with self.assertRaises(SystemExit):
            ppq.load_spec(self.db)


class SeedGenerationTest(unittest.TestCase):
    """A finished form can be seeded again as a new generation; a live one is not duplicated."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.db = ppq.connect(Path(self.tmp.name) / "q.sqlite")

    def test_live_form_is_not_added_again(self):
        first = ppq.seed_item(self.db, "gap :gap/maps", "step1", 1)
        self.assertIsNotNone(first)
        self.assertIsNone(ppq.seed_item(self.db, "gap :gap/maps", "step1", 1))
        self.db.execute("update items set state='held' where id=?", (first,))
        self.assertIsNone(ppq.seed_item(self.db, "gap :gap/maps", "step1", 1))

    def test_finished_form_gets_a_new_generation_and_keeps_its_history(self):
        first = ppq.seed_item(self.db, "gap :gap/maps", "step1", 1)
        child = ppq.add_item(self.db, "gap :gap/maps: step 2", "step2", parent=first)
        self.db.execute("update items set state='split' where id=?", (first,))
        self.db.execute("update items set state='done' where id=?", (child,))
        second = ppq.seed_item(self.db, "gap :gap/maps", "step1", 1)
        self.assertNotIn(second, (None, first))
        rows = self.db.execute("select id, form, state from items where form='gap :gap/maps' order by created_at").fetchall()
        self.assertEqual([(r["id"], r["state"]) for r in rows], [(first, "split"), (second, "ready")])
        self.assertEqual(self.db.execute("select parent from items where id=?", (child,)).fetchone()[0], first)
        self.db.execute("update items set state='cancelled' where id=?", (second,))
        third = ppq.seed_item(self.db, "gap :gap/maps", "step1", 1)
        self.assertNotIn(third, (None, first, second))
