import contextlib, copy, hashlib, importlib.util, io, json, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("gate", ROOT / "scripts/prose_to_hole_gate.py")
gate = importlib.util.module_from_spec(spec); spec.loader.exec_module(gate)
GOLD = json.loads((gate.ACCOUNT / "account.json").read_text())[0]  # Q01/Q04 Inbox Zero

SOURCE = "# Inbox Zero\n\nWe want maintainers to stop losing work.\nThe gate checks status and age.\n"


class GateTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(); self.code = Path(self.tmp.name)
        (self.code / "r").mkdir(); (self.code / "r/doc.md").write_text(SOURCE)
        sha = hashlib.sha256(SOURCE.encode()).hexdigest()
        self.rec = {"entry": copy.deepcopy(GOLD), "cites": {
            r["id"]: {"path": "r/doc.md", "lines": [3, 4], "sha256": sha,
                      "excerpt": "We want maintainers to stop losing work.",
                      "reading": "the stated want is no lost work", "hole": "value-missing"}
            for r in GOLD["residuals"]}}

    def errs(self):
        return gate.check_cites(self.rec, code=self.code)

    def test_good_citations_pass(self):
        self.assertEqual(self.errs(), [])

    def test_stale_digest_fails(self):
        (self.code / "r/doc.md").write_text(SOURCE + "edited\n")
        self.assertTrue(any("sha256" in e for e in self.errs()))

    def test_excerpt_not_at_those_lines_fails(self):
        self.rec["cites"]["IZ-route"]["lines"] = [1, 2]
        self.assertTrue(any("IZ-route: excerpt" in e for e in self.errs()))

    def test_paraphrased_excerpt_fails(self):
        self.rec["cites"]["IZ-route"]["excerpt"] = "Maintainers should not lose work."
        self.assertTrue(any("IZ-route: excerpt" in e for e in self.errs()))

    def test_question_restating_the_want_fails(self):
        self.rec["entry"]["residuals"][0]["question"] = "we want maintainers to stop losing work"
        self.assertTrue(any("restates" in e for e in self.errs()))

    def test_want_unknown_may_restate(self):
        self.rec["entry"]["residuals"][0]["question"] = "we want maintainers to stop losing work"
        self.rec["cites"]["IZ-route"]["hole"] = "want-unknown"
        self.assertEqual(self.errs(), [])

    def test_missing_citation_and_unknown_hole_fail(self):
        del self.rec["cites"]["IZ-effort"]
        self.rec["cites"]["IZ-route"]["hole"] = "todo"
        e = self.errs()
        self.assertTrue(any("IZ-effort: no citation" in x for x in e))
        self.assertTrue(any("IZ-route: hole" in x for x in e))

    @unittest.skipUnless((gate.HAZEL / "demo/hazel_room.py").exists(), "needs ~/hazel")
    def test_hazel_admits_gold_and_refuses_bad_facet(self):
        self.assertEqual(gate.check_hazel(GOLD), [])
        bad = copy.deepcopy(GOLD); bad["residuals"][0]["facet"] = "vibes"
        self.assertTrue(any("invalid-residual-facet" in p for p in gate.check_hazel(bad)))


class GateV2Test(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(); self.code = Path(self.tmp.name)
        self.repo = self.code / "r"; (self.repo / "holes").mkdir(parents=True)
        self.data = b"# Mission\n\nExact cited words.\nAnother line.\n"
        (self.repo / "holes/M-demo.md").write_bytes(self.data)
        subprocess.run(["git", "init", "-q", str(self.repo)], check=True)
        subprocess.run(["git", "-C", str(self.repo), "config", "user.name", "Gate Test"], check=True)
        subprocess.run(["git", "-C", str(self.repo), "config", "user.email", "gate@example.test"], check=True)
        subprocess.run(["git", "-C", str(self.repo), "add", "holes/M-demo.md"], check=True)
        subprocess.run(["git", "-C", str(self.repo), "commit", "-qm", "source"], check=True)
        commit = self.git("rev-parse", "HEAD")
        blob = self.git("rev-parse", "HEAD:holes/M-demo.md")
        start = self.data.index(b"Exact cited words.")
        end = start + len(b"Exact cited words.")
        residual = copy.deepcopy(GOLD["residuals"][0])
        residual.update({"residual_key": "", "lineage_id": "lineage-1",
                         "actionability": "advanceable", "resolver": "agent",
                         "question": "Which implementation evidence closes this requirement?",
                         "next_operation": "Run the named implementation check",
                         "completion_predicate": "The check records a passing result"})
        cite = {"anchor": "Mission", "hole": "value-missing", "occurrence": 0,
                "span": {"lines": [3, 3], "bytes": [start, end]},
                "excerpt": "Exact cited words.", "reading": "a concrete requirement"}
        residual["residual_key"] = self.key(cite, residual)
        self.rec = {
            "schema": "prose-to-hole/2", "vocab_version": "prose-to-hole-vocab/1",
            "subject_id": "mission:M-demo", "observed_at": "2026-12-19T12:34:56Z",
            "standing": "proposed",
            "source": {"path": "r/holes/M-demo.md", "sha256": hashlib.sha256(self.data).hexdigest(),
                       "git_blob": blob, "commit": commit, "encoding": "utf-8", "newline": "lf",
                       "provenance": "committed"},
            "adapter": {k: "x" for k in ("queue", "item", "seat", "job", "model", "code_rev",
                                                "prompt_digest", "raw_result_digest")},
            "checker": {"gate_sha256": "x", "gate_commit": "x", "hazel_check_sha256": "x",
                        "verdict": "proposal-valid"},
            "entry": copy.deepcopy(GOLD), "cites": {residual["id"]: cite}}
        self.rec["entry"]["residuals"] = [residual]
        self.seal()

    def tearDown(self):
        self.tmp.cleanup()

    def git(self, *args):
        return subprocess.check_output(["git", "-C", str(self.repo), *args], text=True).strip()

    def key(self, cite, residual):
        excerpt_sha = hashlib.sha256(cite["excerpt"].encode()).hexdigest()
        value = "|".join(["mission:M-demo", "r/holes/M-demo.md", cite["anchor"],
                          cite["hole"], excerpt_sha, str(cite["occurrence"])])
        return hashlib.sha256(value.encode()).hexdigest()[:16]

    def seal(self):
        self.rec["receipt_digest"] = gate._canonical_digest(self.rec)

    def errs(self):
        return gate.check_v2(self.rec, code=self.code)

    def test_good_v2_record_passes(self):
        self.assertEqual(self.errs(), [])

    def test_v1_record_still_uses_v1_gate(self):
        old = {"entry": copy.deepcopy(GOLD), "cites": {}}
        self.assertNotIn("record.schema", " ".join(gate.gate(old)))

    def test_v2_header_types_and_observed_at_are_required(self):
        self.rec["adapter"]["model"] = 4
        self.rec["observed_at"] = "2026-12-19T12:34:56+00:00"
        self.seal()
        e = self.errs()
        self.assertTrue(any("adapter.model" in x for x in e))
        self.assertTrue(any("observed_at" in x for x in e))

    def test_v2_receipt_rejects_float_and_noncanonical_digest(self):
        self.rec["priority"] = 1.5
        self.assertTrue(any("floats" in x for x in self.errs()))
        del self.rec["priority"]
        self.rec["receipt_digest"] = "0" * 64
        self.assertTrue(any("canonical JSON" in x for x in self.errs()))

    def test_v3_commit_path_blob_and_blob_sha_are_checked_by_git(self):
        good_blob = self.rec["source"]["git_blob"]
        self.rec["source"]["git_blob"] = "0" * 40
        self.seal()
        self.assertTrue(any("committed source" in x or "resolve" in x for x in self.errs()))
        self.rec["source"]["git_blob"] = good_blob
        self.rec["source"]["sha256"] = "0" * 64
        self.seal()
        self.assertTrue(any("source.sha256" in x for x in self.errs()))

    def test_v3_backfill_provenance_is_historical_only(self):
        self.rec["source"]["provenance"] = "sha-only"
        self.seal()
        self.assertTrue(any("historical" in x for x in self.errs()))
        self.rec["checker"]["verdict"] = "historical"
        self.seal()
        self.assertEqual(self.errs(), [])

    def test_v4_exact_excerpt_and_span_inside_lines_are_checked(self):
        cite = next(iter(self.rec["cites"].values()))
        cite["span"]["bytes"] = [0, len(b"# Mission")]
        self.seal()
        e = self.errs()
        self.assertTrue(any("inside cited lines" in x for x in e))
        self.assertTrue(any("exact cited bytes" in x for x in e))

    def test_v5_residual_key_uniqueness_recomputation_and_lineage(self):
        residual = self.rec["entry"]["residuals"][0]
        residual["residual_key"] = "0" * 16
        residual["lineage_id"] = ""
        duplicate = copy.deepcopy(residual); duplicate["id"] = "duplicate"
        self.rec["entry"]["residuals"].append(duplicate)
        self.rec["cites"]["duplicate"] = copy.deepcopy(next(iter(self.rec["cites"].values())))
        self.seal()
        e = self.errs()
        self.assertTrue(any("does not recompute" in x for x in e))
        self.assertTrue(any("lineage_id" in x for x in e))
        self.assertTrue(any("duplicate residual_key" in x for x in e))

    def test_v6_want_unknown_resolver_and_advanceable_bounds_are_required(self):
        residual = self.rec["entry"]["residuals"][0]
        cite = next(iter(self.rec["cites"].values()))
        residual["next_operation"] = ""
        self.seal()
        self.assertTrue(any("advanceable requires" in x for x in self.errs()))
        residual["next_operation"] = "Run the named implementation check"
        cite["hole"] = "want-unknown"
        residual.pop("resolver")
        residual["residual_key"] = self.key(cite, residual)
        self.seal()
        self.assertTrue(any("want-unknown requires resolver" in x for x in self.errs()))

    def test_v6_resolver_actionability_question_and_checklist_are_checked(self):
        residual = self.rec["entry"]["residuals"][0]
        cite = next(iter(self.rec["cites"].values()))
        cite["hole"] = "want-unknown"
        residual["resolver"] = "source-author"
        residual["actionability"] = "required-operator"
        residual["question"] = cite["excerpt"]
        residual["checklist_links"] = [{"path": "check.md", "commit": "abc"}]
        residual["residual_key"] = self.key(cite, residual)
        self.seal()
        e = self.errs()
        self.assertTrue(any("requires resolver operator" in x for x in e))
        self.assertTrue(any("restates" in x for x in e))
        self.assertTrue(any("checklist_links" in x for x in e))

    def test_v7_mission_subject_must_match_source_filename(self):
        self.rec["subject_id"] = "mission:M-other"
        self.seal()
        self.assertTrue(any("subject_id" in x for x in self.errs()))

    def test_v8_unknown_vocabulary_and_enum_values_fail(self):
        self.rec["vocab_version"] = "prose-to-hole-vocab/99"
        self.seal()
        self.assertTrue(any("unknown vocab_version" in x for x in self.errs()))
        self.rec["vocab_version"] = "prose-to-hole-vocab/1"
        self.rec["entry"]["residuals"][0]["actionability"] = "soon"
        self.rec["standing"] = "admitted"
        self.seal()
        e = self.errs()
        self.assertTrue(any("actionability" in x for x in e))
        self.assertTrue(any("standing" in x for x in e))

    def test_v3_committed_record_cannot_declare_itself_historical(self):
        self.rec["checker"]["verdict"] = "historical"; self.seal()
        self.assertTrue(any("requires verdict proposal-valid" in e for e in self.errs()))

    def test_whole_gate_passes_v2_record_through_hazel(self):
        # check_v2 alone skipped Hazel; the v2 residual fields once made every real record fail there
        self.assertEqual(gate.gate(self.rec, code=self.code), [])

    def test_v9_supersedes_shape_is_checked(self):
        self.rec["entry"]["residuals"][0]["supersedes"] = {
            "residual_key": "bad", "receipt_digest": "bad"}
        self.seal()
        self.assertTrue(any("supersedes" in x for x in self.errs()))

    def test_v10_pass_output_names_proposal_valid(self):
        record_path = self.code / "record.json"
        record_path.write_text(json.dumps(self.rec))
        old_check_v2, old_hazel = gate.check_v2, gate.check_hazel
        try:
            gate.check_v2 = lambda record, code=None: []
            gate.check_hazel = lambda entry: []
            output = io.StringIO()
            with contextlib.redirect_stdout(output):
                self.assertEqual(gate.main([str(record_path)]), 0)
            self.assertIn("PASS proposal-valid", output.getvalue())
            self.assertNotIn("admitted", output.getvalue())
            self.assertNotIn("actionable", output.getvalue())
        finally:
            gate.check_v2, gate.check_hazel = old_check_v2, old_hazel


if __name__ == "__main__":
    unittest.main()
