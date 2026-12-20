import copy
import hashlib
import importlib.util
import io
import json
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


gate = load("prose_to_hole_gate", ROOT / "scripts/prose_to_hole_gate.py")
v2 = load("prose_to_hole_v2", ROOT / "scripts/prose_to_hole_v2.py")

DATA = b"# M-demo\n\nExact cited words are here.\n"
ADAPTER = {key: "test" for key in ("queue", "item", "seat", "job", "model", "code_rev",
                                           "prompt_digest", "raw_result_digest")}


class FinalizeTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.code = Path(self.tmp.name)
        self._make_repo("futon3c", {
            "scripts/prose_to_hole_gate.py": (ROOT / "scripts/prose_to_hole_gate.py").read_bytes(),
            "holes/excursions/right-action-combiners/futon-account/check.hz":
                (gate.ACCOUNT / "check.hz").read_bytes()})
        self.repo = self._make_repo("r", {"holes/M-demo.md": DATA})
        self.draft = self._draft("r/holes/M-demo.md")

    def tearDown(self):
        self.tmp.cleanup()

    def _make_repo(self, name, files):
        repo = self.code / name
        repo.mkdir()
        subprocess.run(["git", "init", "-q", str(repo)], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.name", "Finalizer Test"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.email", "test@example.test"], check=True)
        for path, data in files.items():
            target = repo / path
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(data)
        subprocess.run(["git", "-C", str(repo), "add", "."], check=True)
        subprocess.run(["git", "-C", str(repo), "commit", "-qm", "fixture"], check=True)
        return repo

    def _draft(self, path, excerpt="Exact cited words are here."):
        return {"entry": {"subject": "mission:M-demo", "scope": "test", "material": [],
                          "judgments": [], "receipts": [], "residuals": [{
                              "id": "R1", "lens": "AIF", "facet": "observation",
                              "kind": "evidence", "close_with": "",
                              "question": "Which evidence demonstrates the completed change?",
                              "next_operation": "Run the evidence check",
                              "completion_predicate": "The evidence check passes"}]},
                "cites": {"R1": {"path": path, "lines": [3, 3],
                                   "sha256": hashlib.sha256(DATA).hexdigest(),
                                   "excerpt": excerpt, "reading": "a stated evidence need",
                                   "hole": "value-missing"}}}

    def finalize(self):
        return v2.finalize(self.draft, ADAPTER, code=self.code)

    def test_two_residuals_on_one_excerpt_get_distinct_keys(self):
        import copy as _c
        second = _c.deepcopy(self.draft["entry"]["residuals"][0]); second["id"] = "R2"
        second["question"] = "Whose maintenance keeps the completed change working?"
        self.draft["entry"]["residuals"].append(second)
        self.draft["cites"]["R2"] = _c.deepcopy(self.draft["cites"]["R1"])
        record = self.finalize()[0]
        keys = [r["residual_key"] for r in record["entry"]["residuals"]]
        self.assertEqual(len(set(keys)), 2)
        self.assertEqual(gate.check_v2(record, code=self.code), [])

    def test_judged_required_operator_on_value_missing_stands(self):
        r = self.draft["entry"]["residuals"][0]
        del r["next_operation"], r["completion_predicate"]
        r["actionability"], r["resolver"] = "required-operator", "operator"
        record = self.finalize()[0]
        self.assertEqual(record["entry"]["residuals"][0]["actionability"], "required-operator")

    def test_finalize_output_passes_gate(self):
        records = self.finalize()
        self.assertEqual(len(records), 1)
        self.assertEqual(gate.check_v2(records[0], code=self.code), [])
        self.assertEqual(records[0]["cites"]["R1"]["anchor"], "M-demo")

    def test_dirty_source_raises(self):
        (self.repo / "holes/M-demo.md").write_bytes(DATA + b"dirty\n")
        with self.assertRaisesRegex(ValueError, "dirty or uncommitted"):
            self.finalize()

    def test_whitespace_normalized_excerpt_becomes_exact_bytes(self):
        self.draft["cites"]["R1"]["excerpt"] = "Exact   cited words\nare here."
        record = self.finalize()[0]
        self.assertEqual(record["cites"]["R1"]["excerpt"], "Exact cited words are here.")
        self.assertEqual(gate.check_v2(record, code=self.code), [])

    def test_unplaceable_excerpt_raises_with_residual(self):
        self.draft["cites"]["R1"]["excerpt"] = "words not present"
        with self.assertRaisesRegex(ValueError, "R1: excerpt cannot be placed uniquely"):
            self.finalize()

    def test_two_sources_produce_two_records(self):
        self._make_repo("s", {"holes/M-demo.md": DATA})
        second = copy.deepcopy(self.draft["entry"]["residuals"][0])
        second["id"] = "R2"
        self.draft["entry"]["residuals"].append(second)
        self.draft["cites"]["R2"] = copy.deepcopy(self.draft["cites"]["R1"])
        self.draft["cites"]["R2"]["path"] = "s/holes/M-demo.md"
        records = self.finalize()
        self.assertEqual({r["source"]["path"] for r in records},
                         {"r/holes/M-demo.md", "s/holes/M-demo.md"})
        self.assertTrue(all(not gate.check_v2(r, code=self.code) for r in records))

    def test_supporting_document_gets_doc_subject_linked_to_mission(self):
        self._make_repo("d", {"docs/notes.md": DATA})
        second = copy.deepcopy(self.draft["entry"]["residuals"][0]); second["id"] = "R2"
        self.draft["entry"]["residuals"].append(second)
        self.draft["cites"]["R2"] = copy.deepcopy(self.draft["cites"]["R1"])
        self.draft["cites"]["R2"]["path"] = "d/docs/notes.md"
        by_path = {r["source"]["path"]: r for r in self.finalize()}
        doc = by_path["d/docs/notes.md"]
        self.assertEqual(doc["subject_id"], "doc:d/docs/notes.md")
        self.assertEqual(doc["derived_for"], ["mission:M-demo"])
        self.assertEqual(by_path["r/holes/M-demo.md"]["subject_id"], "mission:M-demo")
        self.assertEqual(gate.check_v2(doc, code=self.code), [])
        doc["subject_id"] = "doc:elsewhere.md"; doc["receipt_digest"] = gate._canonical_digest(doc)
        self.assertTrue(any("doc subject_id" in e for e in gate.check_v2(doc, code=self.code)))

    def test_keys_do_not_depend_on_residual_order(self):
        second = copy.deepcopy(self.draft["entry"]["residuals"][0]); second["id"] = "R0"
        second["question"] = "Who maintains the completed change afterwards?"
        self.draft["entry"]["residuals"].append(second)
        self.draft["cites"]["R0"] = copy.deepcopy(self.draft["cites"]["R1"])
        keys = lambda rec: {r["id"]: r["residual_key"] for r in rec["entry"]["residuals"]}
        first = keys(self.finalize()[0])
        self.draft["entry"]["residuals"].reverse()
        self.assertEqual(first, keys(self.finalize()[0]))

    def test_backfill_defaults_are_preparation_and_record_parent(self):
        r = self.draft["entry"]["residuals"][0]
        del r["next_operation"], r["completion_predicate"]
        self.draft["cites"]["R1"]["hole"] = "want-unknown"
        r["question"] = "Which acceptance bar does the author intend for this change?"
        parent = {"path": "/x/record.json", "sha256": "a" * 64}
        rec = v2.backfill(self.draft, ADAPTER, code=self.code, parent=parent)[0]
        res = rec["entry"]["residuals"][0]
        self.assertEqual((res["resolver"], res["actionability"]), ("operator", "preparation"))
        self.assertIn("resolver", res["defaulted"])
        self.assertEqual(rec["parent_v1"], parent)
        self.assertEqual(gate.check_v2(rec, code=self.code), [])
        rec["parent_v1"] = {"path": "/x"}; rec["receipt_digest"] = gate._canonical_digest(rec)
        self.assertTrue(any("parent_v1" in e for e in gate.check_v2(rec, code=self.code)))

    def test_worker_field_defaults(self):
        first = self.draft["entry"]["residuals"][0]
        first.pop("next_operation"); first.pop("completion_predicate")
        first["checklist_links"] = [{"path": "r/holes/M-demo.md", "line": 3}]
        second = copy.deepcopy(first); second["id"] = "R2"
        second["question"] = "Who has authority to clarify this requirement?"
        self.draft["entry"]["residuals"].append(second)
        cite = copy.deepcopy(self.draft["cites"]["R1"])
        cite["hole"] = "want-unknown"
        self.draft["cites"]["R2"] = cite
        record = self.finalize()[0]
        residuals = {r["id"]: r for r in record["entry"]["residuals"]}
        self.assertEqual(residuals["R1"]["actionability"], "preparation")
        self.assertEqual(residuals["R2"]["actionability"], "required-operator")
        self.assertEqual(residuals["R2"]["resolver"], "operator")
        self.assertEqual(residuals["R1"]["lineage_id"], "mission:M-demo#R1")
        self.assertEqual(residuals["R1"]["checklist_links"][0]["commit"],
                         subprocess.check_output(
                             ["git", "-C", str(self.repo), "rev-parse", "HEAD"], text=True).strip())
        self.assertEqual(gate.check_v2(record, code=self.code), [])

    def test_new_run_requires_judged_want_unknown_resolver(self):
        self.draft["cites"]["R1"]["hole"] = "want-unknown"
        with self.assertRaisesRegex(ValueError, "R1: want-unknown requires a judged resolver"):
            v2.finalize(self.draft, ADAPTER, code=self.code, require_judged=True)
        self.draft["entry"]["residuals"][0]["resolver"] = "source-author"
        record = v2.finalize(self.draft, ADAPTER, code=self.code, require_judged=True)[0]
        self.assertEqual(record["entry"]["residuals"][0]["resolver"], "source-author")

    def test_backfill_finds_old_commit_after_source_changes(self):
        old_sha = hashlib.sha256(DATA).hexdigest()
        (self.repo / "holes/M-demo.md").write_bytes(b"# M-demo\n\nChanged source.\n")
        subprocess.run(["git", "-C", str(self.repo), "add", "holes/M-demo.md"], check=True)
        subprocess.run(["git", "-C", str(self.repo), "commit", "-qm", "change source"], check=True)
        self.draft["cites"]["R1"]["sha256"] = old_sha
        record = v2.backfill(self.draft, ADAPTER, code=self.code)[0]
        self.assertEqual(record["source"]["provenance"], "committed")
        self.assertEqual(record["checker"]["verdict"], "proposal-valid")
        self.assertEqual(gate.check_v2(record, code=self.code), [])

    def test_backfill_without_blob_is_sha_only_historical(self):
        self.draft["cites"]["R1"]["sha256"] = "0" * 64
        record = v2.backfill(self.draft, ADAPTER, code=self.code)[0]
        self.assertEqual(record["source"]["provenance"], "sha-only")
        self.assertEqual(record["checker"]["verdict"], "historical")
        self.assertEqual(record["entry"]["residuals"][0]["defaulted"],
                         ["lineage_id", "actionability"])
        self.assertEqual(gate.check_v2(record, code=self.code), [])

    def test_backfill_found_blob_with_unplaceable_excerpt_is_unplaced(self):
        self.draft["cites"]["R1"]["excerpt"] = "not in the historical blob"
        record = v2.backfill(self.draft, ADAPTER, code=self.code)[0]
        self.assertEqual(record["source"]["provenance"], "unplaced")
        self.assertEqual(record["checker"]["verdict"], "historical")
        self.assertEqual(gate.check_v2(record, code=self.code), [])

    def test_backfill_dir_writes_v2_and_summary_without_rewriting_v1(self):
        items = self.code / "items"
        item = items / "g1"; item.mkdir(parents=True)
        gold = copy.deepcopy(json.loads((gate.ACCOUNT / "account.json").read_text())[0])
        residual = copy.deepcopy(gold["residuals"][0])
        gold["subject"] = "mission:M-demo"
        gold["residuals"] = [residual]
        self.draft["entry"] = gold
        self.draft["cites"] = {residual["id"]: self.draft["cites"]["R1"]}
        original = json.dumps(self.draft, indent=2) + "\n"
        (item / "record.json").write_text(original)
        output = io.StringIO()
        totals = v2.backfill_dir(items, code=self.code, out=output)
        self.assertEqual(totals["passed"], 1, output.getvalue())
        self.assertEqual(totals["committed"], 1)
        self.assertTrue((item / "v2/record-1.json").is_file())
        self.assertEqual((item / "record.json").read_text(), original)
        self.assertIn("g1 records=1 provenance=committed:1 verdict=proposal-valid:1 PASS",
                      output.getvalue())
        self.assertIn("TOTAL items=1 records=1 committed=1", output.getvalue())


if __name__ == "__main__":
    unittest.main()
