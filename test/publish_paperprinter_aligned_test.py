import csv
import hashlib
import importlib.util
import json
import re
import shutil
import sys
import tempfile
import unittest
from argparse import Namespace
from pathlib import Path
from unittest import mock

SCRIPT = Path(__file__).parents[1] / "scripts" / "publish_paperprinter_aligned.py"
SPEC = importlib.util.spec_from_file_location("publisher", SCRIPT)
publisher = importlib.util.module_from_spec(SPEC)
sys.path.insert(0, str(SCRIPT.parent))
try:
    SPEC.loader.exec_module(publisher)
finally:
    sys.path.pop(0)

REAL = Path("/home/joe/storage/paperprinter-aligned/full-run-ea428664a")
STATE = Path("/home/joe/code/futon3c/holes/excursions/paperprinter-alignment-state.tsv")


class PublisherTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.artifacts = self.root / "artifacts"
        (self.artifacts / "source").mkdir(parents=True)
        (self.artifacts / "html").mkdir()
        shutil.copy2(REAL / "source/b97A01-run.md", self.artifacts / "source")
        self.manifest = self.root / "manifest.txt"
        shutil.copy2(REAL / "completed-449.txt", self.manifest)
        self.state = self.root / "state.tsv"
        shutil.copy2(STATE, self.state)
        with self.state.open(newline="") as stream:
            state_rows = list(csv.DictReader(stream, delimiter="\t"))
        self.accepted_rows = [row for row in state_rows if row["set"] == "accepted"]
        for row in self.accepted_rows:
            receipt = self.artifacts / row["receipt_path"]
            receipt.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(REAL / row["receipt_path"], receipt)
            shutil.copy2(REAL / "html" / f"{row['page']}.html",
                         self.artifacts / "html" / f"{row['page']}.html")

    def tearDown(self):
        self.temp.cleanup()

    def pages(self):
        return publisher.load_manifest(self.manifest)

    def real_index_fixture(self):
        pages = publisher.load_manifest(REAL / "completed-449.txt")
        states = publisher.load_state(STATE, pages, REAL)
        rows = publisher.classify(pages, states, REAL)
        counts = {key: sum(row["evidence"] == key for row in rows)
                  for key in ("accepted", "legacy-completed", "preview", "pending")}
        receipt = {
            "counts": counts,
            "claims": {row["page"]: [row["evidence"], row["workflow"]] for row in rows},
        }
        return publisher.render_index(rows, "fixture", counts), receipt

    def rewrite_accepted(self, **changes):
        with self.state.open(newline="") as stream:
            rows = list(csv.DictReader(stream, delimiter="\t"))
        rows[0].update(changes)
        with self.state.open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=publisher.STATE_FIELDS, delimiter="\t", lineterminator="\n")
            writer.writeheader()
            writer.writerows(rows)

    def add_state_row(self, row):
        with self.state.open(newline="") as stream:
            rows = list(csv.DictReader(stream, delimiter="\t"))
        rows.append(row)
        with self.state.open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=publisher.STATE_FIELDS, delimiter="\t", lineterminator="\n")
            writer.writeheader()
            writer.writerows(rows)

    def test_real_suppliers_partition_exactly(self):
        pages = publisher.load_manifest(REAL / "completed-449.txt")
        states = publisher.load_state(STATE, pages, REAL)
        rows = publisher.classify(pages, states, REAL)
        self.assertEqual({"accepted": 3, "legacy-completed": 220, "preview": 0, "pending": 226},
                         {key: sum(row["evidence"] == key for row in rows)
                          for key in ("accepted", "legacy-completed", "preview", "pending")})
        self.assertEqual({"b97A01", "b98A01", "a93J03"},
                         {row["page"] for row in rows if row["evidence"] == "accepted"})

    def test_index_separates_current_page_defects_from_historical_census(self):
        pages = publisher.load_manifest(REAL / "completed-449.txt")
        states = publisher.load_state(STATE, pages, REAL)
        rows = publisher.classify(pages, states, REAL)
        census, _ = publisher.load_printer_census_metadata(pages)
        for item in rows:
            item["printer_census"] = census.get(item["page"])
        counts = {key: sum(item["evidence"] == key for item in rows)
                  for key in ("accepted", "legacy-completed", "preview", "pending")}
        index = publisher.render_index(rows, "fixture", counts)
        self.assertIn("Published page defects", index)
        self.assertIn("zero there is not a claim of zero current defects", index)
        page = index.index('<a href="pages/t94A03.html"')
        row = index[index.rfind("<tr", 0, page):index.index("</tr>", page)]
        self.assertIn("<td>1</td><td>Printer census: zero markers", row)

    def test_pending_pages_link_to_pinned_lean_without_changing_evidence(self):
        pages = self.pages()
        rows = publisher.classify(pages, publisher.load_state(STATE, pages, REAL), REAL)
        before = {row["page"]: (row["evidence"], row["workflow"]) for row in rows}
        publisher.attach_lean_browse(rows)
        counts = publisher.Counter(row["evidence"] for row in rows)
        index = publisher.render_index(rows, "fixture", counts)
        self.assertEqual(before, publisher.parse_index_claims(index)[1])
        self.assertEqual(counts["pending"], index.count('href="' + publisher.LEAN_BROWSE_ROOT))
        for row in rows:
            page = row["page"]
            expected = publisher.lean_browse_url(page) if row["evidence"] == "pending" else f"pages/{page}.html"
            self.assertIn(f'<td><a href="{expected}">{page}</a></td>', index)

    def test_qc_snapshot_uses_latest_record_and_does_not_qualify_page(self):
        path = self.root / "scheduler.json"
        path.write_text(json.dumps({"qc_history": [
            {"page": "a01J06", "qc_outcome": {"disposition": "PASS"}},
            {"page": "a01J06", "qc_outcome": {"disposition": "FAILURE"}},
            {"page": "out-of-manifest", "qc_outcome": {"disposition": "BLOCKED"}},
        ]}))
        snapshot = publisher.read_qc_snapshot(path, ["a01J06", "b97A01"], "snapshot-time")
        self.assertEqual({"a01J06": "FAILURE"}, snapshot["dispositions"])
        self.assertEqual(publisher.sha256_path(path), snapshot["source_sha256"])
        rows = publisher.classify(["a01J06"], {}, self.artifacts)
        index = publisher.render_index(rows, "fixture", publisher.Counter(pending=1), qc_snapshot=snapshot)
        self.assertIn("Scheduler QC snapshot (snapshot-time)", index)
        self.assertIn("<td>Failure</td>", index)
        self.assertEqual({"a01J06": ("pending", "-")}, publisher.parse_index_claims(index)[1])

    def test_all_three_accepted_receipts_are_required(self):
        self.assertEqual({"b97A01", "b98A01", "a93J03"},
                         {row["page"] for row in self.accepted_rows})
        for row in self.accepted_rows:
            with self.subTest(page=row["page"]):
                receipt = self.artifacts / row["receipt_path"]
                saved = receipt.read_bytes()
                receipt.unlink()
                try:
                    with self.assertRaisesRegex(publisher.PublicationError,
                                                f"receipt is not a regular in-source file for {row['page']}"):
                        publisher.load_state(self.state, self.pages(), self.artifacts)
                finally:
                    receipt.write_bytes(saved)

    def test_current_a7_receipt_token_is_accepted(self):
        receipt = self.artifacts / "source/b97A01-run-v2.md"
        text = receipt.read_text()
        self.assertIn("A8 FINAL CHECK OK page=b97A01 ", text)
        receipt.write_text(text.replace("A8 FINAL CHECK OK page=b97A01 ",
                                        "A7 FINAL CHECK OK page=b97A01 "))
        self.rewrite_accepted(receipt_sha256=publisher.sha256_path(receipt))
        states = publisher.load_state(self.state, self.pages(), self.artifacts)
        self.assertEqual("accepted", states["b97A01"][0]["set"])

    def test_missing_and_duplicate_manifest_pages_are_rejected(self):
        lines = self.manifest.read_text().splitlines()
        self.manifest.write_text("\n".join(lines[:-1]) + "\n")
        with self.assertRaises(publisher.PublicationError):
            publisher.load_manifest(self.manifest)
        self.manifest.write_text("\n".join(lines + [lines[0]]) + "\n")
        with self.assertRaises(publisher.PublicationError):
            publisher.load_manifest(self.manifest)

    def test_legacy_receipt_cannot_forge_acceptance(self):
        legacy = self.artifacts / "source/b97A01-run.md"
        self.rewrite_accepted(receipt_path="source/b97A01-run.md", receipt_sha256=publisher.sha256_path(legacy))
        with self.assertRaises(publisher.PublicationError):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_other_page_receipt_cannot_forge_acceptance(self):
        wrong = self.artifacts / "source/wrong-v2.md"
        wrong.write_text("\n".join([
            "- Page: manifest 224, `b98A01`.",
            "- Fresh record: `" + "1" * 64 + "`.",
            "- HTML SHA-256: `" + "2" * 64 + "`.",
            "A7 FINAL CHECK OK page=b98A01 declarations=1 sites=1 A6=PASS HTML=0/0",
        ]))
        self.rewrite_accepted(receipt_path="source/wrong-v2.md", receipt_sha256=publisher.sha256_path(wrong))
        with self.assertRaises(publisher.PublicationError):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_fabricated_accepted_state_without_typed_evidence_is_rejected(self):
        self.add_state_row({
            "set": "accepted", "page": "b98A01", "printer_pin": "fake",
            "updated_at_utc": "2026-12-14T00:00:00Z", "note": "fabricated",
            "receipt_path": "-", "receipt_sha256": "-", "record_sha256": "-", "html_sha256": "-",
        })
        with self.assertRaises(publisher.PublicationError):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_missing_receipt_is_rejected(self):
        self.rewrite_accepted(receipt_path="source/missing.md")
        with self.assertRaises(publisher.PublicationError):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_wrong_receipt_record_and_html_hashes_are_rejected(self):
        for field in ("receipt_sha256", "record_sha256", "html_sha256"):
            with self.subTest(field=field):
                shutil.copy2(STATE, self.state)
                self.rewrite_accepted(**{field: "0" * 64})
                with self.assertRaises(publisher.PublicationError):
                    publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_missing_accepted_html_is_rejected(self):
        (self.artifacts / "html/b97A01.html").unlink()
        with self.assertRaises(publisher.PublicationError):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_changed_accepted_html_is_rejected(self):
        with (self.artifacts / "html/b97A01.html").open("a") as stream:
            stream.write("changed")
        with self.assertRaisesRegex(publisher.PublicationError, "accepted HTML changed"):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_batch_html_does_not_promote_pending_page(self):
        (self.artifacts / "html/b98J01-batch-00.html").write_text("batch")
        states = publisher.load_state(self.state, self.pages(), self.artifacts)
        row = next(row for row in publisher.classify(self.pages(), states, self.artifacts)
                   if row["page"] == "b98J01")
        self.assertEqual("pending", row["evidence"])

    def test_symlink_standard_html_is_rejected(self):
        target = self.artifacts / "html/b97A01-batch-00.html"
        target.write_text("batch")
        (self.artifacts / "html/b98J01.html").symlink_to(target.name)
        states = publisher.load_state(self.state, self.pages(), self.artifacts)
        with self.assertRaisesRegex(publisher.PublicationError, "symlink"):
            publisher.classify(self.pages(), states, self.artifacts)

    def test_escaping_index_link_is_rejected(self):
        release = self.root / "release"
        (release / "pages").mkdir(parents=True)
        manifest = release / "release-manifest.tsv"
        rows = [[f"a{i:05d}", i, "pending", "-", "-", 0, "-"] for i in range(1, 450)]
        with manifest.open("w", newline="") as stream:
            writer = csv.writer(stream, delimiter="\t", lineterminator="\n")
            writer.writerow(["page", "ordinal", "evidence", "workflow", "source", "bytes", "sha256"])
            writer.writerows(rows)
        (release / "index.html").write_text('<a href="../secret">bad</a>b97A01 b98A01 next')
        receipt = {"manifest_sha256": publisher.sha256_path(manifest), "counts": {"accepted": 1}}
        with self.assertRaisesRegex(publisher.PublicationError, "escapes"):
            publisher.verify_release(release, [], receipt)

    def test_truncated_log_is_rejected_from_newest_receipt(self):
        staging = self.root / "staging"
        public = self.root / "public"
        receipt_dir = staging / "20260101T000000Z-deadbeefdeadbeef"
        receipt_dir.mkdir(parents=True)
        log = self.root / "publication-log.tsv"
        original = publisher.LOG_HEADER.encode() + b"one\n"
        log.write_bytes(original)
        (receipt_dir / "release-receipt.json").write_text(json.dumps({
            "log_prefix": {"length": len(original), "sha256": hashlib.sha256(original).hexdigest()}
        }))
        log.write_bytes(publisher.LOG_HEADER.encode())
        with self.assertRaisesRegex(publisher.PublicationError, "truncated"):
            publisher.validate_log(log, staging, public)

    def test_same_length_log_rewrite_is_rejected(self):
        staging = self.root / "staging"
        public = self.root / "public"
        receipt_dir = staging / "20260101T000000Z-deadbeefdeadbeef"
        receipt_dir.mkdir(parents=True)
        log = self.root / "publication-log.tsv"
        original = publisher.LOG_HEADER.encode() + b"one\n"
        log.write_bytes(original)
        (receipt_dir / "release-receipt.json").write_text(json.dumps({
            "log_prefix": {"length": len(original), "sha256": hashlib.sha256(original).hexdigest()}
        }))
        log.write_bytes(publisher.LOG_HEADER.encode() + b"two\n")
        with self.assertRaisesRegex(publisher.PublicationError, "rewritten"):
            publisher.validate_log(log, staging, public)

    def test_index_claims_are_bound_to_labels_and_rows(self):
        receipt = {
            "counts": {"accepted": 1, "legacy-completed": 0, "preview": 2, "pending": 1},
            "accepted_pages": ["b97A01"], "next_pages": ["b98A01"],
        }
        text = """<ul><li>A1–A7 machine-qualified: <strong>2</strong></li><li>Legacy aligned HTML: <strong>0</strong></li><li>Preview HTML: <strong>1</strong></li><li>No canonical proof published: <strong>1</strong></li></ul><table><tr data-status="pending"><td>1</td><td>b97A01</td><td>No canonical proof published</td><td>-</td></tr><tr data-status="pending"><td>2</td><td>b98A01</td><td>No canonical proof published</td><td>next</td></tr></table>"""
        with self.assertRaises(publisher.PublicationError):
            publisher.verify_index_claims(text, receipt)

    def test_legacy_row_relabelled_accepted_is_rejected(self):
        text, receipt = self.real_index_fixture()
        text = text.replace('<tr data-status="legacy-completed"', '<tr data-status="accepted"', 1)
        with self.assertRaisesRegex(publisher.PublicationError, "claim differs"):
            publisher.verify_index_claims(text, receipt)

    def test_missing_index_row_is_rejected(self):
        text, receipt = self.real_index_fixture()
        text = re.sub(r'<tr data-status="[^"]+"[^>]*><td>449</td>.*?</tr>', '', text, count=1)
        with self.assertRaisesRegex(publisher.PublicationError, "partition differs"):
            publisher.verify_index_claims(text, receipt)

    def test_workflow_is_independent_of_evidence_class(self):
        text, receipt = self.real_index_fixture()
        page = "a00J01"
        self.assertEqual(["legacy-completed", "cleanup"], receipt["claims"][page])
        receipt["counts"]["legacy-completed"] -= 1
        receipt["counts"]["pending"] += 1
        receipt["claims"][page][0] = "pending"
        text = text.replace('Legacy aligned HTML: <strong>220</strong>',
                            'Legacy aligned HTML: <strong>219</strong>')
        text = text.replace('No canonical proof published: <strong>226</strong>', 'No canonical proof published: <strong>227</strong>')
        row_match = re.search(
            rf'<tr data-status="legacy-completed"[^>]*><td>\d+</td><td>'
            rf'(?:<a [^>]+>)?{page}(?:</a>)?</td>.*?</tr>', text)
        self.assertIsNotNone(row_match)
        changed_row = row_match.group(0).replace(
            'data-status="legacy-completed"', 'data-status="pending"', 1).replace(
                '<td>Legacy aligned HTML</td>',
                '<td>No canonical proof published</td>', 1)
        self.assertIn('<td>cleanup</td>', changed_row)
        text = text[:row_match.start()] + changed_row + text[row_match.end():]
        publisher.verify_index_claims(text, receipt)

    def test_failed_public_probe_rolls_back_current(self):
        public = self.root / "public"
        releases = public / "releases"
        old = releases / "old"
        old.mkdir(parents=True)
        (old / "index.html").write_text("old")
        (public / "current").symlink_to("releases/old")
        (public / "index.html").write_bytes(publisher.REDIRECT)
        stage = self.root / "stage"
        stage.mkdir()
        (stage / "index.html").write_text("new-id")
        (stage / "release-manifest.tsv").write_text("x")
        (stage / "release-receipt.json").write_text("{}")
        args = Namespace(public_root=public, archive=self.root / "archive", log=self.root / "log",
                         public_url="https://invalid.example/")
        receipt = {"release_id": "new-id", "redirect_sha256": hashlib.sha256(publisher.REDIRECT).hexdigest()}
        with mock.patch.object(publisher, "verify_http", side_effect=publisher.PublicationError("planted")):
            with self.assertRaisesRegex(publisher.PublicationError, "planted"):
                publisher.publish(args, stage, receipt)
        self.assertEqual("releases/old", (public / "current").readlink().as_posix())


if __name__ == "__main__":
    unittest.main()
