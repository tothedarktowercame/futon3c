import csv
import hashlib
import importlib.util
import json
import shutil
import tempfile
import unittest
from argparse import Namespace
from pathlib import Path
from unittest import mock

SCRIPT = Path(__file__).parents[1] / "scripts" / "publish_paperprinter_aligned.py"
SPEC = importlib.util.spec_from_file_location("publisher", SCRIPT)
publisher = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(publisher)

REAL = Path("/home/joe/storage/paperprinter-aligned/full-run-ea428664a")
STATE = Path("/home/joe/code/futon3c/holes/excursions/paperprinter-alignment-state.tsv")


class PublisherTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.artifacts = self.root / "artifacts"
        (self.artifacts / "source").mkdir(parents=True)
        (self.artifacts / "html").mkdir()
        shutil.copy2(REAL / "source/b97A01-run-v2.md", self.artifacts / "source")
        shutil.copy2(REAL / "source/b97A01-run.md", self.artifacts / "source")
        shutil.copy2(REAL / "html/b97A01.html", self.artifacts / "html")
        self.manifest = self.root / "manifest.txt"
        shutil.copy2(REAL / "completed-449.txt", self.manifest)
        self.state = self.root / "state.tsv"
        shutil.copy2(STATE, self.state)

    def tearDown(self):
        self.temp.cleanup()

    def pages(self):
        return publisher.load_manifest(self.manifest)

    def rewrite_accepted(self, **changes):
        with self.state.open(newline="") as stream:
            rows = list(csv.DictReader(stream, delimiter="\t"))
        rows[0].update(changes)
        with self.state.open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=publisher.STATE_FIELDS, delimiter="\t", lineterminator="\n")
            writer.writeheader()
            writer.writerows(rows)

    def test_real_suppliers_partition_exactly(self):
        pages = publisher.load_manifest(REAL / "completed-449.txt")
        states = publisher.load_state(STATE, pages, REAL)
        rows = publisher.classify(pages, states, REAL)
        self.assertEqual({"accepted": 1, "legacy-completed": 220, "preview": 0, "pending": 228},
                         {key: sum(row["evidence"] == key for row in rows)
                          for key in ("accepted", "legacy-completed", "preview", "pending")})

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
        wrong = self.artifacts / "source/wrong.md"
        shutil.copy2(REAL / "source/t94A10-run.md", wrong)
        self.rewrite_accepted(receipt_path="source/wrong.md", receipt_sha256=publisher.sha256_path(wrong))
        with self.assertRaises(publisher.PublicationError):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_changed_accepted_html_is_rejected(self):
        with (self.artifacts / "html/b97A01.html").open("a") as stream:
            stream.write("changed")
        with self.assertRaisesRegex(publisher.PublicationError, "accepted HTML changed"):
            publisher.load_state(self.state, self.pages(), self.artifacts)

    def test_batch_html_does_not_promote_pending_page(self):
        (self.artifacts / "html/b98A01-batch-00.html").write_text("batch")
        states = publisher.load_state(self.state, self.pages(), self.artifacts)
        row = next(row for row in publisher.classify(self.pages(), states, self.artifacts)
                   if row["page"] == "b98A01")
        self.assertEqual("pending", row["evidence"])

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
