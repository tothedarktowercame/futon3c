import csv
import hashlib
import importlib.util
import json
import re
import tempfile
import unittest
from pathlib import Path
from unittest import mock

SCRIPT = Path(__file__).parents[1] / "scripts/publish_paperprinter_aligned.py"
SPEC = importlib.util.spec_from_file_location("publisher_census", SCRIPT)
publisher = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(publisher)


class PrinterCensusMetadataTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.storage = Path(self.temp.name)
        self.publication = self.storage / "paperprinter-aligned/campaign/publication"
        self.records = self.storage / "paperprinter-aligned/campaign/census-test/records"
        self.publication.mkdir(parents=True)
        self.records.mkdir(parents=True)
        self.supplier = self.publication / "printer-census-metadata.tsv"
        self.sidecar = self.publication / "printer-census-metadata-receipt.json"
        self.render = self.records.parent / "render.sh"
        self.run_log = self.records.parent / "run.log"
        self.render.write_text("#!/bin/sh\n")
        self.run_log.write_text("done\n")
        self.incomplete = self.storage / "incomplete-19.txt"
        self.incomplete.write_text("t01A05\n" + "".join(f"a{i:02d}A01\n" for i in range(18)))
        self.pages = ["a00A01", "b00A01", "t00A01"]
        self.manifest = self.storage / "completed-3.txt"
        self.manifest.write_text("".join(page + "\n" for page in self.pages))
        self.rows = [self.row("a00A01", 0), self.row("b00A01", 1)]
        self.write()

    def tearDown(self):
        self.temp.cleanup()

    def row(self, page, count):
        record = self.records / f"{page}.records.jsonl"
        proof = " ".join("\\grammargap{x}" for _ in range(count))
        record.write_text(json.dumps({"declaration": page, "proof": proof}) + "\n")
        return {"page": page, "census_id": "census-test", "printer_commit": "head-test",
                "environment_id": "environment-test", "marker_count": str(count),
                "record_path": record.relative_to(self.storage).as_posix(),
                "record_sha256": publisher.sha256_path(record)}

    def write(self, receipt_extra=None):
        with self.supplier.open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=publisher.CENSUS_FIELDS,
                                    delimiter="\t", lineterminator="\n")
            writer.writeheader()
            writer.writerows(self.rows)
        pages = sorted(row["page"] for row in self.rows)
        receipt = {
            "schema": "paperprinter-printer-census-metadata/v2",
            "supplier_path": self.supplier.relative_to(self.storage).as_posix(),
            "supplier_sha256": publisher.sha256_path(self.supplier), "rows": len(self.rows),
            "zero_marker_pages": sum(row["marker_count"] == "0" for row in self.rows),
            "nonzero_marker_pages": sum(row["marker_count"] != "0" for row in self.rows),
            "census_id": "census-test", "printer_commit": "head-test",
            "environment_id": "environment-test", "environment_id_status": "fixture",
            "census_page_set_sha256": hashlib.sha256(
                "".join(page + "\n" for page in pages).encode()).hexdigest(),
            "render_script_path": self.render.relative_to(self.storage).as_posix(),
            "render_script_sha256": publisher.sha256_path(self.render),
            "run_log_path": self.run_log.relative_to(self.storage).as_posix(),
            "run_log_sha256": publisher.sha256_path(self.run_log),
            "records_root": self.records.relative_to(self.storage).as_posix(),
            "publication_manifest_path": self.manifest.relative_to(self.storage).as_posix(),
            "publication_manifest_sha256": publisher.sha256_path(self.manifest),
            "publication_intersection_rows": len(set(pages) & set(self.pages)),
            "publication_not_in_census_rows": len(set(self.pages) - set(pages)),
            "census_only_pages": sorted(set(pages) - set(self.pages)),
            "incomplete_19_path": self.incomplete.relative_to(self.storage).as_posix(),
            "incomplete_19_sha256": publisher.sha256_path(self.incomplete),
        }
        receipt.update(receipt_extra or {})
        self.sidecar.write_text(json.dumps(receipt) + "\n")

    def load(self):
        with mock.patch.object(publisher, "EXPECTED_CENSUS_ROWS", 2), \
             mock.patch.object(publisher, "EXPECTED_ZERO_MARKER_PAGES", 1), \
             mock.patch.object(publisher, "EXPECTED_NONZERO_MARKER_PAGES", 1), \
             mock.patch.object(publisher, "EXPECTED_CENSUS_INTERSECTION", 2), \
             mock.patch.object(publisher, "EXPECTED_PUBLICATION_ONLY", 1), \
             mock.patch.object(publisher, "EXPECTED_CENSUS_ONLY", None), \
             mock.patch.object(publisher, "INCOMPLETE_LIST_SHA256", publisher.sha256_path(self.incomplete)):
            return publisher.load_printer_census_metadata(
                self.pages, self.supplier, self.sidecar, self.storage, False, self.incomplete,
                self.manifest)

    def test_valid_supplier_sidecar_hashes_counts_and_set(self):
        rows, receipt = self.load()
        self.assertEqual({"a00A01", "b00A01"}, set(rows))
        self.assertEqual((2, 1, 1), (receipt["rows"], receipt["zero_marker_pages"],
                                    receipt["nonzero_marker_pages"]))

    def test_exact_correction_set_arithmetic_and_census_only_authority(self):
        self.rows = [self.row("a00A01", 1), self.row("t01A05", 0)]
        self.write()
        with mock.patch.object(publisher, "EXPECTED_CENSUS_ROWS", 2), \
             mock.patch.object(publisher, "EXPECTED_ZERO_MARKER_PAGES", 1), \
             mock.patch.object(publisher, "EXPECTED_NONZERO_MARKER_PAGES", 1), \
             mock.patch.object(publisher, "EXPECTED_CENSUS_INTERSECTION", 1), \
             mock.patch.object(publisher, "EXPECTED_PUBLICATION_ONLY", 2), \
             mock.patch.object(publisher, "INCOMPLETE_LIST_SHA256", publisher.sha256_path(self.incomplete)):
            rows, _ = publisher.load_printer_census_metadata(
                self.pages, self.supplier, self.sidecar, self.storage, False, self.incomplete,
                self.manifest)
        self.assertEqual({"a00A01", "t01A05"}, set(rows))
        publication_rows = [{"page": page, "ordinal": n, "evidence": "pending", "workflow": "-",
                             "note": "", "html": None, "printer_census": rows.get(page)}
                            for n, page in enumerate(self.pages, 1)]
        text = publisher.render_index(publication_rows, "fixture",
                                      {"accepted": 0, "legacy-completed": 0, "preview": 0, "pending": 3},
                                      rows["t01A05"])
        self.assertEqual(3, len(re.findall(r'<tr data-status="pending"', text)))
        self.assertIn("t01A05</strong>: zero markers at census 7; outside the 449-page publication manifest (listed incomplete); no Alignment evidence class.", text)

    def test_census_only_nonzero_count_is_rendered_and_counted_as_nonzero(self):
        self.rows = [self.row("a00A01", 0), self.row("t01A05", 1)]
        self.write()
        with mock.patch.object(publisher, "EXPECTED_CENSUS_ROWS", 2), \
             mock.patch.object(publisher, "EXPECTED_ZERO_MARKER_PAGES", 1), \
             mock.patch.object(publisher, "EXPECTED_NONZERO_MARKER_PAGES", 1), \
             mock.patch.object(publisher, "EXPECTED_CENSUS_INTERSECTION", 1), \
             mock.patch.object(publisher, "EXPECTED_PUBLICATION_ONLY", 2), \
             mock.patch.object(publisher, "INCOMPLETE_LIST_SHA256", publisher.sha256_path(self.incomplete)):
            rows, _ = publisher.load_printer_census_metadata(
                self.pages, self.supplier, self.sidecar, self.storage, False, self.incomplete,
                self.manifest)
        publication_rows = [{"page": page, "ordinal": n, "evidence": "pending", "workflow": "-",
                             "note": "", "html": None, "printer_census": rows.get(page)}
                            for n, page in enumerate(self.pages, 1)]
        text = publisher.render_index(
            publication_rows, "fixture",
            {"accepted": 0, "legacy-completed": 0, "preview": 0, "pending": 3}, rows["t01A05"])
        self.assertIn("t01A05</strong>: 1 marker at census 7", text)
        self.assertNotIn("t01A05</strong>: zero markers", text)

    def test_duplicate_unknown_missing_and_extra_pages(self):
        cases = [
            ([dict(self.rows[0]), dict(self.rows[0])], "duplicate printer-census page"),
            ([dict(self.rows[0]), dict(self.rows[1], page="mystery")], "unknown printer-census page"),
            ([dict(self.rows[0])], "row count differs"),
            (self.rows + [self.row("t00A01", 0)], "row count differs"),
        ]
        for rows, reason in cases:
            with self.subTest(reason=reason):
                self.rows = rows
                self.write()
                with self.assertRaisesRegex(publisher.PublicationError, reason):
                    self.load()

    def test_totals_derive_only_from_marker_count(self):
        self.rows[1] = self.row("b00A01", 0)
        self.write()
        with self.assertRaisesRegex(publisher.PublicationError, "totals differ"):
            self.load()

    def test_record_count_hash_path_and_confinement(self):
        count = [dict(row) for row in self.rows]
        count[1]["marker_count"] = "2"
        digest = [dict(row) for row in self.rows]
        digest[1]["record_sha256"] = "0" * 64
        escape = [dict(row) for row in self.rows]
        escape[1]["record_path"] = "../escape.records.jsonl"
        outside_file = self.storage / "paperprinter-aligned/campaign/outside.records.jsonl"
        outside_file.write_text("{}\n")
        outside = [dict(row) for row in self.rows]
        outside[1].update(record_path=outside_file.relative_to(self.storage).as_posix(),
                          record_sha256=publisher.sha256_path(outside_file))
        for rows, reason in [(count, "record/count mismatch"), (digest, "identity/hash mismatch"),
                             (escape, "unsafe printer-census path"),
                             (outside, "escapes records root")]:
            with self.subTest(reason=reason):
                self.rows = rows
                self.write()
                with self.assertRaisesRegex(publisher.PublicationError, reason):
                    self.load()

    def test_record_symlink(self):
        record = self.records / "b00A01.records.jsonl"
        target = self.records / "target.records.jsonl"
        record.replace(target)
        record.symlink_to(target.name)
        self.rows[1]["record_sha256"] = publisher.sha256_path(record)
        self.write()
        with self.assertRaisesRegex(publisher.PublicationError, "symlinked"):
            self.load()

    def test_mixed_census_head_environment(self):
        for field in ("census_id", "printer_commit", "environment_id"):
            with self.subTest(field=field):
                self.rows = [self.row("a00A01", 0), self.row("b00A01", 1)]
                self.rows[1][field] = "mixed"
                self.write()
                with self.assertRaisesRegex(publisher.PublicationError, "mixed census, commit, or environment"):
                    self.load()

    def test_attempted_promotion_fields(self):
        self.write({"accepted": True})
        with self.assertRaisesRegex(publisher.PublicationError, "promotion fields"):
            self.load()
        self.rows[0]["status"] = "accepted"
        with self.supplier.open("w", newline="") as stream:
            fields = publisher.CENSUS_FIELDS + ["status"]
            writer = csv.DictWriter(stream, fieldnames=fields, delimiter="\t", lineterminator="\n")
            writer.writeheader()
            writer.writerows(self.rows)
        receipt = json.loads(self.sidecar.read_text())
        receipt.pop("accepted")
        receipt["supplier_sha256"] = publisher.sha256_path(self.supplier)
        self.sidecar.write_text(json.dumps(receipt) + "\n")
        with self.assertRaisesRegex(publisher.PublicationError, "promotion fields"):
            self.load()

    def test_v2_fields_are_exact_and_required(self):
        new_fields = (
            "incomplete_19_path", "incomplete_19_sha256",
            "publication_manifest_path", "publication_manifest_sha256",
            "publication_intersection_rows", "publication_not_in_census_rows",
            "census_only_pages",
        )
        for field in new_fields:
            with self.subTest(field=field):
                self.write()
                receipt = json.loads(self.sidecar.read_text())
                receipt.pop(field)
                self.sidecar.write_text(json.dumps(receipt) + "\n")
                with self.assertRaisesRegex(publisher.PublicationError, "receipt fields differ"):
                    self.load()

    def test_v2_bound_paths_and_hashes(self):
        cases = (
            ("incomplete_19_path", "elsewhere/incomplete-19.txt", "incomplete_19 identity differs"),
            ("publication_manifest_path", "elsewhere/completed.txt", "publication_manifest identity differs"),
            ("incomplete_19_sha256", "0" * 64, "incomplete_19 hash mismatch"),
            ("publication_manifest_sha256", "0" * 64, "publication_manifest hash mismatch"),
        )
        for field, value, reason in cases:
            with self.subTest(field=field):
                self.write({field: value})
                with self.assertRaisesRegex(publisher.PublicationError, reason):
                    self.load()

    def test_v2_receipt_arithmetic_and_singleton_are_exact(self):
        cases = (
            ("publication_intersection_rows", 1),
            ("publication_not_in_census_rows", 2),
            ("census_only_pages", ["t01A05"]),
        )
        for field, value in cases:
            with self.subTest(field=field):
                self.write({field: value})
                with self.assertRaisesRegex(publisher.PublicationError, "receipt set arithmetic differs"):
                    self.load()

    def test_join_preserves_classes_and_absent_wording(self):
        rows = [
            {"page": "a00A01", "ordinal": 1, "evidence": "pending", "workflow": "next", "note": "", "html": None},
            {"page": "b00A01", "ordinal": 2, "evidence": "accepted", "workflow": "accepted", "note": "", "html": None},
            {"page": "t00A01", "ordinal": 3, "evidence": "preview", "workflow": "-", "note": "", "html": None},
        ]
        before = [(row["page"], row["evidence"], row["workflow"]) for row in rows]
        census, _ = self.load()
        for row in rows:
            row["printer_census"] = census.get(row["page"])
        self.assertEqual(before, [(row["page"], row["evidence"], row["workflow"]) for row in rows])
        text = publisher.render_index(rows, "fixture", {"accepted": 1, "legacy-completed": 0,
                                                        "preview": 1, "pending": 1})
        self.assertIn("Printer census: zero markers at census 7 — not A1–A7 machine qualification", text)
        self.assertIn("Printer census: 1 markers at census 7 — not A1–A7 machine qualification", text)
        self.assertIn("not in this printer census", text)

    def test_zero_census_marker_is_neutral_and_does_not_mutate_classification(self):
        rows = []
        before = []
        for ordinal in range(1, 76):
            evidence = "accepted" if ordinal == 1 else "pending"
            workflow = "accepted" if ordinal == 1 else "-"
            row = {"page": f"a{ordinal:02d}A01", "ordinal": ordinal,
                   "evidence": evidence, "workflow": workflow, "note": "", "html": None,
                   "printer_census": {"marker_count": 0} if ordinal <= 74 else None}
            rows.append(row)
            before.append((evidence, workflow))
        text = publisher.render_index(
            rows, "fixture", {"accepted": 1, "legacy-completed": 0, "preview": 0, "pending": 74})
        self.assertEqual(74, text.count('class="printer-census-zero"'))
        self.assertRegex(text, r'data-status="accepted" data-page="a01A01" class="printer-census-zero"')
        self.assertIn('tr.qc-pass{background:#e7f2ff', text)
        self.assertIn('tr[data-status=accepted]{background:#e8f7e8', text)
        self.assertIn('tr.printer-census-zero{box-shadow:inset .15rem 0 #aaa}', text)
        self.assertIn('not an A7 or A8 verdict on the linked artifact', text)
        self.assertNotIn('tr.printer-census-zero{background:#e7f2ff', text)
        self.assertEqual(before, [(row["evidence"], row["workflow"]) for row in rows])

    def test_census_sort_contract_is_numeric_stable_and_non_census_last(self):
        rows = [
            {"page": "a00A01", "ordinal": 4, "evidence": "pending", "workflow": "-",
             "note": "", "html": None, "printer_census": {"marker_count": 10}},
            {"page": "b00A01", "ordinal": 2, "evidence": "pending", "workflow": "-",
             "note": "", "html": None, "printer_census": {"marker_count": 2}},
            {"page": "t00A01", "ordinal": 1, "evidence": "pending", "workflow": "-",
             "note": "", "html": None, "printer_census": {"marker_count": 2}},
            {"page": "m00A01", "ordinal": 3, "evidence": "pending", "workflow": "-",
             "note": "", "html": None, "printer_census": None},
        ]
        text = publisher.render_index(
            rows, "fixture", {"accepted": 0, "legacy-completed": 0, "preview": 0, "pending": 4})
        encoded = re.findall(
            r'<tr data-status="[^"]+" data-page="[^"]+"(?: class="[^"]+")? data-census-marker="([^"]*)" '
            r'data-manifest-ordinal="(\d+)"><td>\d+</td><td>([^<]+)</td>', text)

        def projection(ascending):
            numeric = [(int(marker), int(ordinal), page) for marker, ordinal, page in encoded if marker]
            absent = [(int(ordinal), page) for marker, ordinal, page in encoded if not marker]
            numeric.sort(key=lambda item: ((item[0] if ascending else -item[0]), item[1]))
            absent.sort()
            return [item[2] for item in numeric] + [item[1] for item in absent]

        self.assertEqual(["t00A01", "b00A01", "a00A01", "m00A01"], projection(True))
        self.assertEqual(["a00A01", "t00A01", "b00A01", "m00A01"], projection(False))
        self.assertIn('aria-sort="none"', text)
        self.assertIn('<button type="button" id="printer-census-sort">', text)
        self.assertIn('Number(av)-Number(bv)', text)
        self.assertIn('ascending=ascending===true?false:true', text)
        self.assertIn('heading.setAttribute("aria-sort",ascending?"ascending":"descending")', text)

    def test_release_receipt_binds_supplier_sidecar_and_counts(self):
        release = self.storage / "release"
        (release / "pages").mkdir(parents=True)
        row = {"page": "a00A01", "ordinal": 1, "evidence": "pending", "workflow": "-",
               "note": "", "html": None, "printer_census": self.rows[0] | {"marker_count": 0}}
        manifest = release / "release-manifest.tsv"
        manifest.write_text("page\tordinal\tevidence\tworkflow\tsource\tbytes\tsha256\n"
                            "a00A01\t1\tpending\t-\t-\t0\t-\n")
        counts = {"accepted": 0, "legacy-completed": 0, "preview": 0, "pending": 1}
        census_only = self.row("t01A05", 0) | {"marker_count": 0}
        (release / "index.html").write_text(publisher.render_index([row], "fixture", counts, census_only))
        receipt = {
            "manifest_sha256": publisher.sha256_path(manifest), "counts": counts,
            "claims": {"a00A01": ["pending", "-"]},
            "printer_census": {
                "supplier_path": "paperprinter-aligned/campaign/publication/printer-census-metadata.tsv",
                "supplier_sha256": "1" * 64,
                "receipt_path": "paperprinter-aligned/campaign/publication/printer-census-metadata-receipt.json",
                "receipt_sha256": "2" * 64, "rows": 2,
                "zero_marker_pages": 2, "nonzero_marker_pages": 0,
                "intersection_pages": 1, "publication_only_pages": 0,
                "census_only_pages": ["t01A05"],
                "census_only_marker_count": 0,
                "incomplete_list_path": "paperprinter-aligned/full-run-ea428664a/incomplete-19-from-apm-lean-README.txt",
                "incomplete_list_sha256": publisher.INCOMPLETE_LIST_SHA256,
            },
        }
        with mock.patch.object(publisher, "EXPECTED_PAGES", 1):
            publisher.verify_release(release, [row], receipt)
            receipt["printer_census"]["rows"] = 3
            with self.assertRaisesRegex(publisher.PublicationError, "counts differ"):
                publisher.verify_release(release, [row], receipt)


if __name__ == "__main__":
    unittest.main()
