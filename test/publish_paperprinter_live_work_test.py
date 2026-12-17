import csv
from collections import Counter
from datetime import datetime, timezone
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest import mock

ROOT = Path(__file__).parents[1]
PUB_SPEC = importlib.util.spec_from_file_location("publish_paperprinter_aligned", ROOT / "scripts/publish_paperprinter_aligned.py")
publisher = importlib.util.module_from_spec(PUB_SPEC)
sys.modules[PUB_SPEC.name] = publisher
PUB_SPEC.loader.exec_module(publisher)
FEED_SPEC = importlib.util.spec_from_file_location("live_feed", ROOT / "scripts/update_paperprinter_live_status.py")
feed = importlib.util.module_from_spec(FEED_SPEC)
FEED_SPEC.loader.exec_module(feed)
REAL_MANIFEST = Path("/home/joe/storage/paperprinter-aligned/full-run-ea428664a/completed-449.txt")
NOW = datetime(2026, 12, 15, 17, 25, tzinfo=timezone.utc)


class LiveWorkTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.storage = self.root / "storage"
        publication = self.storage / "paperprinter-aligned/campaign/publication"
        publication.mkdir(parents=True)
        self.manifest = self.root / "manifest.txt"
        shutil.copy2(REAL_MANIFEST, self.manifest)
        self.pages = publisher.load_manifest(self.manifest)
        self.repo = self.root / "repo"
        self.repo.mkdir()
        subprocess.run(["git", "init", "-q"], cwd=self.repo, check=True)
        subprocess.run(["git", "config", "user.email", "test@example.invalid"], cwd=self.repo, check=True)
        subprocess.run(["git", "config", "user.name", "test"], cwd=self.repo, check=True)
        (self.repo / "dispatch").write_text("bound\n")
        subprocess.run(["git", "add", "dispatch"], cwd=self.repo, check=True)
        subprocess.run(["git", "commit", "-qm", "fixture"], cwd=self.repo, check=True)
        self.commit = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=self.repo, text=True).strip()
        self.supplier = publication / "paperprinter-live-work.tsv"
        self.log = publication / "paperprinter-live-work-log.tsv"
        self.write([], [])

    def tearDown(self):
        self.temp.cleanup()

    def row(self, work="page-one", page=None, scope="page", job="invoke-1-2-abc", cores=2):
        page = page or self.pages[0]
        return {
            "schema": "paperprinter-live-work/v1", "work_id": work, "unit": "fixture", "batch": "5",
            "page": page if scope == "page" else "-", "scope": scope, "activity": "integration",
            "stage": "G6 integration", "lifecycle": "running",
            "started_at_utc": "2026-12-15T17:20:00Z", "updated_at_utc": "2026-12-15T17:24:00Z",
            "lease_expires_at_utc": "2026-12-15T18:24:00Z", "agency_job_id": job,
            "artifact_pointer": f"commit:{self.commit}",
            "reach_status": "measured" if scope == "page" else "unknown",
            "reach_count": "1" if scope == "page" else "-", "note": f"Core ceiling: {cores}. Work only.",
        }

    def write(self, rows, history):
        with self.supplier.open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=publisher.LIVE_WORK_FIELDS, delimiter="\t", lineterminator="\n")
            writer.writeheader(); writer.writerows(rows)
        with self.log.open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=publisher.LIVE_WORK_LOG_FIELDS, delimiter="\t", lineterminator="\n")
            writer.writeheader(); writer.writerows(history)

    def load(self):
        return publisher.load_live_work_attribution(
            self.pages, self.supplier, self.log, self.storage, self.repo,
            require_git_commit=False, now=NOW)[0]

    def job(self, state="running"):
        return {"state": state, "started_at": "2026-12-15T17:20:00Z",
                "events": [{"at": "2026-12-15T17:24:30Z"}]}

    def test_three_activity_demonstration_and_class_isolation(self):
        rows = [self.row("p1", self.pages[0], job="invoke-1-2-a"),
                self.row("p2", self.pages[1], job="invoke-1-2-b"),
                self.row("global", scope="global", job="invoke-1-2-c")]
        self.write(rows, [])
        loaded = self.load()
        result = feed.build_feed(loaded, lambda _: self.job(), {"supplier_sha256": publisher.sha256_path(self.supplier)}, NOW)
        self.assertEqual((2, 1, 6), (result["active_page_count"], result["global_activity_count"], result["bounded_cores"]))
        self.assertEqual(2, len(result["page_rows"]))
        html = publisher.render_index(
            [{"page": p, "ordinal": n + 1, "evidence": "pending", "workflow": "-", "note": "", "html": None,
              "page_defect_count": None}
            for n, p in enumerate(self.pages)], "fixture", Counter({"pending": 449}))
        self.assertEqual(449, html.count("data-manifest-ordinal="))
        for token in ('id="working-now"', 'cache:"no-store"', "setInterval(refresh,7000)", 'aria-live="polite"'):
            self.assertIn(token, html)
        self.assertNotIn("522 active pages", html)

    def test_agency_failure_is_unavailable_not_zero_and_terminal_disappears(self):
        self.write([self.row()], [])
        loaded = self.load()
        with self.assertRaises(feed.FeedError):
            feed.build_feed(loaded, lambda _: (_ for _ in ()).throw(OSError("down")), {}, NOW)
        unavailable = feed.unavailable_feed("down", {}, NOW)
        self.assertEqual("unavailable", unavailable["health"])
        self.assertIsNone(unavailable["active_page_count"])
        result = feed.build_feed(loaded, lambda _: self.job("done"), {}, NOW)
        self.assertEqual((0, 0), (result["active_page_count"], result["global_activity_count"]))

    def test_two_real_activities_on_one_page_are_visible_but_page_is_counted_once(self):
        rows = [self.row("repair", job="invoke-1-2-a"),
                self.row("review", job="invoke-1-2-b")]
        for row in rows:
            row["core_limit"] = 2
        result = feed.build_feed(rows, lambda _: self.job(), {}, NOW)
        self.assertEqual(1, result["active_page_count"])
        self.assertEqual(2, result["page_activity_count"])
        self.assertEqual(4, result["bounded_cores"])

    def test_scope_duplicate_expiry_unknown_and_core_plants(self):
        plants = []
        bad = self.row(); bad["page"] = "unknown"; plants.append([bad])
        plants.append([self.row("one"), self.row("two")])
        bad = self.row(); bad["lease_expires_at_utc"] = "2026-12-15T17:24:59Z"; plants.append([bad])
        bad = self.row(); bad["note"] = "522 active pages. Core ceiling: 2."; plants.append([bad])
        bad = self.row(); bad["stage"] = "G6 PASS"; plants.append([bad])
        bad = self.row(); bad["artifact_pointer"] = "commit:" + "0" * 40; plants.append([bad])
        bad = self.row(); bad["reach_count"] = "2"; plants.append([bad])
        for rows in plants:
            self.write(rows, [])
            with self.assertRaises(publisher.PublicationError):
                self.load()
        rows = [self.row(f"g{n}", scope="global", job=f"invoke-1-2-{n:x}", cores=14) for n in range(2)]
        self.write(rows, [])
        with self.assertRaises(publisher.PublicationError):
            self.load()

    def test_schema_timestamp_artifact_and_terminal_key_plants(self):
        bad = self.row(); bad["started_at_utc"] = "not utc"
        with self.assertRaises(publisher.PublicationError):
            self.write([bad], []); self.load()
        bad = self.row(); bad["updated_at_utc"] = "2026-12-15T17:25:00Z"; bad["lease_expires_at_utc"] = "2026-12-16T00:00:01Z"
        with self.assertRaises(publisher.PublicationError):
            self.write([bad], []); self.load()
        row = self.row(); terminal = row | {"finished_at_utc": "2026-12-15T17:24:30Z", "outcome": "completed"}
        self.write([row], [terminal])
        with self.assertRaises(publisher.PublicationError): self.load()

    def test_unknown_cores_are_separate_and_global_never_adds_pages(self):
        row = self.row(scope="global"); row["note"] = "No bounded core count is known."
        self.write([row], [])
        result = feed.build_feed(self.load(), lambda _: self.job(), {}, NOW)
        self.assertEqual((0, 1, 0, 1), (result["active_page_count"], result["global_activity_count"],
                                        result["bounded_cores"], result["unknown_core_activities"]))

    def test_direct_agency_envelope_identity_is_required(self):
        class Response:
            status = 200
            def __enter__(self): return self
            def __exit__(self, *_): return False
            def read(self): return json.dumps({"ok": True, "job": {
                "job-id": "invoke-1-2-abc", "state": "running",
                "started-at": "2026-12-15T17:20:00Z", "events": []}}).encode()
        with mock.patch.object(feed, "urlopen", return_value=Response()):
            self.assertEqual("running", feed.query_agency("http://agency", "invoke-1-2-abc")["state"])

    def test_service_has_finite_two_core_quota_spelling(self):
        unit = (ROOT / "scripts/systemd/paperprinter-live-status.service").read_text()
        self.assertIn("\nCPUQuota=200%\n", unit)
        self.assertNotIn("CPUQuota=200%%", unit)

    def test_atomic_feed_is_world_readable_for_http_server(self):
        output = self.root / "live-status.json"
        feed.atomic_write(output, {"health": "ok"})
        self.assertEqual(0o644, output.stat().st_mode & 0o777)
        self.assertEqual({"health": "ok"}, json.loads(output.read_text()))

    def test_scheduler_progress_is_clocktime_based_but_not_a_publication_claim(self):
        state = self.root / "scheduler.json"
        state.write_text(json.dumps({"tasks": {
            "one": {"page": "p1", "status": "terminal", "terminal_state": "done",
                    "dispatched_at": "2026-12-15T16:25:00Z"},
            "two": {"page": "p2", "status": "terminal", "terminal_state": "done",
                    "dispatched_at": "2026-12-15T16:25:00Z"}}}))
        progress = feed.scheduler_progress(state, NOW)
        self.assertEqual(2, progress["completed_pages"])
        self.assertAlmostEqual(2.0, progress["pages_per_hour"])
        self.assertAlmostEqual(113.0, progress["projected_pending_hours"])
        self.assertAlmostEqual(226 / 12, progress["target_pending_hours"])
        html = publisher.render_index(
            [{"page": p, "ordinal": n + 1, "evidence": "pending", "workflow": "-", "note": "", "html": None,
              "page_defect_count": None}
             for n, p in enumerate(self.pages)], "fixture", Counter({"pending": 449}))
        self.assertNotIn("projected_pending_hours", html)
        self.assertIn('id="qc-summary"', html)
        self.assertIn("No scheduler QC snapshot available", html)
        self.assertIn('text("working-cores","")', html)
        self.assertIn("cards.replaceChildren();return", html)

    def test_pipeline_separates_publication_evidence_from_workflow(self):
        release = self.root / "release.tsv"
        release.write_text("page\tordinal\tevidence\n"
                           "p1\t1\taccepted\n"
                           "p2\t2\tlegacy-completed\n"
                           "p3\t3\tpending\n"
                           "p4\t4\tpending\n")
        state = self.root / "scheduler.json"
        state.write_text(json.dumps({
            "tasks": {"one": {"page": "p3", "status": "terminal", "terminal_state": "done"}},
            "qc_pending": [{"page": "p3"}], "qc_inflights": [],
            "qc_history": [
                {"page": "p3", "qc_outcome": {"disposition": "CHANGES_REQUIRED"}},
                {"page": "p3", "qc_outcome": {"disposition": "PASS"}},
                {"page": "p4", "qc_outcome": {"disposition": "BLOCKED"}}]}))
        value = feed.pipeline_status(state, release)
        self.assertEqual(4, value["total_pages"])
        self.assertEqual(1, value["publication_evidence"]["legacy-completed"])
        self.assertEqual((1, 1, 1), (value["produced_pages"], value["input_blocked_pages"],
                                     value["qc_waiting_pages"]))
        self.assertEqual({"p3": "PASS", "p4": "BLOCKED"}, value["qc_dispositions"])
        self.assertEqual(1, value["qc_pass_pages"])

    def test_scheduler_rows_include_qc_in_the_same_core_total(self):
        state = self.root / "scheduler.json"
        state.write_text(json.dumps({"schema": "paperprinter-scheduler/v1", "tasks": {},
                                     "qc_inflights": [{"task_id": "one", "page": "p1",
                                                        "qc_job_id": "invoke-qc"}]}))
        rows = feed.scheduler_rows(state)
        self.assertEqual(("review", 4, "invoke-qc"),
                         (rows[0]["activity"], rows[0]["core_limit"], rows[0]["agency_job_id"]))

    def test_dispatched_blocked_render_is_in_the_same_live_core_total(self):
        state = self.root / "blocked-render.json"
        state.write_text(json.dumps({
            "schema": "paperprinter-blocked-render-step/v1",
            "intent": {"status": "dispatched", "dispatch/id": "blocked-render-p1-r0",
                       "agency_job_id": "bg-fixture", "process_pid": os.getpid(),
                       "dispatched_at": "2026-12-15T17:20:00Z",
                       "dispatch/parameters": {"page": "p1", "cores": [24, 25]}}}))
        rows, jobs = feed.blocked_render_rows(state)
        result = feed.build_feed(rows, jobs.__getitem__, {}, NOW)
        self.assertEqual((1, 2, "diagnostic render"),
                         (result["active_page_count"], result["bounded_cores"],
                          result["page_rows"][0]["activity"]))

    def test_terminal_blocked_render_does_not_plant_live_work(self):
        state = self.root / "blocked-render.json"
        state.write_text(json.dumps({
            "schema": "paperprinter-blocked-render-step/v1",
            "intent": {"status": "dispatched", "dispatch/id": "blocked-render-p1-r0",
                       "agency_job_id": "bg-fixture", "process_pid": 999999999,
                       "dispatched_at": "2026-12-15T17:20:00Z",
                       "dispatch/parameters": {"page": "p1", "cores": [24, 25]}}}))
        rows, jobs = feed.blocked_render_rows(state)
        result = feed.build_feed(rows, jobs.__getitem__, {}, NOW)
        self.assertEqual((0, 0), (result["active_page_count"], result["bounded_cores"]))

    def test_blocked_render_batch_decomposes_into_page_core_allocations(self):
        state = self.root / "blocked-render.json"
        state.write_text(json.dumps({
            "schema": "paperprinter-blocked-render-step/v1",
            "intent": {"status": "dispatched", "dispatch/id": "blocked-render-batch-r0",
                       "agency_job_id": "bg-batch", "process_pid": os.getpid(),
                       "dispatched_at": "2026-12-15T17:20:00Z",
                       "dispatch/parameters": {"page": "p1", "pages": ["p1", "p2", "p3", "p4"],
                                               "cores": list(range(16, 24))}}}))
        rows, jobs = feed.blocked_render_rows(state)
        result = feed.build_feed(rows, jobs.__getitem__, {}, NOW)
        self.assertEqual((4, 8, [2, 2, 2, 2]),
                         (result["active_page_count"], result["bounded_cores"],
                          [row["core_limit"] for row in result["page_rows"]]))

    def test_expired_legacy_lease_defers_to_valid_empty_scheduler_state(self):
        expired = self.row()
        expired["lease_expires_at_utc"] = "2026-12-15T18:24:00Z"
        self.write([expired], [])
        scheduler = self.root / "scheduler.json"
        scheduler.write_text(json.dumps({
            "schema": "paperprinter-scheduler/v1", "tasks": {}}))
        output = self.root / "live-status.json"
        args = SimpleNamespace(
            manifest=self.manifest, supplier=self.supplier, log=self.log,
            storage_root=self.storage, commit_repo=self.repo,
            scheduler_state=scheduler, output=output, allow_uncommitted=True,
            agency_url="http://agency", release_manifest=self.root / "release.tsv")
        args.release_manifest.write_text("page\tordinal\tevidence\n" +
            "\n".join(f"{page}\t{number}\tpending" for number, page in enumerate(self.pages, 1)) + "\n")

        self.assertEqual(0, feed.refresh(args))
        value = json.loads(output.read_text())
        self.assertEqual("ok", value["health"])
        self.assertEqual((0, 0), (value["active_page_count"], value["bounded_cores"]))
        self.assertEqual("excluded", value["source"]["legacy_attribution_recovery"]["status"])

        scheduler.unlink()
        self.assertEqual(1, feed.refresh(args))
        value = json.loads(output.read_text())
        self.assertEqual("unavailable", value["health"])
        self.assertIsNone(value["active_page_count"])
        self.assertIsNone(value["bounded_cores"])


if __name__ == "__main__":
    unittest.main()
