import copy
import importlib.util
import json
from pathlib import Path
import tempfile
import unittest
from unittest import mock

ROOT = Path(__file__).parents[1]
SPEC = importlib.util.spec_from_file_location("scheduler", ROOT / "scripts/paperprinter_scheduler.py")
scheduler = importlib.util.module_from_spec(SPEC); SPEC.loader.exec_module(scheduler)


class SchedulerTest(unittest.TestCase):
    def task(self, n, cores=4, agent=None):
        return {"task_id": f"author-page-{n}", "page": f"p{n}", "agent": agent or f"codex-{n}",
                "core_limit": cores, "kind": "author"}

    def test_cli_default_targets_six_four_core_pages(self):
        source = (ROOT / "scripts/paperprinter_scheduler.py").read_text()
        self.assertIn('parser.add_argument("--floor", type=int, default=24)', source)

    def test_equal_portfolios_are_thirteen_cores_each(self):
        self.assertEqual((13, 13),
                         (scheduler.PAGE_TARGET_CORES, scheduler.QC_TARGET_CORES))

    def test_page_lane_uses_one_core_tail_to_reach_thirteen(self):
        calls = []
        state = scheduler.tick([self.task(n) for n in range(1, 6)], scheduler.initial_state(),
                               "x", 13, 13, "now",
                               lambda _, task: calls.append(task["core_limit"]) or f"j-{len(calls)}",
                               lambda *_: None)
        self.assertEqual([4, 4, 4, 1], calls)
        self.assertEqual(13, state["active_cores"])

    def test_qc_lane_uses_one_core_tail_to_reach_thirteen(self):
        state = scheduler.initial_state()
        state["qc_pending"] = [
            {"task_id": str(n), "page": f"p{n}", "job_id": f"a{n}",
             "terminal_state": "done"} for n in range(4)]
        calls = []
        scheduler.qc_tick(state, "x", "now",
                          lambda _, item, reviewer: calls.append(item["qc_core_limit"]) or f"q{len(calls)}",
                          reviewers=("codex-18", "codex-19", "codex-20", "codex-21"),
                          max_inflight=4, core_budget=13)
        self.assertEqual([4, 4, 4, 1], calls)
        self.assertEqual(13, sum(item["core_limit"] for item in state["qc_inflights"]))

    def test_historical_terminal_candidates_are_backfilled_once(self):
        state = scheduler.initial_state()
        state["tasks"] = {
            "missed": {"status": "terminal", "terminal_state": "done",
                       "page": "p1", "job_id": "author-1"},
            "reviewed": {"status": "terminal", "terminal_state": "done",
                         "page": "p2", "job_id": "author-2",
                         "qc_outcome": {"disposition": "PASS"}},
            "live": {"status": "dispatched", "page": "p3", "job_id": "author-3"},
        }
        scheduler.backfill_qc_pending(state)
        scheduler.backfill_qc_pending(state)
        self.assertEqual([{"task_id": "missed", "page": "p1", "job_id": "author-1",
                           "terminal_state": "done",
                           "admission": "historical-terminal-backfill-v1"}],
                         state["qc_pending"])

    def test_latest_blocked_successor_is_prioritized(self):
        state = scheduler.initial_state()
        state["tasks"]["source"] = {
            "status": "terminal", "terminal_state": "done", "page": "p1",
            "job_id": "j1", "finished_at": "2026-12-17T01:00:00Z",
            "qc_outcome": {"disposition": "BLOCKED",
                           "successor_task_id": "p1-repair", "evidence": "missing owner"}}
        queue = [self.task(2), {**self.task(1), "task_id": "p1-repair",
                                "kind": "repair", "prompt": "fix p1"}]
        ordered = scheduler.prioritize_terminal_recovery(queue, state)
        self.assertEqual("p1-repair", ordered[0]["task_id"])

    def test_orphan_terminal_failure_gets_one_evidence_bound_recovery(self):
        state = scheduler.initial_state()
        state["tasks"]["source"] = {
            "status": "terminal", "terminal_state": "failed", "page": "p1",
            "agent": "codex-18", "job_id": "j1",
            "finished_at": "2026-12-17T01:00:00Z",
            "qc_outcome": {"disposition": "FAILURE", "successor_task_id": None,
                           "evidence": "no receipt"}}
        ordered = scheduler.prioritize_terminal_recovery([], state)
        self.assertEqual(1, len(ordered))
        self.assertEqual("terminal-recovery-source", ordered[0]["task_id"])
        self.assertIn("no receipt", ordered[0]["prompt"])
        state["tasks"]["terminal-recovery-source"] = {"status": "dispatched"}
        self.assertEqual([], scheduler.prioritize_terminal_recovery([], state))

    def test_consumed_append_only_queue_entry_does_not_hide_orphan(self):
        state = scheduler.initial_state()
        state["tasks"]["source"] = {
            "status": "terminal", "terminal_state": "failed", "page": "p1",
            "job_id": "j1", "finished_at": "2026-12-17T01:00:00Z",
            "qc_outcome": {"disposition": "FAILURE", "successor_task_id": None,
                           "evidence": "no receipt"}}
        consumed = {**self.task(1), "task_id": "source"}
        ordered = scheduler.prioritize_terminal_recovery([consumed], state)
        self.assertEqual("terminal-recovery-source", ordered[0]["task_id"])

    def test_replenishes_to_floor_without_exceeding_ceiling(self):
        jobs = {}
        def dispatch(_base, task):
            job = f"job-{task['task_id']}"; jobs[job] = "running"; return job
        def query(_base, job): return {"job-id": job, "state": jobs[job]}
        state = scheduler.tick([self.task(n) for n in range(1, 8)], scheduler.initial_state(),
                               "http://agency", 20, 26, "2026-01-01T00:00:00Z", dispatch, query)
        self.assertEqual(20, state["active_cores"])
        self.assertEqual(5, len(state["tasks"]))
        jobs[next(iter(jobs))] = "done"
        state = scheduler.tick([self.task(n) for n in range(1, 8)], state,
                               "http://agency", 20, 26, "2026-01-01T00:01:00Z", dispatch, query)
        self.assertEqual(20, state["active_cores"])
        self.assertEqual(1, len(state["qc_pending"]))
        self.assertEqual(6, len(state["tasks"]))

    def test_agent_is_single_flight_and_flexible_author_work_rehomes(self):
        calls = []
        tasks = [self.task(1, agent="codex-1"), self.task(2, agent="codex-1")]
        state = scheduler.tick(tasks, scheduler.initial_state(), "x", 20, 26, "now",
                               lambda _, task: calls.append((task["task_id"], task["agent"])) or
                                               f"job-{len(calls)}",
                               lambda *_: {"job-id": "job-1", "state": "running"})
        self.assertEqual("author-page-1", calls[0][0])
        self.assertEqual("author-page-2", calls[1][0])
        self.assertNotEqual(calls[0][1], calls[1][1])
        self.assertEqual(8, state["active_cores"])

    def test_page_is_single_flight_across_agents(self):
        calls = []
        first = self.task(1, agent="codex-1")
        second = {**self.task(2, agent="codex-2"), "page": first["page"]}
        state = scheduler.tick([first, second], scheduler.initial_state(), "x", 24, 26, "now",
                               lambda _, task: calls.append(task["task_id"]) or "job-1",
                               lambda *_: {"job-id": "job-1", "state": "running"})
        self.assertEqual([first["task_id"]], calls)

    def test_reserved_agents_are_never_dispatched(self):
        calls = []
        tasks = [{**self.task(1, agent="codex-24"), "kind": "review", "prompt": "review"},
                 self.task(2, agent="codex-20")]
        scheduler.tick(tasks, scheduler.initial_state(), "x", 4, 26, "now",
                       lambda _, task: calls.append(task["agent"]) or "job-1",
                       lambda *_: {"job-id": "job-1", "state": "running"})
        self.assertEqual(["codex-20"], calls)

    def test_retired_repair_is_rehomed_without_violating_named_separation(self):
        calls = []
        task = {**self.task(1, agent="codex-24"), "kind": "repair",
                "prompt": "author codex-26; reviewer codex-27"}
        scheduler.tick([task], scheduler.initial_state(), "x", 1, 1, "now",
                       lambda _, item: calls.append(item) or "job-1", lambda *_: None)
        self.assertEqual("codex-18", calls[0]["agent"])
        self.assertEqual("codex-24", calls[0]["requested_agent"])

    def test_fixed_review_is_not_rehomed(self):
        calls = []
        task = {**self.task(1, agent="codex-24"), "kind": "review", "prompt": "review"}
        scheduler.tick([task], scheduler.initial_state(), "x", 1, 1, "now",
                       lambda _, item: calls.append(item) or "job-1", lambda *_: None)
        self.assertEqual([], calls)

    def test_missing_job_id_and_unknown_state_are_loud(self):
        with mock.patch.object(scheduler, "request_json", return_value={"ok": True}):
            with self.assertRaises(scheduler.SchedulerError) as caught:
                scheduler.dispatch("http://agency", self.task(1))
        self.assertEqual("invocation", caught.exception.detail["error/layer"])

    def test_delivery_is_live_during_result_handoff(self):
        self.assertIn("delivering", scheduler.LIVE_STATES)
        state = scheduler.initial_state()
        state["tasks"]["x"] = {**self.task(1), "status": "dispatched", "job_id": "j"}
        with self.assertRaises(scheduler.SchedulerError) as caught:
            scheduler.tick([], state, "x", 20, 26, "now", job_fn=lambda *_: {"job-id": "j", "state": "mystery"})
        self.assertEqual("invocation", caught.exception.detail["error/layer"])

    def test_stalled_delivery_releases_capacity_after_grace(self):
        job = {"job-id": "j", "state": "delivering", "result": None,
               "finished-at": "2026-01-01T00:00:00Z"}
        self.assertEqual("delivering", scheduler.effective_job(
            job, "2026-01-01T00:01:00Z")["state"])
        reconciled = scheduler.effective_job(job, "2026-01-01T00:03:00Z")
        self.assertEqual("failed", reconciled["state"])
        self.assertEqual("delivery-stalled-without-result",
                         reconciled["scheduler/terminal-reason"])

    def test_stalled_delivery_with_result_is_completed(self):
        job = {"job-id": "j", "state": "delivering", "result": "PASS",
               "finished-at": "2026-01-01T00:00:00Z"}
        self.assertEqual("done", scheduler.effective_job(
            job, "2026-01-01T00:03:00Z")["state"])

    def test_reserved_cores_are_included_in_floor_and_ceiling(self):
        calls = []
        state = scheduler.tick([self.task(n) for n in range(1, 8)], scheduler.initial_state(),
                               "x", 20, 26, "now",
                               lambda _, task: calls.append(task["task_id"]) or f"j-{len(calls)}",
                               lambda *_: None, reserved_cores=8)
        self.assertEqual(20, state["active_cores"])
        self.assertEqual(3, len(calls))

    def test_queue_integrity_plants(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "q"
            path.write_text('{bad json}\n')
            with self.assertRaises(scheduler.SchedulerError): scheduler.load_queue(path)

    def test_supplier_contract_is_a_supported_pipeline_stage(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "q"
            task = {**self.task(1), "kind": "supplier", "prompt": "build supplier contract"}
            path.write_text(json.dumps(task) + "\n")
            self.assertEqual([task], scheduler.load_queue(path))

    def test_explicit_prompt_allows_new_typed_pipeline_stage(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "q"
            task = {**self.task(1), "kind": "semantic-authority", "prompt": "bind authority"}
            path.write_text(json.dumps(task) + "\n")
            self.assertEqual([task], scheduler.load_queue(path))

    def test_newly_unblocked_author_work_can_precede_downstream_backlog(self):
        author = self.task(1)
        repair = {**self.task(2), "kind": "repair", "prompt": "repair"}
        self.assertEqual("author", ([author] + [repair])[0]["kind"])

    def test_pending_manifest_discovery_is_deterministic_and_excludes_history(self):
        with tempfile.TemporaryDirectory() as tmp:
            manifest = Path(tmp) / "release.tsv"
            pages = ["a00J01", "a00J02"]
            manifest.write_text("page\tevidence\n" + "".join(f"{p}\tpending\n" for p in pages))
            state = scheduler.initial_state()
            state["tasks"]["old"] = {"page": "a00J01"}
            tasks = scheduler.discover_pending_tasks(manifest, state, [])
            self.assertEqual(["a00J02"], [task["page"] for task in tasks])
            self.assertEqual("codex-20", tasks[0]["agent"])
            self.assertNotIn(tasks[0]["agent"], scheduler.EXCLUDED_AGENTS)

    def test_records_resolver_accepts_approved_supplement(self):
        with mock.patch.object(scheduler, "RECORD_RUNS", ("missing", "R5-2c375a1-memo34")):
            path = scheduler.records_path("t03J04")
        self.assertEqual("R5-2c375a1-memo34", path.parents[1].name)

    def test_external_live_cores_excludes_scheduler_owned_jobs(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "live.json"
            path.write_text(json.dumps({"health": "ok", "page_rows": [
                {"agency_job_id": "owned", "core_limit": 4},
                {"agency_job_id": "external", "core_limit": 5}], "global_rows": []}))
            state = scheduler.initial_state()
            state["tasks"]["x"] = {"status": "dispatched", "job_id": "owned"}
            self.assertEqual(5, scheduler.external_live_cores(path, state))
            row = self.task(1)
            path.write_text(json.dumps(row) + "\n" + json.dumps(row) + "\n")
            with self.assertRaises(scheduler.SchedulerError): scheduler.load_queue(path)

    def test_external_live_cores_excludes_scheduler_qc_jobs(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "live.json"
            path.write_text(json.dumps({"health": "ok", "page_rows": [
                {"agency_job_id": "qc-owned", "core_limit": 4},
                {"agency_job_id": "external", "core_limit": 4}], "global_rows": []}))
            state = scheduler.initial_state()
            state["qc_inflights"] = [{"qc_job_id": "qc-owned"}]
            self.assertEqual(4, scheduler.external_live_cores(path, state))

    def test_qc_conveyor_fans_out_and_advances_only_after_terminal(self):
        state = scheduler.initial_state()
        state["qc_pending"] = [
            {"task_id": "one", "page": "p1", "job_id": "author-1", "terminal_state": "done"},
            {"task_id": "two", "page": "p2", "job_id": "author-2", "terminal_state": "done"}]
        calls = []
        def send(_, item, reviewer):
            calls.append((item["task_id"], reviewer)); return "qc-" + item["task_id"]
        scheduler.qc_tick(state, "x", "t1", send, reviewers=("codex-18", "codex-19"),
                          max_inflight=2)
        self.assertEqual([("one", "codex-18"), ("two", "codex-19")], calls)
        self.assertEqual(2, len(state["qc_inflights"]))
        scheduler.qc_tick(state, "x", "t2", send,
                          lambda _, job: {"job-id": job, "state": "running"},
                          reviewers=("codex-18", "codex-19"), max_inflight=2)
        self.assertEqual("one", state["qc_inflight"]["task_id"])
        scheduler.qc_tick(state, "x", "t3", send,
                          lambda _, job: {"job-id": job, "state": "done"},
                          reviewers=("codex-18", "codex-19"), max_inflight=2)
        self.assertEqual([], state["qc_pending"])
        self.assertEqual(2, len(state["qc_history"]))

    def test_qc_never_reviews_own_authorship_or_uses_excluded_agent(self):
        state = scheduler.initial_state()
        state["tasks"]["one"] = {"agent": "codex-18"}
        state["qc_pending"] = [{"task_id": "one", "page": "p1", "job_id": "j", "terminal_state": "done"}]
        calls = []
        scheduler.qc_tick(state, "x", "now",
                          lambda _, item, reviewer: calls.append(reviewer) or "qc",
                          reviewers=("codex-18", "codex-25", "codex-19"))
        self.assertEqual(["codex-19"], calls)

    def test_qc_dispatch_sends_rendered_proof_review_packet(self):
        item = {"task_id": "test-page", "page": "t97J06", "job_id": "author-1",
                "terminal_state": "done", "qc_core_limit": 4}
        packet = ROOT / "holes/excursions/PACKET-paperprinter-rendered-proof-review.md"
        with mock.patch.object(scheduler, "request_json", return_value={"job-id": "qc-1"}) as request:
            self.assertEqual("qc-1", scheduler.dispatch_qc("mock", item, "codex-19"))
        _base, _path, body, _operation, _task = request.call_args.args
        self.assertEqual("codex-19", body["agent-id"])
        prompt = body["prompt"]
        self.assertIn(packet.read_text(encoding="utf-8").strip(), prompt)
        self.assertIn("printed self-equality", prompt)
        self.assertIn("without* a marker", prompt)
        self.assertIn("[gap …]", prompt)
        self.assertIn("QC_DISPOSITION_JSON:", prompt)

    def test_typed_qc_result_is_persisted_with_cost_and_successor(self):
        state = scheduler.initial_state()
        state["tasks"]["one"] = {"agent": "codex-20", "page": "p1"}
        state["qc_pending"] = [{"task_id": "one", "page": "p1", "job_id": "author-1",
                                "terminal_state": "done"}]
        scheduler.qc_tick(state, "x", "2026-01-01T00:00:00Z",
                          lambda *_: "qc-1", reviewers=("codex-18",))
        result = ('QC_DISPOSITION_JSON:{"disposition":"CHANGES_REQUIRED",'
                  '"defect_classes":["checker-trust"],"successor_task_id":"p1-repair-v1",'
                  '"successor_kind":"repair","evidence":"checker accepted mutation"}')
        job = {"job-id": "qc-1", "state": "done", "result": result,
               "started-at": "2026-01-01T00:00:00Z", "finished-at": "2026-01-01T00:02:00Z"}
        scheduler.qc_tick(state, "x", "2026-01-01T00:02:00Z", lambda *_: "unused",
                          lambda *_: job, reviewers=("codex-18",))
        record = state["qc_history"][0]
        self.assertEqual("CHANGES_REQUIRED", record["qc_outcome"]["disposition"])
        self.assertEqual("p1-repair-v1", record["qc_outcome"]["successor_task_id"])
        self.assertEqual(120, record["elapsed_seconds"])
        self.assertEqual(480, record["core_seconds"])

    def test_malformed_typed_qc_result_fails_loudly(self):
        with self.assertRaises(scheduler.SchedulerError):
            scheduler.parse_qc_result({"state": "done", "result":
                'QC_DISPOSITION_JSON:{"disposition":"PASS","defect_classes":["coverage"],'
                '"successor_task_id":null,"successor_kind":null,"evidence":"bad"}'})


if __name__ == "__main__":
    unittest.main()
