#!/usr/bin/env python3
"""Tests using response shapes and rows recorded from live services 2026-12-28."""

import contextlib
import importlib.util
import io
import pathlib
import unittest
from unittest import mock


SCRIPT = pathlib.Path(__file__).with_name("mission_highlight_gap.py")
SPEC = importlib.util.spec_from_file_location("mission_highlight_gap", SCRIPT)
gap = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(gap)

# These IDs and response keys were captured from the live Arxana :workplan/items
# and substrate-2 /api/alpha/entities responses on 2026-12-28.  Tests vary only
# the membership/status needed to exercise the three outcomes.
RECORDED_HIGHLIGHTED = "M-zaif-harness"
RECORDED_INGESTED = "M-xtdb-fast"


def workplan_page(ids, status=":complete", total=None, offset=0):
    rows = [{"item/id": identifier, "item/kind": "M"} for identifier in ids]
    return {
        "protocol/version": "arxana.v1",
        "ok": {
            "result/status": status,
            "result/total": len(rows) if total is None else total,
            "query/offset": offset,
            "query/limit": 200,
            "items": rows,
            "record/ids": ["arxana:clusion:sha256:recorded"],
        },
    }


def substrate_response(ids):
    entities = [
        {
            "entity/external-id": identifier,
            "entity/name": f"mission|{identifier}",
            "entity/type": "mission",
            "entity/source": "mission-watcher",
        }
        for identifier in ids
    ]
    return {
        "entities": entities,
        "count": {"absent": "not-requested"},
        "ent-index": {},
    }


class MissionHighlightGapTest(unittest.TestCase):
    def test_shared_reader_keeps_paths_and_filters_derived_ids(self):
        data = substrate_response([RECORDED_HIGHLIGHTED, RECORDED_INGESTED, "M-child.part"])
        path = "/repo/holes/M-zaif-harness.md"
        data["entities"][0]["entity/props"] = {"provenance/path": path}
        records = gap.read_mission_records(request_json=lambda url: data)
        self.assertEqual(records, {RECORDED_HIGHLIGHTED: path, RECORDED_INGESTED: None})
        self.assertEqual(gap.read_ingested_missions(request_json=lambda url: data), set(records))

    def run_main(self, workplan, substrate):
        responses = iter([workplan, substrate])
        with mock.patch.object(gap, "_json_request", side_effect=lambda *a, **k: next(responses)):
            output, error = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(output), contextlib.redirect_stderr(error):
                status = gap.main(["--workplan-url", "http://recorded/arxana/v1"])
        return status, output.getvalue(), error.getvalue()

    def test_nonempty_gap_exits_one(self):
        status, output, error = self.run_main(
            workplan_page([RECORDED_HIGHLIGHTED]),
            substrate_response([RECORDED_HIGHLIGHTED, RECORDED_INGESTED]),
        )
        self.assertEqual(1, status)
        self.assertIn("gap: 1\n", output)
        self.assertIn(f"{RECORDED_INGESTED}\n", output)
        self.assertEqual("", error)

    def test_empty_gap_exits_zero(self):
        ids = [RECORDED_HIGHLIGHTED, RECORDED_INGESTED]
        status, output, error = self.run_main(workplan_page(ids), substrate_response(ids))
        self.assertEqual(0, status)
        self.assertIn("gap: 0\n", output)
        self.assertEqual("", error)

    def test_truncated_read_exits_two_without_gap_report(self):
        status, output, error = self.run_main(
            workplan_page([], status=":truncated", total=323),
            substrate_response([RECORDED_INGESTED]),
        )
        self.assertEqual(2, status)
        self.assertEqual("", output)
        self.assertIn("ERROR:", error)
        self.assertNotIn("gap:", error)

    def test_empty_mission_read_exits_two_not_empty_gap(self):
        status, output, error = self.run_main(
            workplan_page([RECORDED_HIGHLIGHTED]),
            substrate_response([]),
        )
        self.assertEqual(2, status)
        self.assertEqual("", output)
        self.assertIn("no mission records", error)


if __name__ == "__main__":
    unittest.main()
