#!/usr/bin/env python3

import json
import tempfile
import unittest
from pathlib import Path

import cascade_dispatch_guard as guard


MODEL = {"admission_fixtures": [
    {"id": "admission/repair", "decision": "allow-typed-exception"},
    {"id": "admission/unassessed", "decision": "refuse"},
]}


class DispatchGuardTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="cascade-dispatch-")
        self.ledger = Path(self.tmp.name) / "leases.jsonl"

    def tearDown(self):
        self.tmp.cleanup()

    def test_exact_conflicting_mutating_lease_is_refused(self):
        guard.open_lease(self.ledger, MODEL, lease_id="l1", task_id="task/x", actor="a",
                         role="author", certificate="admission/repair", mutating=True)
        with self.assertRaisesRegex(guard.Refusal, "incompatible-mutating-lease-active"):
            guard.open_lease(self.ledger, MODEL, lease_id="l2", task_id="task/x", actor="b",
                             role="integrator", certificate="admission/repair", mutating=True)

    def test_refusing_or_missing_certificate_cannot_open_mutating_work(self):
        for lease_id, certificate in (("l1", None), ("l2", "admission/unassessed")):
            with self.assertRaisesRegex(guard.Refusal, "mutating-work-needs-admitting-certificate"):
                guard.open_lease(self.ledger, MODEL, lease_id=lease_id, task_id="task/x", actor="a",
                                 role="author", certificate=certificate, mutating=True)

    def test_review_and_read_only_do_not_conflict_with_author(self):
        guard.open_lease(self.ledger, MODEL, lease_id="l1", task_id="task/x", actor="a",
                         role="author", certificate="admission/repair", mutating=True)
        guard.open_lease(self.ledger, MODEL, lease_id="l2", task_id="task/x", actor="r",
                         role="reviewer", certificate=None, mutating=False)
        guard.open_lease(self.ledger, MODEL, lease_id="l3", task_id="task/x", actor="c",
                         role="read-only", certificate=None, mutating=False)
        self.assertEqual(3, len(guard.active_leases([
            json.loads(line) for line in self.ledger.read_text().splitlines()])))

    def test_close_allows_later_mutating_lease(self):
        guard.open_lease(self.ledger, MODEL, lease_id="l1", task_id="task/x", actor="a",
                         role="author", certificate="admission/repair", mutating=True)
        guard.close_lease(self.ledger, lease_id="l1", actor="a")
        guard.open_lease(self.ledger, MODEL, lease_id="l2", task_id="task/x", actor="b",
                         role="integrator", certificate="admission/repair", mutating=True)


if __name__ == "__main__":
    unittest.main()
