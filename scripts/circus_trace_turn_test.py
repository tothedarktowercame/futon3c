#!/usr/bin/env python3
"""Tests for scripts/circus_trace_turn.py against a fixture HTTP server."""

import json
import os
import subprocess
import sys
import threading
import unittest
from http.server import BaseHTTPRequestHandler, HTTPServer
from urllib.parse import urlparse, parse_qs

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPT = os.path.join(HERE, "circus_trace_turn.py")

TURN = "turn-FIXTURE1"

EVENT_RECORDED = {"kind": "event", "turn": TURN, "event": "recorded",
                  "at": "2027-01-01T10:00:00.000Z"}
SPAN_LU = {"kind": "span", "turn": TURN, "animal": "lu",
           "start": "2027-01-01T10:00:00.100Z",
           "end": "2027-01-01T10:00:30.800Z", "ms": 30700, "outcome": "ok",
           "failure": None,
           "detail": {"source": "驴", "pool_n": 20, "votes_shown": 8,
                      "model_outcome": None}}
EVENT_READING = {"kind": "event", "turn": TURN, "event": "reading",
                 "at": "2027-01-01T10:01:00.500Z"}
SPAN_SERPENT = {"kind": "span", "turn": TURN, "animal": "serpent",
                "start": "2027-01-01T10:01:00.500Z",
                "end": "2027-01-01T10:01:04.500Z", "ms": 4000,
                "outcome": "ok", "failure": None,
                "detail": {"status": "published",
                           "requested-by": TURN}}
SPAN_FAILED = {"kind": "span", "turn": TURN, "animal": "hou",
               "start": "2027-01-01T10:01:05.000Z",
               "end": "2027-01-01T10:01:06.000Z", "ms": 1000,
               "outcome": "failed", "failure": "hou/reader-timeout",
               "detail": {}}

ALL_LINES = [EVENT_RECORDED, SPAN_LU, EVENT_READING, SPAN_SERPENT]
FAILED_LINES = ALL_LINES + [SPAN_FAILED]

RECORD_PENDING = {"ok": True, "record": {"analysis_status": "requested",
                                         "happened_summary": None,
                                         "pattern_use": None}}
RECORD_TERMINAL = {"ok": True,
                   "record": {"analysis_status": "analyzed",
                              "happened_summary": "did the thing",
                              "pattern_use": {
                                  "pattern": "c-x/read-first",
                                  "outcome": "applied",
                                  "pick_source": "embedding"}}}


def make_handler(lines_batches, records, other_turn_lines=None):
    """Handler serving trace lines in successive batches per call count."""
    class Handler(BaseHTTPRequestHandler):
        calls = {"trace": 0}

        def log_message(self, *_args):
            pass

        def _json(self, body):
            data = json.dumps(body).encode()
            self.send_response(200)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        def do_GET(self):
            url = urlparse(self.path)
            if url.path == "/api/alpha/circus/trace":
                turn = parse_qs(url.query).get("turn", [""])[0]
                n = self.calls["trace"]
                self.calls["trace"] += 1
                if turn != TURN:
                    self._json({"turn": turn, "lines": other_turn_lines or []})
                    return
                batch = lines_batches[min(n, len(lines_batches) - 1)]
                self._json({"turn": turn, "lines": batch})
            elif url.path.startswith("/api/alpha/xiang/turns/"):
                n = self.calls["trace"]
                record = records[min(max(n - 1, 0), len(records) - 1)]
                self._json(record)
            else:
                self.send_error(404)

    return Handler


class Fixture:
    def __init__(self, handler):
        self.server = HTTPServer(("127.0.0.1", 0), handler)
        self.thread = threading.Thread(target=self.server.serve_forever,
                                       daemon=True)
        self.thread.start()
        self.base = f"http://127.0.0.1:{self.server.server_address[1]}"

    def stop(self):
        self.server.shutdown()
        self.server.server_close()
        self.thread.join(timeout=5)


def run_script(base, turn=TURN, extra=()):
    return subprocess.run(
        [sys.executable, SCRIPT, turn, "--base", base,
         "--poll-s", "0.1", "--quiet-s", "0.4"] + list(extra),
        capture_output=True, text=True, timeout=60)


class CircusTraceTurnTest(unittest.TestCase):
    def test_settles_clean_exit_0_with_timeline_and_summary(self):
        fixture = Fixture(make_handler(
            [[EVENT_RECORDED, SPAN_LU], ALL_LINES],
            [RECORD_PENDING, RECORD_TERMINAL]))
        try:
            r = run_script(fixture.base)
        finally:
            fixture.stop()
        self.assertEqual(0, r.returncode, r.stderr + r.stdout)
        lines = r.stdout.splitlines()
        # Timeline, relative to the recorded event, each line printed once.
        self.assertIn("+0.0s  event recorded", lines)
        self.assertTrue(any(l.startswith("+0.1s  驴  ok")
                            and "30.7s" in l
                            and "pool_n=20" in l
                            and "votes_shown=8" in l
                            and "source=驴" in l
                            and "model_outcome" not in l
                            for l in lines), r.stdout)
        self.assertIn("+60.5s  event reading", lines)
        self.assertTrue(any(l.startswith("+60.5s  蜴  ok")
                            and "4.0s" in l and "status=published" in l
                            for l in lines), r.stdout)
        # Each fixture line exactly once, in order.
        timeline = [l for l in lines if l.startswith("+")]
        self.assertEqual(4, len(timeline), r.stdout)
        # Summary.
        self.assertIn("summary: end-to-end 60.5s over 4 lines (2 spans)",
                      lines)
        self.assertIn("summary: 驴 lu x1 30700ms ok", lines)
        self.assertIn("summary: 蜴 serpent x1 4000ms ok", lines)
        self.assertIn("summary: no failed spans", lines)
        self.assertIn("summary: vote outcome=applied "
                      "pattern=c-x/read-first pick_source=embedding", lines)
        # The other turn's lines never appear.
        self.assertNotIn("turn-OTHER", r.stdout)

    def test_failed_span_exits_1(self):
        fixture = Fixture(make_handler(
            [FAILED_LINES], [RECORD_TERMINAL]))
        try:
            r = run_script(fixture.base)
        finally:
            fixture.stop()
        self.assertEqual(1, r.returncode, r.stderr + r.stdout)
        self.assertIn("summary: FAILED hou: hou/reader-timeout",
                      r.stdout.splitlines())
        self.assertTrue(any("failed" in l and "failure: hou/reader-timeout" in l
                            for l in r.stdout.splitlines() if l.startswith("+")),
                        r.stdout)

    def test_timeout_exits_2(self):
        fixture = Fixture(make_handler(
            [[EVENT_RECORDED]], [RECORD_PENDING]))
        try:
            r = run_script(fixture.base, extra=["--timeout-s", "1.0"])
        finally:
            fixture.stop()
        self.assertEqual(2, r.returncode, r.stderr + r.stdout)
        self.assertTrue(any(l.startswith("summary: TIMEOUT")
                            for l in r.stdout.splitlines()), r.stdout)

    def test_other_turns_lines_are_filtered(self):
        other = [dict(EVENT_RECORDED, turn="turn-OTHER")]
        fixture = Fixture(make_handler(
            [ALL_LINES], [RECORD_TERMINAL], other_turn_lines=other))
        try:
            r = run_script(fixture.base)
        finally:
            fixture.stop()
        self.assertEqual(0, r.returncode, r.stderr + r.stdout)
        self.assertNotIn("turn-OTHER", r.stdout)


if __name__ == "__main__":
    unittest.main()
