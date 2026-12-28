"""Exercise B2 against real, dated Git histories in temporary repositories."""

import contextlib
import io
import json
import os
import subprocess
import tempfile
import unittest
from datetime import datetime, timedelta, timezone
from pathlib import Path

import mission_status_check as check


class StatusCheck(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.repo = self.root / "fixture"
        self.path = self.repo / "holes/missions/M-test.md"
        self.path.parent.mkdir(parents=True)
        self.git("init", "-q")
        self.git("config", "user.name", "Fixture")
        self.git("config", "user.email", "fixture@example.invalid")
        self.now = datetime.now(timezone.utc)

    def git(self, *args, env=None):
        subprocess.run(["git", *args], cwd=self.repo, env=env, check=True)

    def commit(self, content, days):
        self.path.write_text(content)
        date = (self.now - timedelta(days=days)).isoformat()
        self.git("add", str(self.path))
        self.git("commit", "-qm", f"Day {days}", env=dict(
            os.environ, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date))

    def check(self, code, *, records=None, human=False):
        if records is None:
            records = {"M-test": str(self.path)}
        output = io.StringIO()
        errors = io.StringIO()
        with contextlib.redirect_stdout(output), contextlib.redirect_stderr(errors):
            actual = check.main([] if human else ["--json"], reader=lambda: records)
        self.assertEqual(actual, code, errors.getvalue())
        return output.getvalue() if human else json.loads(output.getvalue())

    def test_later_exit(self):
        first = "**Status:** IDENTIFY\n**Status:** DOCUMENT\n"
        self.commit(first, 3)
        self.commit(first + "**MAP exit:** evidence\n", 2)
        row, = self.check(1)["flagged"]
        self.assertEqual(row["rules"], ["later-phase exit after status"])
        self.assertEqual(row["phase"], "IDENTIFY")
        self.assertIn("the file records MAP exit at line 3", self.check(1, human=True))

    def test_exit_line_saying_not_met_is_not_an_exit(self):
        first = "**Status:** IDENTIFY\n"
        self.commit(first, 3)
        self.commit(first + "**MAP exit: Not met.** no answers yet\n"
                    "**DERIVE exit:** Not started.\n**ARGUE exit: Not started.**\n", 2)
        result = self.check(0)
        row, = result["not_flagged"]
        self.assertEqual(row["later_exits"], [])
        # the same file with a real exit is flagged, so the test can fail
        self.commit(first + "**MAP exit: Met.** both questions answered\n", 1)
        row, = self.check(1)["flagged"]
        self.assertEqual([e["phase"] for e in row["later_exits"]], ["MAP"])

    def test_activity(self):
        first = "**Status:** HEAD\n"
        self.commit(first, 14)
        self.commit(first + "body\n" * 25, 2)
        self.commit(first + "body\n" * 50, 1)
        row, = self.check(1)["flagged"]
        self.assertEqual(row["rules"], ["14-day rule"])
        self.assertEqual((len(row["commits"]), row["added"]), (2, 50))
        self.assertNotIn("the file records", self.check(1, human=True))

    def test_dated_headings(self):
        first = "**Status:** MAP 2020-01-01\n"
        self.commit(first, 20)
        self.commit(first + "## 2020-01-02\n", 2)
        self.commit(first + "## 2020-01-02\n## 2020-01-03\n", 1)
        row, = self.check(1)["flagged"]
        self.assertEqual(row["rules"], ["14-day rule"])
        self.assertEqual([h["line"] for h in row["later_headings"]], [2, 3])

    def test_not_flagged(self):
        first = "**Status:** MAP\n"
        self.commit(first, 20)
        self.commit(first + "body\n" * 50, 1)
        self.assertEqual(self.check(0)["counts"]["not_flagged"], 1)
        self.assertNotIn("M-test", self.check(0, human=True))

    def test_no_status(self):
        self.commit("# Mission\n", 1)
        self.assertIn("no **Status:** line", self.check(0, human=True))

    def test_no_phase(self):
        self.commit("**Status:** OPEN\n", 1)
        self.assertIn("no canonical lifecycle phase — 'OPEN'", self.check(0, human=True))

    def test_missing_repo(self):
        self.commit("**Status:** HEAD\n", 1)
        outside = self.root / "outside.md"
        outside.write_text("**Status:** HEAD\n")
        records = {"M-test": str(self.path), "M-outside": str(outside)}
        result = self.check(0, records=records)
        self.assertEqual(result["files_read"], 1)
        self.assertEqual(result["no_file"][0]["reason"], "outside any git repository")

    def test_missing_path_and_file(self):
        self.commit("**Status:** HEAD\n", 1)
        records = {"M-test": str(self.path), "M-absent": None,
                   "M-missing": str(self.repo / "missing.md")}
        result = self.check(0, records=records)
        self.assertEqual(result["counts"]["no_file"], 2)
        self.assertEqual(result["group_total"], 3)
        self.assertEqual(result["records_read"], 3)
        self.assertEqual(sum(result["counts"].values()), 3)
        output = self.check(0, records=records, human=True)
        self.assertIn("M-absent: no provenance path", output)
        self.assertIn("path is not a file", output)
        self.assertIn("Group total: 3", output)
        self.assertIn("Mission records read: 3", output)

    def test_directly_under_holes(self):
        self.path = self.repo / "holes/M-direct.md"
        self.commit("**Status:** IDENTIFY\n", 2)
        self.commit("**Status:** IDENTIFY\n**MAP exit:** evidence\n", 1)
        row, = self.check(1, records={"M-watcher-id": str(self.path)})["flagged"]
        self.assertEqual(row["mission"], "M-watcher-id")
        self.assertEqual(row["path"], str(self.path))

    def test_empty_store(self):
        result = self.check(2, records={})
        self.assertIn("no mission records", result["error"])

    def test_failed_store(self):
        def fail():
            raise check.ReadFailure("store unreachable")

        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
            self.assertEqual(check.main(["--json"], reader=fail), 2)

    def test_git_failure(self):
        self.path.write_text("**Status:** HEAD\n")
        result = self.check(2)
        self.assertEqual(result["files_read"], 1)
        self.assertIn("git blame", result["error"])
        self.assertEqual(result["group_total"], 0)
        self.assertEqual(result["records_read"], 1)

    def test_fresh_status_over_old_exit(self):
        old = "**Status:** HEAD\n**MAP exit:** evidence\n" + "body\n" * 50
        self.commit(old, 30)
        self.commit(old.replace("HEAD", "IDENTIFY"), 0)
        self.commit(old.replace("HEAD", "IDENTIFY") + "new\n" * 25, 0)
        self.commit(old.replace("HEAD", "IDENTIFY") + "new\n" * 50, 0)
        row, = self.check(0)["not_flagged"]
        self.assertEqual((row["age_days"], len(row["commits"]), row["added"]), (0, 2, 50))
        self.assertFalse(row["later_exits"][0]["after_status"])
        self.assertEqual(row["rules"], [])


if __name__ == "__main__":
    unittest.main()
