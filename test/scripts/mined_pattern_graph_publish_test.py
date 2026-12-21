import importlib.util
import os
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock


ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "mined_pattern_graph.py"


def load_script():
    spec = importlib.util.spec_from_file_location("mined_pattern_graph", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class PublishGraphTest(unittest.TestCase):
    def test_defaults_follow_code_root_precedence_and_home(self):
        script = load_script()
        wm = script.defaults({"FUTON_WM_CODE_ROOT": "/wm",
                              "FUTON_CODE_ROOT": "/general"}, "/users/rob")
        general = script.defaults({"FUTON_WM_CODE_ROOT": " ",
                                   "FUTON_CODE_ROOT": "/general"}, "/users/rob")
        home = script.defaults({}, "/users/rob")
        blank = script.defaults({"FUTON_WM_CODE_ROOT": "",
                                 "FUTON_CODE_ROOT": " "}, "/users/rob")
        self.assertEqual("/wm/futon3/library", wm["library"])
        self.assertEqual("/general/futon2", general["futon2_root"])
        self.assertEqual("/users/rob/code/storage/operator-turns/batches", home["batches"])
        self.assertEqual(home, blank)
        self.assertEqual("/users/rob/code/storage/operator-turns/mined-pattern-graph.json",
                         home["out"])

    def test_zone_defaults_and_explicit_flags_are_unchanged(self):
        script = load_script()
        zone = script.parse_args([], {}, "/home/joe")
        self.assertEqual("/home/joe/code/storage/operator-turns/batches", zone.batches)
        self.assertEqual("/home/joe/code/futon3/library", zone.library)
        self.assertEqual("/home/joe/code/storage/operator-turns/mined-pattern-graph.json", zone.out)
        self.assertEqual("/home/joe/code/futon2", zone.futon2_root)
        self.assertEqual("/home/joe/code/storage/operator-turns/pattern-graph-diffs/applied", zone.diffs)
        explicit = script.parse_args(["--batches", "/b", "--library", "/l",
                                      "--out", "/o", "--futon2-root", "/f",
                                      "--diffs", "/d"], {}, "/home/joe")
        self.assertEqual(("/b", "/l", "/o", "/f", "/d"),
                         (explicit.batches, explicit.library, explicit.out,
                          explicit.futon2_root, explicit.diffs))

    def test_relative_output_is_resolved_before_futon2_subprocess(self):
        script = load_script()
        with tempfile.TemporaryDirectory() as caller, tempfile.TemporaryDirectory() as futon2:
            old = os.getcwd()
            os.chdir(caller)
            try:
                with mock.patch.object(script.subprocess, "run",
                                       return_value=subprocess.CompletedProcess([], 0, "{:status :published}", "")) as run:
                    script.publish_graph({"records": 0}, "relative.json", futon2)
            finally:
                os.chdir(old)
        self.assertEqual(str(Path(caller) / "relative.json"), run.call_args.args[0][-1])
        self.assertEqual(futon2, run.call_args.kwargs["cwd"])

    def test_publication_failure_keeps_typed_stdout(self):
        script = load_script()
        with tempfile.TemporaryDirectory() as root, \
             mock.patch.object(script.subprocess, "run",
                               return_value=subprocess.CompletedProcess([], 1, "{:status :refused :kind :bad-pin}", "")):
            with self.assertRaisesRegex(RuntimeError, "bad-pin"):
                script.publish_graph({"records": 0}, str(Path(root) / "graph.json"), root)


if __name__ == "__main__":
    unittest.main()
