"""Regression test: a cascade dispatch refuses at the sender, not at the receiver.

library/象/言即行 puts the illocutionary type on the envelope and the content in
the cascade, and requires that a receiver who cannot act on what arrived refuse
with a typed reason rather than guess. --cascade applies that rule one step
earlier: a cascade whose ids do not resolve, whose parens do not balance, or
whose holes are untyped never leaves the sender.

The failure this guards against is the one that cost a dispatch on 2026-09-23:
a bell that arrived looking fine, was acted on as far as it could be, and
reported done.

Run: python3 test/agency_send_cascade_test.py
"""
import io, json, os, runpy, subprocess, sys, tempfile
from contextlib import redirect_stderr, redirect_stdout
from types import SimpleNamespace
from unittest.mock import patch

HERE = os.path.dirname(os.path.abspath(__file__))
SEND = os.path.join(HERE, os.pardir, "scripts", "agency_send.py")

GOOD = """(cascade demo
  (join reserve-and-hand-over
    (cascade-construction/hand-over-when-acting-is-worth-more :to zai-2)
    (translation/route-the-untranslatable :on-refusal typed))
  (HOLE-1 :wanted "a pattern for queueing behind another agent's work"
          :in-hand "one recorded instance"
          :discharge "a second independent occurrence"))
"""

BAD_ID = "(cascade x (cascade-construction/no-such-pattern))\n"
BAD_PARENS = "(cascade x (translation/route-the-untranslatable)\n"
BAD_HOLE = '(cascade x (HOLE-1 :wanted "something unnamed"))\n'


def run(cascade, stdin=""):
    with tempfile.NamedTemporaryFile("w", suffix=".cascade", delete=False) as fh:
        fh.write(cascade)
        path = fh.name
    try:
        return subprocess.run(
            [sys.executable, SEND, "--to", "zai-2", "--from", "claude-1",
             "--kind", "bell", "--type", "request", "--cascade", path, "--dry-run"],
            input=stdin, capture_output=True, text=True)
    finally:
        os.unlink(path)


def test_tmp_pressure_warns_before_post_and_does_not_refuse():
    expected = ('agency_send: WARNING /tmp is 95% full (3.2 GB free of 64 GB); '
                'a full /tmp makes Agency unusable. Tidy your scratch '
                '(see ~/code/CLAUDE.md "Tidy /tmp when the job ends").\n')
    blocks = 16_777_200  # about 64 GiB; percentage fixtures are exact
    argv = [SEND, "--from", "sender", "--to", "recipient"]
    for available, override, warning in [(5, None, expected), (50, None, ""),
                                         (10, None, ""), (5, "95", ""),
                                         (5, "invalid", expected), (None, None, "")]:
        err, out = io.StringIO(), io.StringIO()

        def post(req):
            assert err.getvalue() == warning  # warning already emitted before sending
            assert req.full_url.endswith("/api/alpha/bell")
            assert json.loads(req.data)["prompt"] == "test prompt"
            return io.BytesIO(b'{"job-id":"test-job"}')

        if available is None:
            statvfs = patch("os.statvfs", side_effect=OSError("unavailable"))
        else:
            fs = SimpleNamespace(f_blocks=blocks, f_bavail=blocks * available // 100,
                                 f_frsize=4096)
            statvfs = patch("os.statvfs", return_value=fs)
        with patch.dict(os.environ), patch.object(sys, "argv", argv), \
             patch.object(sys, "stdin", io.StringIO("test prompt")), \
             patch.object(sys, "path", [os.path.dirname(SEND), *sys.path]), \
             statvfs as stat, patch("urllib.request.urlopen", side_effect=post) as send, \
             redirect_stderr(err), redirect_stdout(out):
            if override is None:
                os.environ.pop("FUTON_TMP_WARN_PCT", None)
            else:
                os.environ["FUTON_TMP_WARN_PCT"] = override
            runpy.run_path(SEND, run_name="__main__")
        stat.assert_called_once_with("/tmp")
        send.assert_called_once()
        assert err.getvalue() == warning
        assert json.loads(out.getvalue()) == {"job-id": "test-job"}


def test_note_bell():
    def send(*options):
        return subprocess.run(
            [sys.executable, SEND, "--to", "zai-2", "--from", "claude-1",
             "--dry-run", "--note", *options],
            input="one line", text=True, capture_output=True)

    note = send()
    assert note.returncode == 0, note.stderr
    assert json.loads(note.stdout)["note"] is True
    for options in [("--park",), ("--kind", "whistle")]:
        refused = send(*options)
        assert refused.returncode != 0 and "--note" in refused.stderr
        assert not refused.stdout


def main():
    test_note_bell()
    test_tmp_pressure_warns_before_post_and_does_not_refuse()
    bad = 0

    ok = run(GOOD)
    if ok.returncode != 0:
        bad += 1; print("FAIL  a linting cascade was refused:\n" + ok.stderr)
    # --dry-run prints the payload as JSON, so decode it rather than matching
    # escaped text: json.dumps writes 言即行 as \u8a00\u5373\u884c.
    payload = json.loads(next(l for l in ok.stdout.splitlines()
                              if l.startswith("{")))
    # the cascade rides in the payload, not only inside the rendered prompt --
    # a job whose cascade exists only as prose cannot be re-linted later
    if "cascade" not in payload:
        bad += 1; print("FAIL  payload carries no cascade field")
    if "言即行" not in payload.get("prompt", ""):
        bad += 1; print("FAIL  the receiver is not told how to read the body")

    for name, text, expect in (("unresolved id", BAD_ID, "unresolved id"),
                               ("unbalanced parens", BAD_PARENS, "unbalanced parens"),
                               ("untyped hole", BAD_HOLE, "untyped hole")):
        r = run(text)
        if r.returncode == 0:
            bad += 1; print(f"FAIL  {name} was sent instead of refused")
        elif expect not in r.stderr:
            bad += 1; print(f"FAIL  {name} refused without naming it:\n{r.stderr}")

    # prose on stdin is optional when a cascade is supplied, and required when not
    r = run(GOOD, stdin="")
    if r.returncode != 0:
        bad += 1; print("FAIL  empty stdin rejected alongside --cascade")

    print("cascade dispatch: " + ("FAILED" if bad else "all checks pass"))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
