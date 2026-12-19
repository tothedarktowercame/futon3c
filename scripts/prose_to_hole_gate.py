#!/usr/bin/env python3
"""Gate for prose-to-hole records (claude-44, Joe 2026-12-19; futon2 E-prose-to-hole).

A record is one Account(FUTON) entry plus a citation for every residual:

  {"entry": {subject, scope, material, judgments, receipts, residuals},   # account.json shape
   "cites": {"<residual id>": {"path": "futon0/README-inbox-zero.md",      # relative to ~/code
                               "lines": [12, 18], "sha256": "<of the file>",
                               "excerpt": "<verbatim lines 12-18>",
                               "reading": "<the adapter's paraphrase>",
                               "hole": "value-missing" | "want-unknown"}}}

The gate checks, per residual: the citation exists and its excerpt is the file's text at those lines
and that digest; the hole kind is known; a value-missing question is not the excerpt restated.  Then
it runs the entry through the Account(FUTON) Hazel checker (check.hz, unchanged) with its controls.
check.py's own repo-source check is replaced by the stricter citation check here, so sources may live
in any repo under ~/code.

usage: prose_to_hole_gate.py RECORD.json   -> prints PASS/FAIL lines, exit 0 on pass
"""
import difflib
import hashlib
import json
import runpy
import sys
import tempfile
from pathlib import Path

CODE = Path.home() / "code"
ACCOUNT = CODE / "futon3c/holes/excursions/right-action-combiners/futon-account"
HAZEL = Path.home() / "hazel"
HOLES = {"value-missing", "want-unknown"}


def norm(text):
    return " ".join(text.split())


def check_cites(record, code=CODE):
    errors = []
    entry, cites = record.get("entry") or {}, record.get("cites") or {}
    for res in entry.get("residuals", []):
        rid = res.get("id", "?")
        c = cites.get(rid)
        if not c:
            errors.append(f"{rid}: no citation")
            continue
        if c.get("hole") not in HOLES:
            errors.append(f"{rid}: hole must be one of {sorted(HOLES)}")
        if not norm(c.get("reading", "")):
            errors.append(f"{rid}: empty reading")
        path = (code / c.get("path", "")).resolve()
        if not path.is_relative_to(code.resolve()) or not path.is_file():
            errors.append(f"{rid}: source {c.get('path')!r} is not a file under ~/code")
            continue
        data = path.read_bytes()
        if hashlib.sha256(data).hexdigest() != c.get("sha256"):
            errors.append(f"{rid}: sha256 does not match {c['path']} as it is now")
        try:
            a, b = c["lines"]
            lines = data.decode(errors="replace").splitlines()[a - 1:b]
        except (KeyError, TypeError, ValueError):
            errors.append(f"{rid}: lines must be [first, last]")
            continue
        if not norm(c.get("excerpt", "")) or norm(c["excerpt"]) not in norm("\n".join(lines)):
            errors.append(f"{rid}: excerpt is not the text of {c['path']} lines {a}-{b}")
        if c.get("hole") == "value-missing":
            ratio = difflib.SequenceMatcher(None, norm(res.get("question", "")).lower(),
                                            norm(c.get("excerpt", "")).lower()).ratio()
            if ratio > 0.8:
                errors.append(f"{rid}: question restates the excerpt; type the missing value instead")
    extra = set(cites) - {r.get("id") for r in entry.get("residuals", [])}
    if extra:
        errors.append(f"citations for unknown residuals: {sorted(extra)}")
    return errors


def check_hazel(entry, hazel_root=HAZEL):
    """Run one entry and the standard controls through check.hz; return a list of problems."""
    mod = runpy.run_path(str(ACCOUNT / "check.py"))
    tests = list(mod["controls"]())
    cases = [entry] + [e for _, e, _ in tests]
    try:
        program = (ACCOUNT / "check.hz").read_text() + "\nmap(" + mod["hazel"](cases) + ", check)\n"
    except ValueError as exc:
        return [f"not an account literal: {exc}"[:400]]
    replay = runpy.run_path(str(hazel_root / "demo" / "hazel_room.py"))["run_hazel"]
    with tempfile.TemporaryDirectory(prefix="prose-hole-") as tmp:
        room = Path(tmp)
        (room / "room.hz").write_text(program)
        (room / "ops.ndjson").write_text('{"op":"look"}\n{"op":"snapshot"}\n')
        events, _ = replay(room, hazel_root / "hazel", 60)
    looked = events[0] if events else {}
    if looked.get("open_holes") is not False:
        return [f"Hazel program has holes: {looked.get('open')!r}"]
    results = json.loads(looked["value"])
    for (name, _, expected), actual in zip(tests, results[1:]):
        if actual != expected:
            return [f"control {name} changed: {actual}"]
    problems, _open = results[0]
    return [f"hazel: {p}" for p in problems]


def gate(record):
    errors = check_cites(record)
    if not errors:
        errors = check_hazel(record["entry"])
    return errors


def main(argv=None):
    path = Path((argv or sys.argv[1:])[0])
    errors = gate(json.loads(path.read_text()))
    for e in errors:
        print("FAIL", e)
    if not errors:
        print("PASS", path)
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
