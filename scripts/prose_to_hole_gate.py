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
import datetime
import hashlib
import json
import runpy
import re
import subprocess
import sys
import tempfile
from pathlib import Path

CODE = Path.home() / "code"
ACCOUNT = CODE / "futon3c/holes/excursions/right-action-combiners/futon-account"
HAZEL = Path.home() / "hazel"
HOLES = {"value-missing", "want-unknown"}
SCHEMA_V2 = "prose-to-hole/2"
VOCABS = {
    "prose-to-hole-vocab/1": {
        "holes": HOLES,
        "resolvers": {"agent", "operator", "source-author"},
        "actionabilities": {"advanceable", "preparation", "required-operator"},
        "standings": {"proposed"},
        "verdicts": {"proposal-valid", "historical"},
        "provenance": {"committed", "sha-only", "unplaced"},
        "encodings": {"utf-8"},
        "newlines": {"lf", "crlf"},
    }
}
HEX16 = re.compile(r"[0-9a-f]{16}\Z")
HEX64 = re.compile(r"[0-9a-f]{64}\Z")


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
    replay = runpy.run_path(str(Path(__file__).resolve().with_name("hazel_room.py")))["run_hazel"]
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


def _strings(obj, names, where):
    errors = []
    if not isinstance(obj, dict):
        return [f"{where} must be an object"]
    for name in names:
        if not isinstance(obj.get(name), str) or not obj[name]:
            errors.append(f"{where}.{name} must be a non-empty string")
    return errors


def _has_float(value):
    if isinstance(value, float):
        return True
    if isinstance(value, dict):
        return any(_has_float(k) or _has_float(v) for k, v in value.items())
    if isinstance(value, list):
        return any(_has_float(v) for v in value)
    return False


def _canonical_digest(record):
    body = dict(record)
    body.pop("receipt_digest", None)
    encoded = json.dumps(body, sort_keys=True, separators=(",", ":"),
                         ensure_ascii=False).encode("utf-8")
    return hashlib.sha256(encoded).hexdigest()


def _git(repo, *args):
    return subprocess.run(["git", "-C", str(repo), *args], check=True,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE).stdout


def _line_byte_bounds(data, a, b):
    """Return the byte interval occupied by inclusive, one-based lines a..b."""
    starts = [0]
    starts.extend(i + 1 for i, byte in enumerate(data) if byte == 10)
    if starts and starts[-1] == len(data):
        starts.pop()
    if not (isinstance(a, int) and not isinstance(a, bool) and
            isinstance(b, int) and not isinstance(b, bool) and 1 <= a <= b <= len(starts)):
        raise ValueError
    return starts[a - 1], starts[b] if b < len(starts) else len(data)


def check_v2(record, code=CODE):
    """Check a v2 proposal. Superseded receipt existence needs a ledger and is not checked here."""
    errors = []
    if _has_float(record):
        errors.append("floats are not permitted in canonical v2 records")
    errors += _strings(record, ["schema", "vocab_version", "subject_id", "observed_at",
                                "standing", "receipt_digest"], "record")
    errors += _strings(record.get("source"),
                       ["path", "sha256", "git_blob", "commit", "encoding", "newline"], "source")
    errors += _strings(record.get("adapter"),
                       ["queue", "item", "seat", "job", "model", "code_rev",
                        "prompt_digest", "raw_result_digest"], "adapter")
    errors += _strings(record.get("checker"),
                       ["gate_sha256", "gate_commit", "hazel_check_sha256", "verdict"], "checker")
    observed_at = record.get("observed_at")
    if isinstance(observed_at, str):
        try:
            if not observed_at.endswith("Z"):
                raise ValueError
            parsed = datetime.datetime.fromisoformat(observed_at[:-1] + "+00:00")
            if parsed.tzinfo != datetime.timezone.utc:
                raise ValueError
        except ValueError:
            errors.append("observed_at must be RFC 3339 UTC ending Z")
    if errors:
        return errors

    vocab = VOCABS.get(record["vocab_version"])
    if vocab is None:
        errors.append(f"unknown vocab_version {record['vocab_version']!r}")
        return errors
    source = record["source"]
    provenance = source.get("provenance", "committed")
    enum_checks = [(record["standing"], "standing", "standings"),
                   (record["checker"]["verdict"], "checker.verdict", "verdicts"),
                   (provenance, "source.provenance", "provenance"),
                   (source["encoding"].lower(), "source.encoding", "encodings"),
                   (source["newline"].lower(), "source.newline", "newlines")]
    for value, label, table in enum_checks:
        if value not in vocab[table]:
            errors.append(f"{label} is not in {record['vocab_version']}")
    if record["standing"] != "proposed":
        errors.append("standing must be proposed")
    if not HEX64.fullmatch(record["receipt_digest"]):
        errors.append("receipt_digest must be 64 lowercase hex characters")
    elif record["receipt_digest"] != _canonical_digest(record):
        errors.append("receipt_digest does not match canonical JSON")
    if record["subject_id"].startswith("mission:"):
        mission = record["subject_id"].split(":", 1)[1]
        if not source["path"].endswith("/" + mission + ".md"):
            errors.append("mission subject_id does not match source.path")
    if record["subject_id"].startswith("doc:") and record["subject_id"][4:] != source["path"]:
        errors.append("doc subject_id must be doc:<source.path>")
    derived = record.get("derived_for")
    if derived is not None and (not isinstance(derived, list) or not derived or
                                not all(isinstance(d, str) and d.startswith("mission:") for d in derived)):
        errors.append("derived_for must be a non-empty list of mission: subjects")
    parent = record.get("parent_v1")
    if parent is not None and (not isinstance(parent, dict) or not isinstance(parent.get("path"), str)
                               or not HEX64.fullmatch(str(parent.get("sha256", "")))):
        errors.append("parent_v1 must be {path, sha256}")

    data = None
    expected_verdict = "historical" if provenance in {"sha-only", "unplaced"} else "proposal-valid"
    if record["checker"]["verdict"] != expected_verdict:
        # the verdict follows from provenance; a record cannot declare itself into either class
        errors.append(f"{provenance} provenance requires verdict {expected_verdict}")
    if provenance not in {"sha-only", "unplaced"}:
        parts = Path(source["path"]).parts
        valid_path = (len(parts) >= 2 and not Path(source["path"]).is_absolute() and
                      ".." not in parts and
                      (code / parts[0]).resolve().is_relative_to(code.resolve()))
        if not valid_path:
            errors.append("source.path must name a repo-relative file under ~/code")
        else:
            repo = code / parts[0]
            within = Path(*parts[1:])
        try:
            if not valid_path:
                raise OSError
            resolved = _git(repo, "rev-parse", f"{source['commit']}:{within.as_posix()}").decode().strip()
            if resolved != source["git_blob"]:
                errors.append("source.commit:path does not resolve to source.git_blob")
            data = _git(repo, "cat-file", "blob", source["git_blob"])
            if hashlib.sha256(data).hexdigest() != source["sha256"]:
                errors.append("source.sha256 does not match committed blob")
        except (subprocess.CalledProcessError, OSError, UnicodeError):
            errors.append("committed source cannot be resolved")

    entry, cites = record.get("entry"), record.get("cites")
    if not isinstance(entry, dict) or not isinstance(entry.get("residuals"), list):
        return errors + ["entry.residuals must be a list"]
    if not isinstance(cites, dict):
        return errors + ["cites must be an object"]
    seen = set()
    for residual in entry["residuals"]:
        rid = residual.get("id", "?")
        cite = cites.get(rid)
        if not isinstance(cite, dict):
            errors.append(f"{rid}: no citation")
            continue
        errors += _strings(residual, ["residual_key", "lineage_id", "actionability", "question"], rid)
        errors += _strings(cite, ["anchor", "hole", "excerpt", "reading"], f"{rid}.citation")
        if errors and (not isinstance(residual.get("residual_key"), str) or
                       not isinstance(cite.get("hole"), str)):
            continue
        key = residual.get("residual_key")
        if key in seen:
            errors.append(f"{rid}: duplicate residual_key")
        seen.add(key)
        hole, action = cite.get("hole"), residual.get("actionability")
        resolver = residual.get("resolver")
        for value, label, table in [(hole, "hole", "holes"), (action, "actionability", "actionabilities")]:
            if value not in vocab[table]:
                errors.append(f"{rid}: {label} is not in {record['vocab_version']}")
        if resolver is not None and resolver not in vocab["resolvers"]:
            errors.append(f"{rid}: resolver is not in {record['vocab_version']}")
        if hole == "want-unknown" and resolver not in vocab["resolvers"]:
            errors.append(f"{rid}: want-unknown requires resolver")
        if action == "advanceable" and (not norm(residual.get("next_operation", "")) or
                                         not norm(residual.get("completion_predicate", ""))):
            errors.append(f"{rid}: advanceable requires next_operation and completion_predicate")
        if action == "required-operator" and resolver != "operator":
            errors.append(f"{rid}: required-operator requires resolver operator")
        ratio = difflib.SequenceMatcher(None, norm(residual.get("question", "")).lower(),
                                        norm(cite.get("excerpt", "")).lower()).ratio()
        if ratio > 0.8:
            errors.append(f"{rid}: question restates the excerpt")
        span = cite.get("span")
        try:
            lines, byte_span = span["lines"], span["bytes"]
            a, b = lines
            start, end = byte_span
            if any(not isinstance(n, int) or isinstance(n, bool) for n in (start, end)) or not 0 <= start <= end:
                raise ValueError
            if data is not None:
                line_start, line_end = _line_byte_bounds(data, a, b)
                if not (line_start <= start <= end <= line_end):
                    errors.append(f"{rid}: byte span is not inside cited lines")
                excerpt_bytes = data[start:end]
                if excerpt_bytes.decode(source["encoding"]) != cite["excerpt"]:
                    errors.append(f"{rid}: excerpt is not exact cited bytes")
            else:
                if not (isinstance(a, int) and not isinstance(a, bool) and
                        isinstance(b, int) and not isinstance(b, bool) and 1 <= a <= b):
                    raise ValueError
                excerpt_bytes = cite["excerpt"].encode(source["encoding"])
            expected = hashlib.sha256(("|".join([
                record["subject_id"], source["path"], cite["anchor"], hole,
                hashlib.sha256(excerpt_bytes).hexdigest(), str(cite.get("occurrence"))
            ])).encode()).hexdigest()[:16]
            if not isinstance(cite.get("occurrence"), int) or isinstance(cite.get("occurrence"), bool):
                errors.append(f"{rid}: occurrence must be an integer")
            elif key != expected:
                errors.append(f"{rid}: residual_key does not recompute")
        except (KeyError, TypeError, ValueError, UnicodeError):
            errors.append(f"{rid}: span must contain valid lines and bytes")
        for link in residual.get("checklist_links", []):
            if (_strings(link, ["path", "commit"], f"{rid}.checklist_link") or
                    not isinstance(link.get("line"), int) or isinstance(link.get("line"), bool)):
                errors.append(f"{rid}: checklist_links require path, commit, and integer line")
        supersedes = residual.get("supersedes")
        if supersedes is not None and (not isinstance(supersedes, dict) or
            not HEX16.fullmatch(str(supersedes.get("residual_key", ""))) or
            not HEX64.fullmatch(str(supersedes.get("receipt_digest", "")))):
            errors.append(f"{rid}: supersedes requires 16/64-hex identifiers")
    extra = set(cites) - {r.get("id") for r in entry["residuals"]}
    if extra:
        errors.append(f"citations for unknown residuals: {sorted(extra)}")
    return errors


ACCOUNT_RESIDUAL_FIELDS = ("id", "lens", "facet", "kind", "close_with", "question")


def account_entry(entry):
    """The Account(FUTON) literal Hazel checks: v2's provenance and actionability fields on a
    residual are the gate's business, not the account's, so they are left out of the literal."""
    out = dict(entry)
    out["residuals"] = [{k: r[k] for k in ACCOUNT_RESIDUAL_FIELDS if k in r} for r in entry["residuals"]]
    return out


def gate(record, code=None):
    if record.get("schema") == SCHEMA_V2:
        errors = check_v2(record, code=code or CODE)
        if not errors:
            errors = check_hazel(account_entry(record["entry"]))
        return errors
    if "schema" in record:
        return [f"unsupported schema {record.get('schema')!r}"]
    errors = check_cites(record)
    if not errors:
        errors = check_hazel(record["entry"])
    return errors


def main(argv=None):
    path = Path((argv or sys.argv[1:])[0])
    record = json.loads(path.read_text())
    errors = gate(record)
    for e in errors:
        print("FAIL", e)
    if not errors:
        if record.get("schema") == SCHEMA_V2:
            print("PASS", record["checker"]["verdict"], path)
        else:
            print("PASS", path)
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
