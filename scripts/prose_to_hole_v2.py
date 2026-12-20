#!/usr/bin/env python3
"""Finalize worker judgments into immutable prose-to-hole v2 records.

V1 defines one source per v2 header, so a draft citing multiple files produces
one record per source file. ``finalize`` uses the source repository's HEAD and
refuses dirty or uncommitted source bytes. ``backfill`` instead searches Git
history for the digest recorded by v1 and never substitutes today's worktree.
"""
import argparse
import copy
import datetime
import hashlib
import json
import re
import subprocess
import sys
from collections import Counter
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent
if str(SCRIPT_DIR) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIR))
import prose_to_hole_gate as gate  # noqa: E402

CODE = Path.home() / "code"
VOCAB_VERSION = "prose-to-hole-vocab/1"


def _git(repo, *args):
    return subprocess.run(["git", "-C", str(repo), *args], check=True,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE).stdout


def _repo_path(path, code):
    parts = Path(path).parts
    if (len(parts) < 2 or Path(path).is_absolute() or ".." in parts or
            not (code / parts[0]).resolve().is_relative_to(code.resolve())):
        raise ValueError(f"source path must name a repo under {code}: {path!r}")
    return code / parts[0], Path(*parts[1:])


def _blob_at(repo, commit, within):
    blob = _git(repo, "rev-parse", f"{commit}:{within.as_posix()}").decode().strip()
    return blob, _git(repo, "cat-file", "blob", blob)


def _newline(data):
    if b"\r\n" in data:
        if re.search(br"(?<!\r)\n", data):
            raise ValueError("mixed newline styles are not representable by v2")
        return "crlf"
    return "lf"


def _line_bounds(data, lines, rid):
    try:
        a, b = lines
        return gate._line_byte_bounds(data, a, b)
    except (TypeError, ValueError):
        raise ValueError(f"{rid}: invalid cited lines {lines!r}") from None


def _place(data, lines, excerpt, rid):
    start, end = _line_bounds(data, lines, rid)
    segment = data[start:end].decode("utf-8")
    exact = [m for m in re.finditer(re.escape(excerpt), segment)] if excerpt else []
    matches = exact
    if not matches:
        words = excerpt.split()
        if words:
            pattern = r"\s+".join(re.escape(word) for word in words)
            matches = list(re.finditer(pattern, segment))
    if len(matches) != 1:
        raise ValueError(f"{rid}: excerpt cannot be placed uniquely inside cited lines")
    match = matches[0]
    char_start, char_end = match.span()
    byte_start = start + len(segment[:char_start].encode("utf-8"))
    byte_end = start + len(segment[:char_end].encode("utf-8"))
    exact_bytes = data[byte_start:byte_end]
    return byte_start, byte_end, exact_bytes.decode("utf-8")


def _heading_at(data, byte_offset):
    text = data[:byte_offset].decode("utf-8")
    heading = None
    for line in text.splitlines():
        match = re.match(r"^#{1,6}\s+(.+?)\s*$", line)
        if match:
            heading = match.group(1)
    # A file with no heading above the excerpt (lexicon entries, plain notes) anchors at its top.
    return heading if heading is not None else "(top of file)"


def _occurrence(data, excerpt, anchor, byte_offset):
    needle = excerpt.encode("utf-8")
    count = 0
    pos = 0
    while True:
        found = data.find(needle, pos)
        if found < 0 or found >= byte_offset:
            return count
        if _heading_at(data, found) == anchor:
            count += 1
        pos = found + max(1, len(needle))


def _residual_key(subject_id, path, anchor, hole, excerpt, occurrence):
    excerpt_sha = hashlib.sha256(excerpt.encode("utf-8")).hexdigest()
    material = "|".join((subject_id, path, anchor, hole, excerpt_sha, str(occurrence)))
    return hashlib.sha256(material.encode("utf-8")).hexdigest()[:16]


def _checker(code, verdict):
    repo = code / "futon3c"
    commit = _git(repo, "rev-parse", "HEAD").decode().strip()
    gate_blob, gate_data = _blob_at(repo, commit, Path("scripts/prose_to_hole_gate.py"))
    del gate_blob
    check_path = Path("holes/excursions/right-action-combiners/futon-account/check.hz")
    _check_blob, check_data = _blob_at(repo, commit, check_path)
    return {"gate_sha256": hashlib.sha256(gate_data).hexdigest(),
            "gate_commit": commit,
            "hazel_check_sha256": hashlib.sha256(check_data).hexdigest(),
            "verdict": verdict}


def _checklist_links(links, code):
    result = []
    for link in links or []:
        item = copy.deepcopy(link)
        repo, _within = _repo_path(item["path"], code)
        item["commit"] = _git(repo, "rev-parse", "HEAD").decode().strip()
        result.append(item)
    return result


def _source_groups(draft):
    groups = {}
    cites = draft.get("cites") or {}
    for residual in (draft.get("entry") or {}).get("residuals", []):
        rid = residual.get("id")
        cite = cites.get(rid)
        if not isinstance(cite, dict) or not cite.get("path"):
            raise ValueError(f"{rid or '?'}: missing citation path")
        groups.setdefault(cite["path"], []).append((residual, cite))
    return groups


def _record(draft, adapter, path, pairs, source, data, code, historical_unplaced=False,
            require_judged=False, mark_defaults=False, parent=None):
    subject_id = draft["entry"]["subject"]
    derived_for = None
    if subject_id.startswith("mission:") and not path.endswith("/" + subject_id.split(":", 1)[1] + ".md"):
        # codex-23 round 3 (C): a proposal's subject is the authority its cited bytes describe; a
        # supporting document cited for a mission is its own subject, linked back to the mission.
        derived_for, subject_id = [subject_id], "doc:" + path
    entry = copy.deepcopy(draft["entry"])
    entry["residuals"] = []
    cites = {}
    provenance = source.get("provenance", "committed")
    verdict = "historical" if provenance in {"sha-only", "unplaced"} else "proposal-valid"
    used_keys = set()
    # codex-23 round 3 (D): keys, and so occurrence bumps, are assigned in residual-id order, so a
    # rerun over the same draft gives the same keys whatever order the residuals arrive in.
    for original_residual, original_cite in sorted(pairs, key=lambda pair: str(pair[0].get("id"))):
        residual = copy.deepcopy(original_residual)
        cite = copy.deepcopy(original_cite)
        rid = residual["id"]
        cite.pop("sha256", None)
        cite.pop("path", None)
        if data is not None and not historical_unplaced:
            start, end, exact_excerpt = _place(data, cite["lines"], cite.get("excerpt", ""), rid)
            anchor = cite.get("anchor") or _heading_at(data, start)
            occurrence = _occurrence(data, exact_excerpt, anchor, start)
            cite["excerpt"] = exact_excerpt
            cite["anchor"] = anchor
            cite["occurrence"] = occurrence
            cite["span"] = {"lines": copy.deepcopy(cite.pop("lines")), "bytes": [start, end]}
        else:
            excerpt = cite.get("excerpt", "")
            anchor = cite.get("anchor") or "historical-unplaced"
            occurrence = 0
            lines = copy.deepcopy(cite.pop("lines", [1, 1]))
            cite.update({"anchor": anchor, "occurrence": occurrence,
                         "span": {"lines": lines, "bytes": [0, len(excerpt.encode("utf-8"))]}})
        defaulted = []
        if not residual.get("lineage_id"):
            residual["lineage_id"] = f"{subject_id}#{rid}"
            defaulted.append("lineage_id")
        hole = cite.get("hole")
        if hole == "want-unknown":
            if require_judged and not residual.get("resolver"):
                raise ValueError(f"{rid}: want-unknown requires a judged resolver")
            if not residual.get("resolver"):
                residual["resolver"] = "operator"
                defaulted.append("resolver")
            if not residual.get("actionability"):
                # a defaulted resolver is inadmissible (codex-23 round 3, B), so backfill does not
                # claim the operator must act: the residual waits as preparation until re-judged
                residual["actionability"] = "preparation" if mark_defaults else "required-operator"
                defaulted.append("actionability")
        elif not (residual.get("next_operation") and residual.get("completion_predicate")):
            # only an unbounded "advanceable" (or none) is forced down; a judged required-operator stands
            if residual.get("actionability") in (None, "", "advanceable"):
                residual["actionability"] = "preparation"
                defaulted.append("actionability")
        else:
            if not residual.get("actionability"):
                residual["actionability"] = "advanceable"
                defaulted.append("actionability")
        if mark_defaults and defaulted:
            residual["defaulted"] = defaulted
        if "checklist_links" in residual:
            residual["checklist_links"] = _checklist_links(residual["checklist_links"], code)
        # Two residuals may cite the same excerpt (one passage, two distinct wants). The occurrence
        # counter is the agreed discriminator, so it is bumped past any key already taken here.
        while True:
            residual["residual_key"] = _residual_key(
                subject_id, path, cite["anchor"], hole, cite["excerpt"], cite["occurrence"])
            if residual["residual_key"] not in used_keys:
                break
            cite["occurrence"] += 1
        used_keys.add(residual["residual_key"])
        entry["residuals"].append(residual)
        cites[rid] = cite
    record = {"schema": gate.SCHEMA_V2, "vocab_version": VOCAB_VERSION,
              "subject_id": subject_id, "source": source,
              "observed_at": datetime.datetime.now(datetime.timezone.utc).isoformat().replace("+00:00", "Z"),
              "adapter": copy.deepcopy(adapter), "checker": _checker(code, verdict),
              "standing": "proposed", "entry": entry, "cites": cites}
    if derived_for:
        record["derived_for"] = derived_for
    if parent:
        record["parent_v1"] = parent
    record["receipt_digest"] = gate._canonical_digest(record)
    return record


def finalize(draft, adapter, code=CODE, require_judged=False):
    """Return one v2 record per cited source, using clean source bytes at HEAD."""
    records = []
    for path, pairs in _source_groups(draft).items():
        repo, within = _repo_path(path, code)
        commit = _git(repo, "rev-parse", "HEAD").decode().strip()
        blob, data = _blob_at(repo, commit, within)
        worktree = repo / within
        try:
            current = worktree.read_bytes()
        except OSError:
            raise ValueError(f"{path}: source is uncommitted or absent from the worktree") from None
        if current != data:
            raise ValueError(f"{path}: source is dirty or uncommitted")
        source = {"path": path, "sha256": hashlib.sha256(data).hexdigest(),
                  "git_blob": blob, "commit": commit, "encoding": "utf-8",
                  "newline": _newline(data), "provenance": "committed"}
        records.append(_record(draft, adapter, path, pairs, source, data, code,
                               require_judged=require_judged))
    return records


def _historical_source(path, sha256, code):
    repo, within = _repo_path(path, code)
    commits = _git(repo, "log", "--format=%H", "--", within.as_posix()).decode().splitlines()
    for commit in commits:
        try:
            blob, data = _blob_at(repo, commit, within)
        except subprocess.CalledProcessError:
            continue
        if hashlib.sha256(data).hexdigest() == sha256:
            return ({"path": path, "sha256": sha256, "git_blob": blob, "commit": commit,
                     "encoding": "utf-8", "newline": _newline(data), "provenance": "committed"}, data)
    return ({"path": path, "sha256": sha256, "git_blob": "unknown", "commit": "unknown",
             "encoding": "utf-8", "newline": "lf", "provenance": "sha-only"}, None)


def backfill(v1_record, adapter, code=CODE, parent=None):
    """Create v2 derivatives using cited historical blobs, never current worktree bytes."""
    records = []
    for path, pairs in _source_groups(v1_record).items():
        digests = {cite.get("sha256") for _residual, cite in pairs}
        if len(digests) != 1 or None in digests:
            raise ValueError(f"{path}: citations do not name one source digest")
        source, data = _historical_source(path, digests.pop(), code)
        unplaced = False
        if data is not None:
            try:
                for residual, cite in pairs:
                    _place(data, cite["lines"], cite.get("excerpt", ""), residual["id"])
            except ValueError:
                unplaced = True
                source["provenance"] = "unplaced"
        records.append(_record(v1_record, adapter, path, pairs, source, data, code,
                               historical_unplaced=unplaced, mark_defaults=True, parent=parent))
    return records


def _backfill_adapter(item, raw, code):
    repo = code / "futon3c"
    code_rev = _git(repo, "rev-parse", "HEAD").decode().strip()
    digest = hashlib.sha256(raw).hexdigest()
    return {"queue": "prose-to-hole", "item": item, "seat": "backfill",
            "job": f"backfill-dir:{item}", "model": "mechanical-backfill",
            "code_rev": code_rev, "prompt_digest": digest, "raw_result_digest": digest}


def backfill_dir(items_dir, code=CODE, out=sys.stdout):
    """Backfill each immediate item/record.json into item/v2 without changing the v1 record."""
    items_dir = Path(items_dir)
    totals = Counter(items=0, records=0, passed=0, failed=0)
    for item_dir in sorted((path for path in items_dir.iterdir() if path.is_dir()),
                           key=lambda path: path.name):
        v1_path = item_dir / "record.json"
        if not v1_path.is_file():
            continue
        totals["items"] += 1
        first_error = None
        records = []
        try:
            raw = v1_path.read_bytes()
            v1_record = json.loads(raw)
            parent = {"path": str(v1_path), "sha256": hashlib.sha256(raw).hexdigest()}
            records = backfill(v1_record, _backfill_adapter(item_dir.name, raw, code), code=code,
                               parent=parent)
            destination = item_dir / "v2"
            destination.mkdir(exist_ok=True)
            for n, record in enumerate(records, 1):
                (destination / f"record-{n}.json").write_text(
                    json.dumps(record, ensure_ascii=False, indent=2) + "\n")
                provenance = record["source"].get("provenance", "committed")
                totals[provenance] += 1
                totals["records"] += 1
                errors = gate.gate(record, code=code)
                if errors:
                    totals["failed"] += 1
                    first_error = first_error or errors[0]
                else:
                    totals["passed"] += 1
        except (OSError, ValueError, subprocess.CalledProcessError) as exc:
            totals["failed"] += 1
            first_error = str(exc)
        provenances = Counter(r["source"].get("provenance", "committed") for r in records)
        provenance_text = ",".join(f"{name}:{count}" for name, count in sorted(provenances.items())) or "-"
        verdicts = Counter(r["checker"]["verdict"] for r in records)
        verdict_text = ",".join(f"{name}:{count}" for name, count in sorted(verdicts.items())) or "-"
        status = "PASS" if first_error is None else f"FAIL {first_error}"
        out.write(f"{item_dir.name} records={len(records)} provenance={provenance_text} "
                  f"verdict={verdict_text} {status}\n")
    out.write("TOTAL " + " ".join(
        f"{name}={totals[name]}" for name in
        ("items", "records", "committed", "sha-only", "unplaced", "passed", "failed")) + "\n")
    return dict(totals)


def main(argv=None):
    parser = argparse.ArgumentParser()
    sub = parser.add_subparsers(dest="command", required=True)
    final = sub.add_parser("finalize")
    final.add_argument("draft", type=Path)
    final.add_argument("--adapter", required=True, type=Path)
    final.add_argument("--out", required=True, type=Path)
    directory = sub.add_parser("backfill-dir")
    directory.add_argument("items_dir", type=Path)
    args = parser.parse_args(argv)
    if args.command == "backfill-dir":
        totals = backfill_dir(args.items_dir)
        return 1 if totals.get("failed") else 0
    draft = json.loads(args.draft.read_text())
    adapter = json.loads(args.adapter.read_text())
    records = finalize(draft, adapter, require_judged=True)
    payload = records[0] if len(records) == 1 else records
    args.out.write_text(json.dumps(payload, ensure_ascii=False, indent=2) + "\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
