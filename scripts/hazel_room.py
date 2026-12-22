#!/usr/bin/env python3
# Moved from the Hazel fork at 1b9491d550; the engine is the `hazel --built headless-session` CLI.
"""Create, fill, run, validate, and index reproducible Hazel closure rooms.

Evidence references are explicit and machine-checkable:
  path:/absolute/path
  certificate:/absolute/path#certificate-id
  git:/absolute/repository@40-hex-commit

Room state is derived from Hazel's named open-hole list.  It is never copied
from, or hand-maintained in, the manifest.
"""
from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import uuid


SCHEMA = "hazel-closure-room-v2"
LEGACY_SCHEMA = "hazel-literature-closure-room-v1"
STATUS_SCHEMA = "hazel-room-status-v1"
INDEX_SCHEMA = "hazel-room-index-v1"
SHA_RE = re.compile(r"^[0-9a-f]{40}$")


def now() -> str:
    return dt.datetime.now(dt.timezone.utc).isoformat(timespec="microseconds").replace("+00:00", "Z")


def sha256(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def read_json(path: Path):
    with path.open(encoding="utf-8") as stream:
        return json.load(stream)


def write_json(path: Path, value) -> None:
    path.write_text(json.dumps(value, ensure_ascii=False, indent=2, sort_keys=True) + "\n", encoding="utf-8")


def append_jsonl(path: Path, value) -> None:
    with path.open("a", encoding="utf-8") as stream:
        stream.write(json.dumps(value, ensure_ascii=False, sort_keys=True) + "\n")


def read_jsonl(path: Path) -> list[dict]:
    if not path.exists():
        return []
    return [json.loads(line) for line in path.read_text(encoding="utf-8").splitlines() if line.strip()]


def manifest(room: Path) -> dict:
    data = read_json(room / "manifest.json")
    if data.get("schema") != SCHEMA:
        raise ValueError(f"{room}: expected manifest schema {SCHEMA!r}")
    return data


def room_holes(data: dict) -> list[dict]:
    holes = data.get("holes")
    if not isinstance(holes, list) or not holes:
        raise ValueError("manifest holes must be a non-empty list")
    ids = [str(h.get("id", "")) for h in holes]
    if any(not re.fullmatch(r"[a-z][a-z0-9_]*", x) for x in ids) or len(set(ids)) != len(ids):
        raise ValueError("hole ids must be unique lower_snake_case names")
    return holes


def all_binding_ids(data: dict) -> list[str]:
    out = []
    for hole in room_holes(data):
        hid = str(hole["id"])
        out.append(hid)
        if hole.get("evidence_required"):
            out.append(hid + "_evidence")
    return out


def make_room(data: dict) -> str:
    bindings = all_binding_ids(data)
    lets = "".join(f"let {name} = ¿ in\n" for name in bindings)
    values = ", ".join(bindings)
    return lets + f'(\"{data["id"]}\", ({values}), \"{data["page_anchor"]}\")\n'


def cmd_new(args) -> int:
    room = Path(args.room).resolve()
    room.mkdir(parents=True, exist_ok=False)
    holes = []
    for spec in args.hole:
        try:
            kind, hid = spec.split(":", 1)
        except ValueError as exc:
            raise ValueError("--hole must be KIND:hole_id") from exc
        holes.append({"id": hid, "kind": kind, "evidence_required": True})
    data = {"schema": SCHEMA, "id": args.id, "page_anchor": args.anchor,
            "source_entry": args.source, "holes": holes}
    room_holes(data)
    write_json(room / "manifest.json", data)
    (room / "room.hz").write_text(make_room(data), encoding="utf-8")
    (room / "ops.ndjson").write_text('{"op":"look"}\n', encoding="utf-8")
    (room / "op-events.jsonl").write_text("", encoding="utf-8")
    (room / "fills.jsonl").write_text("", encoding="utf-8")
    print(room)
    return 0


def quote_hazel_string(value: str) -> str:
    return json.dumps(value, ensure_ascii=False)


def validate_evidence(ref: str) -> tuple[bool, str]:
    if ref.startswith("path:"):
        path = ref[5:]
        if not path.startswith("/"):
            return False, "path evidence must be absolute (no ~ or relative paths)"
        return (Path(path).exists(), "exists" if Path(path).exists() else "path does not exist")
    if ref.startswith("certificate:"):
        value = ref[12:]
        if "#" not in value:
            return False, "certificate evidence needs #certificate-id"
        raw_path, expected = value.rsplit("#", 1)
        if not raw_path.startswith("/"):
            return False, "certificate path must be absolute"
        path = Path(raw_path)
        if not path.is_file():
            return False, "certificate file does not exist"
        try:
            data = read_json(path)
        except (OSError, ValueError) as exc:
            return False, f"certificate is not JSON: {exc}"
        found = str(data.get("certificate/id", ""))
        return (found == expected, "certificate id matches" if found == expected else f"certificate id is {found!r}")
    if ref.startswith("git:"):
        value = ref[4:]
        if "@" not in value:
            return False, "git evidence needs /absolute/repository@40-hex-commit"
        raw_repo, commit = value.rsplit("@", 1)
        if not raw_repo.startswith("/") or not SHA_RE.fullmatch(commit):
            return False, "git evidence needs an absolute repository and full 40-hex commit"
        result = subprocess.run(["git", "-C", raw_repo, "cat-file", "-e", commit + "^{commit}"],
                                stdout=subprocess.DEVNULL, stderr=subprocess.PIPE, text=True)
        return (result.returncode == 0, "commit resolves" if result.returncode == 0 else result.stderr.strip())
    return False, "evidence must begin path:, certificate:, or git:"


def cmd_fill(args) -> int:
    room = Path(args.room).resolve()
    data = manifest(room)
    holes = {str(h["id"]): h for h in room_holes(data)}
    if args.hole not in holes:
        raise ValueError(f"unknown manifest hole: {args.hole}")
    hole = holes[args.hole]
    if hole.get("evidence_required") and not args.evidence:
        raise ValueError("this hole requires --evidence")
    if args.evidence:
        ok, reason = validate_evidence(args.evidence)
        if not ok:
            raise ValueError(f"evidence refused: {reason}")
    op = lambda path, code: {"op": "step", "expected_revision": "next", "tool": "update_definition",
                             "args": {"path": path, "code": code}}
    next_revision = 1 + sum(item.get("op") == "step" for item in read_jsonl(room / "ops.ndjson"))
    fill_id = args.job or "fill-" + str(uuid.uuid4())
    implementation_at = now()
    append_jsonl(room / "ops.ndjson", op(args.hole, args.value))
    append_jsonl(room / "op-events.jsonl", {
        "revision": next_revision, "accepted_at": implementation_at,
        "fill_id": fill_id, "role": "implementation", "hole": args.hole,
    })
    if args.evidence:
        evidence_at = now()
        append_jsonl(room / "ops.ndjson", op(args.hole + "_evidence", quote_hazel_string(args.evidence)))
        append_jsonl(room / "op-events.jsonl", {
            "revision": next_revision + 1, "accepted_at": evidence_at,
            "fill_id": fill_id, "role": "evidence", "hole": args.hole + "_evidence",
        })
    append_jsonl(room / "ops.ndjson", {"op": "look"})
    append_jsonl(room / "fills.jsonl", {"at": implementation_at, "fill_id": fill_id,
                                         "hole": args.hole, "value": args.value,
                                         "evidence": args.evidence, "by": args.by, "job": args.job})
    return 0


def run_hazel(room: Path, hazel: Path, timeout: int) -> tuple[list[dict], str]:
    result = subprocess.run([str(hazel), "--built", "headless-session", str(room / "room.hz"),
                             str(room / "ops.ndjson")], capture_output=True, text=True, timeout=timeout)
    if result.returncode:
        raise RuntimeError(f"Hazel exited {result.returncode}: {result.stderr.strip()}")
    rows = []
    for line in result.stdout.splitlines():
        if line.startswith("{"):
            rows.append(json.loads(line))
    if not rows:
        raise RuntimeError("Hazel emitted no NDJSON observations")
    return rows, result.stderr


def transcript_rows(rows: list[dict], room_sha: str, ops_sha: str,
                    op_events: list[dict], prior_revisions: set[int], observed_at: str) -> list[dict]:
    """Select new accepted transitions and join their acceptance metadata."""
    events = {event["revision"]: event for event in op_events}
    wrapped = []
    for row in rows:
        revision = row.get("revision")
        if row.get("status") != "accepted" or revision in prior_revisions:
            continue
        event = events.get(revision, {})
        accepted_at = event.get("accepted_at")
        wrapped.append({
            "at": accepted_at or observed_at,
            "accepted_at": accepted_at,
            "observed_at": observed_at,
            "fill_id": event.get("fill_id"),
            "role": event.get("role"),
            "room_sha256": room_sha,
            "ops_sha256": ops_sha,
            "out": row,
        })
    return wrapped


def cmd_run(args) -> int:
    room = Path(args.room).resolve()
    data = manifest(room)
    room_sha, ops_sha = sha256(room / "room.hz"), sha256(room / "ops.ndjson")
    rows, stderr = run_hazel(room, Path(args.hazel).resolve(), args.timeout)
    observed_at = now()
    transcript_path = room / "transcript.ndjson"
    prior_revisions = {
        row.get("out", {}).get("revision")
        for row in read_jsonl(transcript_path)
        if row.get("out", {}).get("status") == "accepted"
    }
    wrapped_rows = transcript_rows(
        rows, room_sha, ops_sha, read_jsonl(room / "op-events.jsonl"), prior_revisions, observed_at
    )
    with transcript_path.open("a", encoding="utf-8") as stream:
        for wrapped in wrapped_rows:
            stream.write(json.dumps(wrapped, ensure_ascii=False, sort_keys=True) + "\n")
    (room / "stderr.log").write_text(stderr, encoding="utf-8")
    last = rows[-1]
    stamp = observed_at
    initial = all_binding_ids(data)
    open_names = list(last.get("open") or [])
    status = {"schema": STATUS_SCHEMA, "id": data["id"], "page_anchor": data["page_anchor"],
              "state": "closed" if not open_names and not last.get("open_holes") else
                       "open" if len(open_names) == len(initial) else "partly-filled",
              "filled": len(initial) - len(open_names), "total": len(initial), "open": open_names,
              "revision": last.get("revision"), "last_run": stamp, "room_sha256": room_sha,
              "ops_sha256": ops_sha, "runner": str(Path(args.hazel).resolve()) + " --built"}
    write_json(room / "status.json", status)
    print(json.dumps(status, ensure_ascii=False, sort_keys=True))
    return 0


def load_fills(room: Path) -> list[dict]:
    path = room / "fills.jsonl"
    if not path.exists():
        return []
    return [json.loads(line) for line in path.read_text(encoding="utf-8").splitlines() if line.strip()]


def cmd_check_evidence(args) -> int:
    room = Path(args.room).resolve()
    manifest(room)
    failures = []
    for fill in load_fills(room):
        ref = fill.get("evidence")
        if ref:
            ok, reason = validate_evidence(str(ref))
            print(json.dumps({"hole": fill.get("hole"), "evidence": ref, "ok": ok, "reason": reason},
                             ensure_ascii=False, sort_keys=True))
            if not ok:
                failures.append(fill.get("hole"))
    return 1 if failures else 0


def cmd_index(args) -> int:
    root = Path(args.root).resolve()
    rooms = []
    for path in sorted(root.rglob("manifest.json")):
        try:
            data = read_json(path)
        except (OSError, ValueError):
            continue
        if data.get("schema") not in (SCHEMA, LEGACY_SCHEMA):
            continue
        room = path.parent
        status_path = room / "status.json"
        status = read_json(status_path) if status_path.exists() else None
        command = (f"{args.tool} run {room}" if data.get("schema") == SCHEMA else
                   f"legacy room: replay {room / 'ops.ndjson'} against {room / 'room.hz'}")
        rooms.append({"id": data.get("id"), "anchor": data.get("page_anchor"), "room": str(room),
                      "manifest_schema": data.get("schema"), "command": command, "status": status})
    output = Path(args.output).resolve() if args.output else root / "rooms.json"
    write_json(output, {"schema": INDEX_SCHEMA, "generated_at": now(), "rooms": rooms})
    print(output)
    return 0


def parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser()
    sub = p.add_subparsers(dest="command", required=True)
    n = sub.add_parser("new")
    n.add_argument("room"); n.add_argument("--id", required=True); n.add_argument("--anchor", required=True)
    n.add_argument("--source", required=True); n.add_argument("--hole", action="append", required=True)
    n.set_defaults(func=cmd_new)
    f = sub.add_parser("fill")
    f.add_argument("room"); f.add_argument("hole"); f.add_argument("value"); f.add_argument("--evidence")
    f.add_argument("--by"); f.add_argument("--job"); f.set_defaults(func=cmd_fill)
    r = sub.add_parser("run")
    r.add_argument("room"); r.add_argument("--hazel", default=str(Path.home() / "hazel" / "hazel"))
    r.add_argument("--timeout", type=int, default=180); r.set_defaults(func=cmd_run)
    c = sub.add_parser("check-evidence")
    c.add_argument("room"); c.set_defaults(func=cmd_check_evidence)
    i = sub.add_parser("index")
    i.add_argument("root"); i.add_argument("--output"); i.add_argument("--tool", default=str(Path(__file__).resolve()))
    i.set_defaults(func=cmd_index)
    return p


def main(argv=None) -> int:
    args = parser().parse_args(argv)
    try:
        return args.func(args)
    except (OSError, ValueError, RuntimeError, subprocess.TimeoutExpired) as exc:
        print(f"hazel-room: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
