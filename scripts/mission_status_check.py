#!/usr/bin/env python3
"""Check mission status lines against their files and local git history (B2)."""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from datetime import datetime
from pathlib import Path

from mission_highlight_gap import ReadFailure, read_mission_records

GROUPS = ("flagged", "not_flagged", "cannot_judge", "no_file")
PHASES = ("HEAD", "IDENTIFY", "MAP", "DERIVE", "ARGUE", "VERIFY",
          "INSTANTIATE", "DOCUMENT")
PHASE = "(" + "|".join(PHASES) + ")"
STATUS = re.compile(r"^\s*\*\*Status:\*\*\s*(.*)$", re.I)
EXIT = re.compile(r"^\s*\*\*" + PHASE + r"\s+exit\s*:", re.I)
NOT_EXITED = re.compile(r"\s*\**\s*not\s+(met|started)\b", re.I)
DATE = re.compile(r"\b(20\d\d-[01]\d-[0-3]\d)\b")


def git(repo, *args):
    result = subprocess.run(["git", "-C", str(repo), *args], capture_output=True,
                            text=True, errors="replace")
    if result.returncode:
        raise ReadFailure(f"{repo}: git {' '.join(args)}: {result.stderr.strip()}")
    return result.stdout.strip()


def active_phase(status):
    """Use the census preference for an explicitly active phase."""
    for pattern in (rf"\b{PHASE}\s+(?:ENTERED|CURRENT|ACTIVE)\b",
                    rf"\b(?:ENTERED|CURRENT|ACTIVE)\s+(?:THE\s+)?{PHASE}\b",
                    rf"\b{PHASE}\b"):
        match = re.search(pattern, status.upper())
        if match:
            return match.group(1)
    return None


def blame(repo, relative, line):
    output = git(repo, "blame", "--porcelain", f"-L{line},{line}", "--", relative)
    commit = output.split()[0] if output else ""
    if not re.fullmatch(r"[0-9a-f]{40}|[0-9a-f]{64}", commit) or not int(commit, 16):
        raise ReadFailure(f"{repo}/{relative}:{line}: no committed blame revision")
    return commit, datetime.fromisoformat(git(repo, "show", "-s", "--format=%cI", commit))


def inspect(mission, repo, path, lines, now):
    relative = str(path.relative_to(repo))
    row = {"mission": mission, "path": str(path)}
    for number, line in enumerate(lines, 1):
        match = STATUS.match(line)
        if match:
            status = match.group(1).strip()
            break
    else:
        return "cannot_judge", dict(row, reason="no **Status:** line")
    phase = active_phase(status)
    row.update(status=status, status_line=number, phase=phase)
    if phase is None:
        return "cannot_judge", dict(row, reason="status names no canonical lifecycle phase")

    commit, changed = blame(repo, relative, number)
    age = (now - changed).days
    span = f"{commit}..HEAD"
    commits = git(repo, "rev-list", span, "--", relative).splitlines()
    stats = git(repo, "diff", "--numstat", span, "--", relative)
    added = sum(int(entry.split("\t")[0]) for entry in stats.splitlines())
    status_date = max(DATE.findall(status), default=changed.date().isoformat())
    headings = []
    exits = []
    for n, line in enumerate(lines, 1):
        if line.lstrip().startswith("#"):
            for date in DATE.findall(line):
                if date > status_date:
                    headings.append(dict(line=n, date=date, heading=line.strip()))
        match = EXIT.match(line)
        # "Not met." and "Not started." are verdicts that the phase was NOT
        # exited (mission-lifecycle.md:373-383); only other exit lines count.
        if match and NOT_EXITED.match(line[match.end():]):
            match = None
        if match and PHASES.index(match[1].upper()) > PHASES.index(phase):
            revision, when = blame(repo, relative, n)
            exits.append(dict(phase=match[1].upper(), line=n, commit=revision,
                              time=when.isoformat(), after_status=when > changed))

    rules = []
    if any(item["after_status"] for item in exits):
        rules.append("later-phase exit after status")
    if age >= 14 and len(commits) >= 2 and (added >= 50 or len(headings) >= 2):
        rules.append("14-day rule")
    row.update(status_commit=commit, status_changed=changed.isoformat(), age_days=age,
               commits=commits, added=added, status_date=status_date,
               later_headings=headings, later_exits=exits, rules=rules)
    return ("flagged" if rules else "not_flagged"), row


def repository(path):
    result = subprocess.run(
        ["git", "-C", str(path.parent), "rev-parse", "--show-toplevel"],
        capture_output=True, text=True, errors="replace")
    if result.returncode:
        if "not a git repository" in result.stderr.lower():
            return None
        raise ReadFailure(f"{path}: git rev-parse: {result.stderr.strip()}")
    return Path(result.stdout.strip())


def scan(records, result):
    now = datetime.now().astimezone()
    for mission, source in sorted(records.items()):
        row = dict(mission=mission, path=source)
        if not source:
            result["no_file"].append(dict(row, reason="no provenance path"))
            continue
        path = Path(source)
        if not path.is_file():
            result["no_file"].append(dict(row, reason="path is not a file"))
            continue
        repo = repository(path)
        if repo is None:
            result["no_file"].append(dict(row, reason="outside any git repository"))
            continue
        lines = path.read_text(errors="replace").splitlines()
        result["files_read"] += 1
        group, row = inspect(mission, repo, path, lines, now)
        result[group].append(row)
    result["flagged"].sort(
        key=lambda row: (any(e["after_status"] for e in row["later_exits"]),
                         len(row["commits"]), row["added"]), reverse=True)


def print_human(result):
    print(f"Mission records read: {result['records_read']}")
    print(f"Group total: {result['group_total']}")
    print(f"Files read: {result['files_read']}")
    print(f"FLAGGED ({len(result['flagged'])})")
    for row in result["flagged"]:
        print(f"{row['mission']}  {row['path']}  {row['phase']}  status line {row['status_line']} "
              f"changed {row['status_changed']} ({row['status_commit']})")
        for item in row["later_exits"]:
            print(f"  the file records {item['phase']} exit at line {item['line']} "
                  f"({item['commit']} {item['time']})")
            if item["after_status"]:
                print("  rule: later-phase exit after status")
        if "14-day rule" in row["rules"]:
            print(f"  rule: 14-day rule, {row['age_days']} days, "
                  f"{len(row['commits'])} later commits, {row['added']} added lines")
            print(f"  commits: {', '.join(row['commits'])}")
            if len(row["later_headings"]) >= 2:
                for heading in row["later_headings"]:
                    print(f"  line {heading['line']}: {heading['heading']}")
    print(f"NOT FLAGGED ({len(result['not_flagged'])})")
    print(f"CANNOT JUDGE ({len(result['cannot_judge'])})")
    for row in result["cannot_judge"]:
        quote = f" — {row['status']!r}" if "status" in row else ""
        print(f"{row['mission']}  {row['path']}: {row['reason']}{quote}")
    print(f"NO FILE ({len(result['no_file'])})")
    for row in result["no_file"]:
        path = f"  {row['path']}" if row["path"] else ""
        print(f"{row['mission']}{path}: {row['reason']}")


def main(argv=None, *, reader=read_mission_records):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--json", action="store_true", help="emit one JSON object")
    args = parser.parse_args(argv)
    result = dict(records_read=0, files_read=0, **{key: [] for key in GROUPS})
    try:
        records = reader()
        if not records:
            raise ReadFailure("substrate returned no mission records")
        result["records_read"] = len(records)
        scan(records, result)
    except (OSError, ValueError, ReadFailure) as error:
        result["error"] = str(error)
        print(f"ERROR: {error}", file=sys.stderr)
    result["counts"] = {key: len(result[key]) for key in GROUPS}
    result["group_total"] = sum(result["counts"].values())
    if result["group_total"] != result["records_read"]:
        message = f"group total {result['group_total']} differs from {result['records_read']} records"
        result.setdefault("error", message)
        print(f"ERROR: {message}", file=sys.stderr)
    if args.json:
        print(json.dumps(result, ensure_ascii=False))
    else:
        print_human(result)
    if "error" in result:
        return 2
    return int(bool(result["flagged"]))


if __name__ == "__main__":
    raise SystemExit(main())
