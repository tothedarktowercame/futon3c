#!/usr/bin/env python3
"""Build the conservative intake queue for PaperPrinter reconstruction.

An exact sub-rule mention in a retained campaign report is only a lead: it does
not establish a production boundary, a replay, or conformance.  This index lets
the reconstruction campaign mine accepted packets in clusters without making
those stronger claims.
"""
from __future__ import annotations

import csv
import hashlib
import json
import os
from pathlib import Path
import re
import tempfile


HOME = Path.home()
ENDGAME = HOME / "storage/apm-endgame"
REPORT_ROOT = HOME / "notes/claude-16/coord"
OUT = HOME / "storage/cascade-live/hazel-harness/paperprinter/intake.json"
SURVEY_ROOT = HOME / "storage/cascade-live/hazel-harness/paperprinter"
PILOT = HOME / "storage/cascade-live/hazel-harness/paperprinter/r1-r11-pilot"


def rows(path: Path) -> list[dict[str, str]]:
    with path.open(encoding="utf-8", newline="") as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def latest_ledger() -> Path:
    candidates = list(ENDGAME.glob("head-*/subrule-ledger.tsv"))
    if not candidates:
        raise RuntimeError("no accepted-head subrule ledger")
    return max(candidates, key=lambda path: path.stat().st_mtime)


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def exact_token(text: str, token: str) -> bool:
    return re.search(r"(?<![A-Za-z0-9.])" + re.escape(token) + r"(?![A-Za-z0-9.])", text) is not None


def wave_packet(path: Path, subrule_ids: list[str]) -> dict | None:
    """Describe one current wave packet without inferring completion from prose."""
    production_path = path / "production.json"
    fixtures_path = path / "typed-fixtures.json"
    certificate_path = path / "room-certificate.json"
    try:
        production = json.loads(production_path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    production_id = str(production.get("production_id") or "")
    explicit_target = production.get("tracker_id") or production.get("subrule_id")
    matches = ([explicit_target] if explicit_target in subrule_ids else
               [sid for sid in subrule_ids if exact_token(production_id, sid)])
    target = max(matches, key=len) if matches else None
    evidence = [{"path": str(production_path), "sha256": digest(production_path)}]
    stage = "production-proposed"
    if fixtures_path.is_file():
        evidence.append({"path": str(fixtures_path), "sha256": digest(fixtures_path)})
        stage = "fixtures-retained"
    try:
        certificate = json.loads(certificate_path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        certificate = {}
    if certificate.get("state") == "room-replayed":
        evidence.append({"path": str(certificate_path), "sha256": digest(certificate_path)})
        stage = "room-replayed"
    return {
        "wave": path.name,
        "production_id": production_id,
        "target": target,
        "stage": stage,
        "source_revision": production.get("source_revision"),
        "claim_boundary": production.get("claim_boundary"),
        "evidence": evidence,
    }


def main() -> None:
    ledger = latest_ledger()
    subrules = rows(ledger)
    subrule_ids = [row["id"] for row in subrules]
    reports = sorted(p for p in REPORT_ROOT.rglob("*") if p.is_file() and "REPORT" in p.name)
    report_text: dict[Path, str] = {}
    for path in reports:
        try:
            report_text[path] = path.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue

    surveyed: dict[str, dict] = {}
    for path in SURVEY_ROOT.glob("*-survey/production.json"):
        try:
            record = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        production_id = record.get("production_id")
        if production_id:
            surveyed[production_id] = {"path": path, "record": record}

    blocked: dict[str, dict] = {}
    for path in SURVEY_ROOT.glob("*-survey/blocker.json"):
        try:
            record = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        production_id = record.get("production_id")
        if production_id:
            blocked[production_id] = {"path": path, "record": record}

    waves = [packet for path in sorted(SURVEY_ROOT.glob("w*-*"))
             if path.is_dir() for packet in [wave_packet(path, subrule_ids)] if packet]
    waves_by_target: dict[str, list[dict]] = {}
    for packet in waves:
        if packet["target"]:
            waves_by_target.setdefault(packet["target"], []).append(packet)

    items = []
    counts = {"room-replayed": 0, "conformance-open": 0, "named-blocker": 0, "surveyed": 0,
              "fixtures-reproduced": 0,
              "packet-evidence-candidate": 0, "unmapped": 0}
    for row in subrules:
        sid = row["id"]
        hits = [path for path, text in report_text.items() if exact_token(text, sid)]
        if sid == "R1.1" and (PILOT / "manifest.json").is_file():
            state = "room-replayed"
            evidence = [{"path": str(PILOT / "manifest.json"),
                         "sha256": digest(PILOT / "manifest.json")}]
        elif (sid == "R1.2" and sid not in surveyed
              and (PILOT / "r11-r12-composition.json").is_file()):
            state = "conformance-open"
            evidence = [{"path": str(PILOT / "r11-r12-composition.json"),
                         "sha256": digest(PILOT / "r11-r12-composition.json")}]
        elif sid in blocked:
            path = blocked[sid]["path"]
            record = blocked[sid]["record"]
            state = "named-blocker"
            evidence = [{"path": str(path), "sha256": digest(path)}]
        elif sid in surveyed:
            path = surveyed[sid]["path"]
            fixture_path = path.with_name("typed-fixtures.json")
            room_certificate_path = path.with_name("room-certificate.json")
            try:
                fixture_record = json.loads(fixture_path.read_text(encoding="utf-8"))
            except (OSError, ValueError):
                fixture_record = {}
            try:
                room_certificate = json.loads(room_certificate_path.read_text(encoding="utf-8"))
            except (OSError, ValueError):
                room_certificate = {}
            if room_certificate.get("state") == "room-replayed":
                state = "room-replayed"
                evidence = [{"path": str(path), "sha256": digest(path)},
                            {"path": str(fixture_path), "sha256": digest(fixture_path)},
                            {"path": str(room_certificate_path), "sha256": digest(room_certificate_path)}]
            elif fixture_record.get("state") == "fixtures-reproduced":
                state = "fixtures-reproduced"
                evidence = [{"path": str(path), "sha256": digest(path)},
                            {"path": str(fixture_path), "sha256": digest(fixture_path)}]
            else:
                state = "surveyed"
                evidence = [{"path": str(path), "sha256": digest(path)}]
        elif hits:
            state = "packet-evidence-candidate"
            evidence = [{"path": str(path), "sha256": digest(path)} for path in hits]
        else:
            state = "unmapped"
            evidence = []
        counts[state] += 1
        items.append({
            "id": sid,
            "parent": row["parent"],
            "state": state,
            "evidence": evidence,
            "claim_boundary": (
                (blocked[sid]["record"].get("named_blocker")
                 or blocked[sid]["record"].get("blocker_id")
                 or "named blocker") + ": "
                + (blocked[sid]["record"].get("why_blocked")
                   or blocked[sid]["record"].get("reason")
                   or "")
                if state == "named-blocker" else
                "Exact report mention only; production boundary, accepted ancestry, fixtures, and replay remain unchecked."
                if state == "packet-evidence-candidate" else
                "Typed production boundary surveyed; fixtures, Hazel replay, and agreement remain unchecked."
                if state == "surveyed" else None
                if state != "fixtures-reproduced" else
                "Positive and refusal fixtures reproduced; Hazel replay and agreement remain unchecked."
            ),
            "wave_packets": waves_by_target.get(sid, []),
        })

    result = {
        "schema": "paperprinter-reconstruction-intake-v1",
        "source": {"ledger": str(ledger), "ledger_sha256": digest(ledger),
                   "report_root": str(REPORT_ROOT), "reports_scanned": len(report_text)},
        "counts": counts,
        "items": items,
        "current_wave": {
            "counts": {
                state: sum(packet["stage"] == state for packet in waves)
                for state in ("production-proposed", "fixtures-retained", "room-replayed")
            },
            "packets": waves,
            "unmapped": [packet for packet in waves if packet["target"] is None],
        },
        "next_selection_rule": "Mine packet-evidence candidates by shared implementation site; do not dispatch one room per sub-rule.",
    }
    OUT.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", encoding="utf-8", dir=OUT.parent, delete=False) as stream:
        json.dump(result, stream, indent=2)
        stream.write("\n")
        temp = Path(stream.name)
    os.replace(temp, OUT)
    print(OUT)
    print(json.dumps(counts, sort_keys=True))


if __name__ == "__main__":
    main()
