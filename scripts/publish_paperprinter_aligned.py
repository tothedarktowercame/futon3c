#!/usr/bin/env python3
"""Build and publish the checked PaperPrinter aligned-proof index."""

from __future__ import annotations

import argparse
import csv
import hashlib
import html
import json
import os
import re
import shutil
import subprocess
import sys
import urllib.request
from urllib.parse import urljoin
from collections import Counter, defaultdict
from datetime import datetime, timezone
from pathlib import Path

import paperprinter_workflow
import paperprinter_browse

EVIDENCE_LABELS = {
    "accepted": "A1–A7 machine-qualified",
    "legacy-completed": "Legacy aligned HTML",
    "preview": "Preview HTML",
    "pending": "No canonical proof published",
}
LEAN_REPO = Path("/home/joe/code/apm-lean")
# A browsing copy, not the authority pin of any alignment packet.
LEAN_BROWSE_REV = "bcdbf5832090f525d3ee89d45bca72c64024d09e"
LEAN_BROWSE_ROOT = f"https://github.com/tothedarktowercame/apm-lean/blob/{LEAN_BROWSE_REV}/problems/"
QC_LABELS = {"PASS": "Pass", "CHANGES_REQUIRED": "Changes required", "FAILURE": "Failure",
             "BLOCKED": "Blocked"}
EXPECTED_PAGES = 449
EXPECTED_CENSUS_ROWS = 152
EXPECTED_ZERO_MARKER_PAGES = 74
EXPECTED_NONZERO_MARKER_PAGES = 78
EXPECTED_CENSUS_INTERSECTION = 151
EXPECTED_PUBLICATION_ONLY = 298
EXPECTED_CENSUS_ONLY = "t01A05"
SETS = {"accepted", "active", "next", "cleanup", "blocked"}
CENSUS_FIELDS = ["page", "census_id", "printer_commit", "environment_id",
                 "marker_count", "record_path", "record_sha256"]
STORAGE_ROOT = Path("/home/joe/storage")
CENSUS_SUPPLIER = STORAGE_ROOT / "paperprinter-aligned/campaign/publication/printer-census-metadata.tsv"
CENSUS_RECEIPT = STORAGE_ROOT / "paperprinter-aligned/campaign/publication/printer-census-metadata-receipt.json"
INCOMPLETE_LIST = STORAGE_ROOT / "paperprinter-aligned/full-run-ea428664a/incomplete-19-from-apm-lean-README.txt"
INCOMPLETE_LIST_SHA256 = "c24b7184daecbffd68f7dbc2139339da034cee71a32249c26d527a3dac56c9fd"
PUBLICATION_MANIFEST = STORAGE_ROOT / "paperprinter-aligned/full-run-ea428664a/completed-449.txt"
LIVE_WORK_SUPPLIER = STORAGE_ROOT / "paperprinter-aligned/campaign/publication/paperprinter-live-work.tsv"
LIVE_WORK_LOG = STORAGE_ROOT / "paperprinter-aligned/campaign/publication/paperprinter-live-work-log.tsv"
LIVE_WORK_COMMIT_REPO = Path("/home/joe/code/mfuton-share")
LIVE_WORK_FIELDS = [
    "schema", "work_id", "unit", "batch", "page", "scope", "activity", "stage",
    "lifecycle", "started_at_utc", "updated_at_utc", "lease_expires_at_utc",
    "agency_job_id", "artifact_pointer", "reach_status", "reach_count", "note",
]
LIVE_WORK_LOG_FIELDS = LIVE_WORK_FIELDS + ["finished_at_utc", "outcome"]
LIVE_STATES = {"announced", "queued", "running", "invoking", "parked"}
CORE_CEILING = 26
STATE_FIELDS = [
    "set", "page", "printer_pin", "updated_at_utc", "note",
    "receipt_path", "receipt_sha256", "record_sha256", "html_sha256",
]
LOG_HEADER = "utc\trelease_id\tpage\treceipt_sha256\tresult\n"
REDIRECT = b"""<!doctype html><meta charset=\"utf-8\"><meta http-equiv=\"refresh\" content=\"0; url=current/\"><title>Aligned proofs</title><p><a href=\"current/\">Open the current aligned-proof corpus</a>.</p>\n"""


class PublicationError(RuntimeError):
    pass


def sha256_path(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_prefix(path: Path, length: int) -> str:
    h = hashlib.sha256()
    with path.open("rb") as stream:
        remaining = length
        while remaining:
            chunk = stream.read(min(1024 * 1024, remaining))
            if not chunk:
                raise PublicationError("publication log is shorter than witnessed prefix")
            h.update(chunk)
            remaining -= len(chunk)
    return h.hexdigest()


def require_committed(path: Path, repo: Path) -> None:
    try:
        relative = path.resolve().relative_to(repo.resolve())
    except ValueError as error:
        raise PublicationError(f"supplier path escapes storage repository: {path}") from error
    result = subprocess.run(["git", "-C", str(repo), "show", f"HEAD:{relative.as_posix()}"],
                            capture_output=True, check=False)
    if result.returncode or hashlib.sha256(result.stdout).hexdigest() != sha256_path(path):
        raise PublicationError(f"supplier is absent from or differs from committed HEAD: {relative}")


def parse_live_utc(value: str, field: str) -> datetime:
    if not re.fullmatch(r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z", value):
        raise PublicationError(f"live-work {field} is not canonical UTC")
    return datetime.strptime(value, "%Y-%m-%dT%H:%M:%SZ").replace(tzinfo=timezone.utc)


def _live_artifact(row: dict[str, str], pages: set[str], storage_root: Path,
                   commit_repo: Path) -> Path | None:
    pointer = row["artifact_pointer"]
    commit = re.fullmatch(r"commit:([0-9a-f]{40})", pointer)
    if commit:
        repositories = [commit_repo]
        if (storage_root / ".git").exists() and storage_root not in repositories:
            repositories.append(storage_root)
        if not any(subprocess.run(
                ["git", "-C", str(repo), "cat-file", "-e", commit.group(1) + "^{commit}"],
                capture_output=True, check=False).returncode == 0 for repo in repositories):
            raise PublicationError("live-work commit artifact is missing or placeholder")
        return None
    bound_path = re.fullmatch(r"path:([^@]+)@([0-9a-f]{64})", pointer)
    if not bound_path:
        raise PublicationError("live-work artifact pointer is malformed")
    relative = Path(bound_path.group(1))
    if relative.is_absolute() or ".." in relative.parts:
        raise PublicationError("live-work artifact path escapes storage")
    path = storage_root / relative
    if path.is_symlink() or not path.is_file():
        raise PublicationError("live-work artifact is missing or symlinked")
    try:
        path.resolve().relative_to(storage_root.resolve())
    except ValueError as error:
        raise PublicationError("live-work artifact path escapes storage") from error
    if sha256_path(path) != bound_path.group(2):
        raise PublicationError("live-work artifact hash differs")
    if row["scope"] == "global" and row["reach_status"] == "measured":
        measured = [line.strip() for line in path.read_text().splitlines() if line.strip()]
        if len(measured) != len(set(measured)) or any(page not in pages for page in measured):
            raise PublicationError("measured live-work artifact has duplicate/unknown pages")
        if str(len(measured)) != row["reach_count"]:
            raise PublicationError("measured live-work reach count differs from artifact")
    return path


def _validate_live_row(row: dict[str, str], pages: set[str], storage_root: Path,
                       commit_repo: Path, now: datetime, terminal: bool = False,
                       require_unexpired: bool = True) -> dict:
    if row["schema"] != "paperprinter-live-work/v1":
        raise PublicationError("live-work schema differs")
    if not re.fullmatch(r"[a-z0-9]+(?:-[a-z0-9]+)*", row["work_id"]):
        raise PublicationError("live-work id is not stable lowercase")
    if row["scope"] not in {"page", "global"}:
        raise PublicationError("live-work scope differs")
    if row["activity"] not in {"author", "review", "integration", "census", "rework"}:
        raise PublicationError("live-work activity differs")
    if row["lifecycle"] not in {"running", "blocked"}:
        raise PublicationError("live-work lifecycle differs")
    if not re.fullmatch(r"invoke-[0-9]+-[0-9]+-[0-9a-f]+", row["agency_job_id"]):
        raise PublicationError("live-work Agency job id differs")
    if re.search(r"(?i)\baccepted\b|\bcomplete(?:d)?\b|\bpass\b|\bA[1-8](?:\s*[–-]\s*A?[1-8])?\b", row["stage"]):
        raise PublicationError("live-work stage forges qualification")
    if (len(row["note"]) > 300 or any(char in row["note"] for char in "\t\r\n")
            or re.search(r"(?i)\baccepted\b|\bA1\s*[–-]\s*A7\b|\bA8\b|receipt(?: hash)?|"
                         r"\bevidence\b|\bworkflow\b|printer pin|\b\d+\s+active pages\b", row["note"])):
        raise PublicationError("live-work note contains promotion wording or invalid text")
    started = parse_live_utc(row["started_at_utc"], "started_at_utc")
    updated = parse_live_utc(row["updated_at_utc"], "updated_at_utc")
    expires = parse_live_utc(row["lease_expires_at_utc"], "lease_expires_at_utc")
    if not (started <= updated < expires):
        raise PublicationError("live-work timestamps are reversed")
    if (expires - updated).total_seconds() > 6 * 3600:
        raise PublicationError("live-work lease exceeds six hours")
    if require_unexpired and not terminal and now >= expires:
        raise PublicationError("live-work lease is expired")
    if row["scope"] == "page":
        if row["page"] not in pages or row["reach_status"] != "measured" or row["reach_count"] != "1":
            raise PublicationError("page live-work scope/reach is invalid")
    else:
        if row["page"] != "-":
            raise PublicationError("global live-work row names a page")
        if row["reach_status"] not in {"measured", "inferred", "unknown"}:
            raise PublicationError("global live-work reach status differs")
        if row["reach_status"] == "measured":
            if not re.fullmatch(r"0|[1-9][0-9]*", row["reach_count"]):
                raise PublicationError("measured live-work reach is not canonical")
        elif row["reach_count"] != "-":
            raise PublicationError("unknown/inferred live-work reach has numeric count")
    artifact = _live_artifact(row, pages, storage_root, commit_repo)
    if row["scope"] == "global" and row["reach_status"] == "measured" and artifact is None:
        raise PublicationError("measured global live-work lacks exact page artifact")
    core_match = re.search(r"(?:^|\s)Core ceiling: ([0-9]+)\.", row["note"])
    core_limit = int(core_match.group(1)) if core_match else None
    if core_limit is not None and core_limit <= 0:
        raise PublicationError("live-work core ceiling is invalid")
    result = dict(row)
    result["core_limit"] = core_limit
    return result


def load_live_work_attribution(
        pages: list[str], supplier: Path = LIVE_WORK_SUPPLIER, log_path: Path = LIVE_WORK_LOG,
        storage_root: Path = STORAGE_ROOT, commit_repo: Path = LIVE_WORK_COMMIT_REPO,
        require_git_commit: bool = True, now: datetime | None = None,
        require_unexpired: bool = True) -> tuple[list[dict], list[dict]]:
    now = now or datetime.now(timezone.utc)
    canonical = storage_root / "paperprinter-aligned/campaign/publication/paperprinter-live-work.tsv"
    canonical_log = storage_root / "paperprinter-aligned/campaign/publication/paperprinter-live-work-log.tsv"
    if require_git_commit and (supplier != canonical or log_path != canonical_log):
        raise PublicationError("live-work supplier/log path is not canonical")
    for path in (supplier, log_path):
        if path.is_symlink() or not path.is_file():
            raise PublicationError("live-work supplier/log is missing or symlinked")
        if require_git_commit:
            require_committed(path, storage_root)
    with supplier.open(newline="") as stream:
        reader = csv.DictReader(stream, delimiter="\t")
        if reader.fieldnames != LIVE_WORK_FIELDS:
            raise PublicationError("live-work fields differ or contain promotion fields")
        raw_live = list(reader)
    with log_path.open(newline="") as stream:
        reader = csv.DictReader(stream, delimiter="\t")
        if reader.fieldnames != LIVE_WORK_LOG_FIELDS:
            raise PublicationError("live-work log fields differ")
        raw_log = list(reader)
    page_set = set(pages)
    live = [_validate_live_row(row, page_set, storage_root, commit_repo, now,
                               require_unexpired=require_unexpired) for row in raw_live]
    history = []
    for row in raw_log:
        checked = _validate_live_row(row, page_set, storage_root, commit_repo, now, terminal=True)
        finished = parse_live_utc(row["finished_at_utc"], "finished_at_utc")
        if row["outcome"] not in {"completed", "failed", "expired"} or finished < parse_live_utc(row["updated_at_utc"], "updated_at_utc"):
            raise PublicationError("live-work terminal transition differs")
        history.append(checked | {"finished_at_utc": row["finished_at_utc"], "outcome": row["outcome"]})
    if len({row["work_id"] for row in live}) != len(live):
        raise PublicationError("duplicate live-work id")
    if len({(row["agency_job_id"], row["page"]) for row in live}) != len(live):
        raise PublicationError("reused live-work idempotency key")
    page_rows = [row["page"] for row in live if row["scope"] == "page"]
    if len(page_rows) != len(set(page_rows)):
        raise PublicationError("duplicate live-work page")
    terminal_keys = {(row["agency_job_id"], row["page"]) for row in history}
    if any((row["agency_job_id"], row["page"]) in terminal_keys for row in live):
        raise PublicationError("terminal live-work idempotency key remains live")
    bounded = sum(row["core_limit"] or 0 for row in live)
    if bounded > CORE_CEILING:
        raise PublicationError("live-work bounded cores exceed 26")
    return live, history


def _safe_census_file(storage_root: Path, relative_text: str, records_root: Path) -> Path:
    relative = Path(relative_text)
    if relative.is_absolute() or ".." in relative.parts:
        raise PublicationError(f"unsafe printer-census path: {relative_text}")
    path = storage_root / relative
    if path.is_symlink() or not path.is_file():
        raise PublicationError(f"printer-census file is missing or symlinked: {relative_text}")
    if path.resolve().parent != records_root.resolve():
        raise PublicationError(f"printer-census record escapes records root: {relative_text}")
    return path


def load_printer_census_metadata(
        pages: list[str], supplier: Path = CENSUS_SUPPLIER,
        receipt_path: Path = CENSUS_RECEIPT, storage_root: Path = STORAGE_ROOT,
        require_git_commit: bool = True,
        incomplete_list: Path = INCOMPLETE_LIST,
        publication_manifest: Path = PUBLICATION_MANIFEST) -> tuple[dict[str, dict], dict]:
    canonical_supplier = storage_root / "paperprinter-aligned/campaign/publication/printer-census-metadata.tsv"
    canonical_receipt = storage_root / "paperprinter-aligned/campaign/publication/printer-census-metadata-receipt.json"
    if require_git_commit and supplier != canonical_supplier:
        raise PublicationError("printer-census supplier is not the canonical path")
    if require_git_commit and receipt_path != canonical_receipt:
        raise PublicationError("printer-census receipt is not the canonical path")
    for path in (supplier, receipt_path):
        if path.is_symlink() or not path.is_file():
            raise PublicationError(f"printer-census supplier artifact missing or symlinked: {path}")
        if require_git_commit:
            require_committed(path, storage_root)
    if incomplete_list.is_symlink() or not incomplete_list.is_file():
        raise PublicationError("incomplete-page supplier is missing or symlinked")
    if sha256_path(incomplete_list) != INCOMPLETE_LIST_SHA256:
        raise PublicationError("incomplete-page supplier hash mismatch")
    if require_git_commit:
        require_committed(incomplete_list, storage_root)
    incomplete_pages = [line.strip() for line in incomplete_list.read_text().splitlines() if line.strip()]
    if len(incomplete_pages) != 19 or len(set(incomplete_pages)) != 19:
        raise PublicationError("incomplete-page supplier does not contain 19 unique pages")
    receipt = json.loads(receipt_path.read_text())
    receipt_fields = {
        "schema", "supplier_path", "supplier_sha256", "rows", "zero_marker_pages",
        "nonzero_marker_pages", "census_id", "printer_commit", "environment_id",
        "environment_id_status", "census_page_set_sha256", "render_script_path",
        "render_script_sha256", "run_log_path", "run_log_sha256", "records_root",
        "publication_manifest_path", "publication_manifest_sha256",
        "publication_intersection_rows", "publication_not_in_census_rows",
        "census_only_pages", "incomplete_19_path", "incomplete_19_sha256",
    }
    if set(receipt) != receipt_fields:
        raise PublicationError("printer-census receipt fields differ or contain promotion fields")
    if receipt["schema"] != "paperprinter-printer-census-metadata/v2":
        raise PublicationError("printer-census receipt schema differs")
    if receipt["supplier_path"] != supplier.relative_to(storage_root).as_posix():
        raise PublicationError("printer-census supplier identity differs")
    if receipt["supplier_sha256"] != sha256_path(supplier):
        raise PublicationError("printer-census supplier hash mismatch")
    bound_files = {
        "publication_manifest": publication_manifest,
        "incomplete_19": incomplete_list,
    }
    for name, path in bound_files.items():
        relative = Path(receipt[f"{name}_path"])
        if relative.is_absolute() or ".." in relative.parts:
            raise PublicationError(f"unsafe {name} path")
        if path.resolve() != (storage_root / relative).resolve():
            raise PublicationError(f"{name} identity differs")
        if path.is_symlink() or not path.is_file() or sha256_path(path) != receipt[f"{name}_sha256"]:
            raise PublicationError(f"{name} hash mismatch")
    records_relative = Path(receipt["records_root"])
    if records_relative.is_absolute() or ".." in records_relative.parts:
        raise PublicationError("unsafe printer-census records root")
    records_root = storage_root / records_relative
    if records_root.is_symlink() or not records_root.is_dir():
        raise PublicationError("printer-census records root is missing or symlinked")
    for name in ("render_script", "run_log"):
        relative = Path(receipt[f"{name}_path"])
        if relative.is_absolute() or ".." in relative.parts:
            raise PublicationError(f"unsafe {name} path")
        path = storage_root / relative
        if path.is_symlink() or not path.is_file() or sha256_path(path) != receipt[f"{name}_sha256"]:
            raise PublicationError(f"{name} hash mismatch")
    with supplier.open(newline="") as stream:
        reader = csv.DictReader(stream, delimiter="\t")
        if reader.fieldnames != CENSUS_FIELDS:
            raise PublicationError("printer-census fields differ or contain promotion fields")
        rows = list(reader)
    if len(rows) != EXPECTED_CENSUS_ROWS or receipt["rows"] != EXPECTED_CENSUS_ROWS:
        raise PublicationError("printer-census row count differs from 152")
    by_page = {}
    for raw in rows:
        page = raw["page"]
        if page in by_page:
            raise PublicationError(f"duplicate printer-census page: {page}")
        if page not in pages and page != EXPECTED_CENSUS_ONLY:
            raise PublicationError(f"unknown printer-census page: {page}")
        if (raw["census_id"], raw["printer_commit"], raw["environment_id"]) != (
                receipt["census_id"], receipt["printer_commit"], receipt["environment_id"]):
            raise PublicationError(f"mixed census, commit, or environment at {page}")
        try:
            marker_count = int(raw["marker_count"])
        except ValueError as error:
            raise PublicationError(f"invalid marker count for {page}") from error
        if marker_count < 0 or str(marker_count) != raw["marker_count"]:
            raise PublicationError(f"noncanonical marker count for {page}")
        record = _safe_census_file(storage_root, raw["record_path"], records_root)
        if record.name != f"{page}.records.jsonl" or sha256_path(record) != raw["record_sha256"]:
            raise PublicationError(f"record identity/hash mismatch for {page}")
        try:
            records = [json.loads(line) for line in record.read_text().splitlines() if line.strip()]
        except (UnicodeDecodeError, json.JSONDecodeError) as error:
            raise PublicationError(f"invalid record JSON for {page}") from error
        actual = sum((entry.get("proof") or "").count("\\grammargap{") for entry in records)
        if actual != marker_count:
            raise PublicationError(f"record/count mismatch for {page}: {marker_count} != {actual}")
        row = dict(raw)
        row["marker_count"] = marker_count
        by_page[page] = row
    zero = sum(row["marker_count"] == 0 for row in by_page.values())
    nonzero = len(by_page) - zero
    if (zero, nonzero) != (EXPECTED_ZERO_MARKER_PAGES, EXPECTED_NONZERO_MARKER_PAGES):
        raise PublicationError(f"printer-census totals differ: {zero}/{nonzero}")
    if (receipt["zero_marker_pages"], receipt["nonzero_marker_pages"]) != (zero, nonzero):
        raise PublicationError("printer-census receipt totals differ")
    page_set = "".join(page + "\n" for page in sorted(by_page)).encode()
    if hashlib.sha256(page_set).hexdigest() != receipt["census_page_set_sha256"]:
        raise PublicationError("printer-census page-set hash mismatch")
    publication_set = set(pages)
    census_set = set(by_page)
    intersection = census_set & publication_set
    publication_only = publication_set - census_set
    census_only = census_set - publication_set
    expected_census_only = set() if EXPECTED_CENSUS_ONLY is None else {EXPECTED_CENSUS_ONLY}
    if (len(intersection), len(publication_only), census_only) != (
            EXPECTED_CENSUS_INTERSECTION, EXPECTED_PUBLICATION_ONLY, expected_census_only):
        raise PublicationError(
            f"printer-census/publication set arithmetic differs: "
            f"intersection={len(intersection)} publication-only={len(publication_only)} "
            f"census-only={sorted(census_only)}")
    if (receipt["publication_intersection_rows"], receipt["publication_not_in_census_rows"],
            receipt["census_only_pages"]) != (
            len(intersection), len(publication_only), sorted(census_only)):
        raise PublicationError("printer-census receipt set arithmetic differs")
    if EXPECTED_CENSUS_ONLY is not None and EXPECTED_CENSUS_ONLY not in incomplete_pages:
        raise PublicationError("sole census-only page is absent from committed incomplete-page supplier")
    return by_page, receipt


def load_manifest(path: Path) -> list[str]:
    pages = [line.strip() for line in path.read_text().splitlines() if line.strip()]
    if len(pages) != EXPECTED_PAGES:
        raise PublicationError(f"manifest has {len(pages)} pages, expected {EXPECTED_PAGES}")
    if len(set(pages)) != len(pages):
        raise PublicationError("manifest contains duplicate pages")
    if any(not re.fullmatch(r"[abmt](?:\d\d[AJ]\d\d|unk\d\d)", page) for page in pages):
        raise PublicationError("manifest contains an invalid page id")
    return pages


def load_state(path: Path, pages: list[str], artifact_root: Path) -> dict[str, list[dict[str, str]]]:
    by_page: dict[str, list[dict[str, str]]] = defaultdict(list)
    with path.open(newline="") as stream:
        reader = csv.DictReader(stream, delimiter="\t")
        if reader.fieldnames != STATE_FIELDS:
            raise PublicationError(f"state fields differ: {reader.fieldnames}")
        for row in reader:
            if row["set"] not in SETS:
                raise PublicationError(f"unknown state set {row['set']}")
            if row["page"] not in pages:
                raise PublicationError(f"state names unknown page {row['page']}")
            if any(old["set"] == row["set"] for old in by_page[row["page"]]):
                raise PublicationError(f"duplicate state ({row['set']}, {row['page']})")
            if row["set"] == "accepted":
                validate_accepted(row, pages, artifact_root)
            elif any(row[field] != "-" for field in STATE_FIELDS[-4:]):
                raise PublicationError(f"non-accepted row {row['page']} has acceptance fields")
            by_page[row["page"]].append(row)
    return by_page


def validate_accepted(row: dict[str, str], pages: list[str], artifact_root: Path) -> None:
    rel = Path(row["receipt_path"])
    if rel.is_absolute() or ".." in rel.parts or rel.parts[:1] != ("source",):
        raise PublicationError(f"unsafe receipt path for {row['page']}")
    receipt = artifact_root / rel
    source = (artifact_root / "source").resolve()
    if receipt.is_symlink() or not receipt.is_file() or source not in receipt.resolve().parents:
        raise PublicationError(f"receipt is not a regular in-source file for {row['page']}")
    if sha256_path(receipt) != row["receipt_sha256"]:
        raise PublicationError(f"receipt hash mismatch for {row['page']}")
    ordinal = pages.index(row["page"]) + 1
    text = receipt.read_text()
    tokens = [
        f"- Page: manifest {ordinal}, `{row['page']}`.",
        f"- Fresh record: `{row['record_sha256']}`.",
        f"- HTML SHA-256: `{row['html_sha256']}`.",
    ]
    if any(token not in text for token in tokens):
        raise PublicationError(f"receipt tokens mismatch for {row['page']}")
    gate_prefixes = (
        f"A7 FINAL CHECK OK page={row['page']} ",
        f"A8 FINAL CHECK OK page={row['page']} ",  # frozen pre-renumbering receipts
    )
    gates = [line for line in text.splitlines() if line.startswith(gate_prefixes)]
    if len(gates) != 1 or not gates[0].endswith("A6=PASS HTML=0/0"):
        raise PublicationError(f"final-check token mismatch for {row['page']}")
    page_html = artifact_root / "html" / f"{row['page']}.html"
    if not page_html.is_file() or page_html.is_symlink():
        raise PublicationError(f"accepted HTML missing for {row['page']}")
    if sha256_path(page_html) != row["html_sha256"]:
        raise PublicationError(f"accepted HTML changed for {row['page']}")


def newest_receipt(staging: Path, public_root: Path) -> Path | None:
    receipts = list(staging.glob("*/release-receipt.json"))
    releases = public_root / "releases"
    if releases.exists():
        receipts += list(releases.glob("*/release-receipt.json"))
    return max(receipts, key=lambda p: p.parent.name, default=None)


def validate_log(log_path: Path, staging: Path, public_root: Path) -> tuple[int, str]:
    prior = newest_receipt(staging, public_root)
    if log_path.exists():
        data = log_path.read_bytes()
        if not data.startswith(LOG_HEADER.encode()):
            raise PublicationError("publication log header is missing or changed")
    else:
        data = b""
    if prior:
        witness = json.loads(prior.read_text())["log_prefix"]
        if len(data) < witness["length"]:
            raise PublicationError("publication log was truncated")
        if hashlib.sha256(data[: witness["length"]]).hexdigest() != witness["sha256"]:
            raise PublicationError("publication log witnessed prefix was rewritten")
    return len(data), hashlib.sha256(data).hexdigest()


def classify(pages: list[str], states: dict[str, list[dict[str, str]]], artifact_root: Path):
    result = []
    for ordinal, page in enumerate(pages, 1):
        rows = states.get(page, [])
        accepted = next((row for row in rows if row["set"] == "accepted"), None)
        page_html = artifact_root / "html" / f"{page}.html"
        run = artifact_root / "source" / f"{page}-run.md"
        if page_html.is_symlink():
            raise PublicationError(f"standard HTML is a symlink: {page}")
        if accepted:
            evidence = "accepted"
        elif page_html.is_file() and run.is_file():
            evidence = "legacy-completed"
        elif page_html.is_file():
            evidence = "preview"
        else:
            evidence = "pending"
        workflows = ",".join(sorted(row["set"] for row in rows)) or "-"
        note = " | ".join(row["note"] for row in rows) or ""
        result.append({
            "page": page, "ordinal": ordinal, "evidence": evidence,
            "workflow": workflows, "note": note, "html": page_html if page_html.is_file() else None,
            "page_defect_count": (page_html.read_text(errors="replace").lower().count("page defect")
                                  if page_html.is_file() else None),
        })
    if len(result) != len(pages):
        raise PublicationError("classification is not exhaustive")
    return result


def lean_browse_url(page: str) -> str:
    return f"{LEAN_BROWSE_ROOT}{page}/lean/Main.lean"


AUTHOR_INVENTORY_NAME = "author-inventory.json"
AUTHOR_LABELS = {
    "packet": "Rendered packet candidate",
    "partial": "Partial authoring located",
    "blocked": "Blocker receipt located",
    "checkpoint": "Other checkpoint located",
    "missing-input": "Approved records not found",
    "unlocated": "No retained evidence located",
}


def read_author_inventory(data, manifest_hash, pending_pages):
    value = json.loads(data)
    if (value.get("schema") != "paperprinter-author-inventory/v1"
            or value.get("manifest_sha256") != manifest_hash
            or not isinstance(value.get("as_of"), str)
            or not isinstance(value.get("git_since"), str)
            or not isinstance(value.get("rows"), dict)
            or set(value["rows"]) != set(pending_pages)):
        raise PublicationError("author inventory does not match the exact pending manifest")
    for row in value["rows"].values():
        if (not isinstance(row, dict) or row.get("category") not in AUTHOR_LABELS
                or not isinstance(row.get("evidence"), dict)):
            raise PublicationError("invalid author inventory row")
    return value


def has_later_blocker(row):
    evidence = row.get("evidence", {})
    packet, blocker = evidence.get("packet"), evidence.get("blocked")
    return bool(packet and blocker and datetime.fromisoformat(blocker["at"]) > datetime.fromisoformat(packet["at"]))


def author_panel(inventory):
    if not inventory:
        return ""
    totals = Counter(row["category"] for row in inventory["rows"].values())
    later_blockers = sum(has_later_blocker(row) for row in inventory["rows"].values())
    counts = "".join(f'<li>{label}: <strong>{totals[key]}</strong></li>'
                     for key, label in AUTHOR_LABELS.items())
    return (f'<section id="author-inventory"><h2>Authoring inventory: {len(inventory["rows"])} pages without a canonical proof release</h2>'
            f'<p>Snapshot {html.escape(inventory["as_of"])}. <a href="{AUTHOR_INVENTORY_NAME}">Download the page-by-page evidence (JSON)</a>.</p>'
            f'<ul>{counts}</ul>'
            '<p>A <strong>rendered packet candidate</strong> has a committed author readiness receipt and HTML matching '
            'the receipt’s hash. It is recoverable for review, not necessarily current, independently validated, or ready to publish. '
            f'{later_blockers} candidates also have a later blocker receipt. '
            'Other checkpoints need triage; a checkpoint is not a completed page.</p>'
            '<p>This is the strongest evidence located in retained storage Git history since '
            f'{html.escape(inventory["git_since"])} plus an approved-records lookup. '
            'It does not cover uncommitted files or prove that nothing else exists. '
            'Scheduler job completion and QC queue admission are not authoring completion.</p></section>')


def render_index(rows, release_id: str, counts: Counter, census_only: dict | None = None,
                 qc_snapshot: dict | None = None, author_inventory: dict | None = None,
                 work_snapshot: dict | None = None) -> str:
    qc_counts = Counter()
    body = []
    browse_counts = Counter()
    author_rows = (author_inventory or {}).get("rows", {})
    author_panel_html = author_panel(author_inventory)
    author_filter = ('<label for="author-filter">Authoring</label> <select id="author-filter">'
                     '<option value="">All authoring states</option>' + ''.join(
                         f'<option value="{key}">{label}</option>' for key, label in AUTHOR_LABELS.items())
                     + '</select>' if author_inventory else '')
    for row in rows:
        page = html.escape(row["page"])
        link = f'<a href="pages/{page}.html">{page}</a>' if row["html"] else page
        if row.get("lean_browse"):
            link = f'<a href="{lean_browse_url(page)}">{page}</a>'
        browse = row.get("browse")
        if browse:
            browse_counts[browse["kind"]] += 1
        artifact = {"accepted": "Aligned proof", "legacy-completed": "Aligned proof",
                    "preview": "Preview", "pending": "Lean source only" if row.get("lean_browse") else "—"}
        artifact_text = artifact[row["evidence"]]
        if browse:
            label = "Read authored draft" if browse["kind"] == "draft" else "Read printer-only preview"
            detail = (" · unreviewed" if browse["kind"] == "draft" else
                      " · partial author draft also available" if "partial" in browse else "")
            artifact_text = f'<a href="browse/{page}.html">{label}</a>{detail}'
        qc = (qc_snapshot or {}).get("dispositions", {}).get(row["page"])
        qc_label = QC_LABELS.get(qc, "Not recorded") if qc_snapshot else "Unavailable"
        qc_counts[qc_label] += 1
        census = row.get("printer_census")
        if census is None:
            census_text = "not in this printer census"
            census_value = ""
        elif census["marker_count"] == 0:
            census_text = "Printer census: zero markers at census 7 — not A1–A7 machine qualification"
            census_value = "0"
        else:
            census_text = (f"Printer census: {census['marker_count']} markers at census 7 "
                           "— not A1–A7 machine qualification")
            census_value = str(census["marker_count"])
        author = author_rows.get(row["page"], {})
        author_key = author.get("category", "")
        author_cell = ""
        author_attr = f' data-author="{author_key}"' if author_inventory else ""
        if author_inventory:
            author_text = AUTHOR_LABELS.get(author_key, "—")
            blocker = author.get("evidence", {}).get("blocked")
            if has_later_blocker(author):
                author_text += " · later blocker receipt"
            elif author_key == "partial" and blocker:
                author_text += " · blocker receipt also located"
            author_cell = f'<td>{html.escape(author_text)}</td>'
        classes = (['printer-census-zero'] if census_value == "0" else []) + (['qc-pass'] if qc == "PASS" else [])
        row_class = f' class="{" ".join(classes)}"' if classes else ""
        anchor = f' id="page-{page}"' if work_snapshot or browse else ""
        body.append(
            f'<tr data-status="{row["evidence"]}" data-page="{page}"{row_class} data-census-marker="{census_value}" '
            f'data-manifest-ordinal="{row["ordinal"]}"{author_attr}{anchor}><td>{row["ordinal"]}</td><td>{link}</td>'
            f'<td>{html.escape(EVIDENCE_LABELS[row["evidence"]])}</td><td>{html.escape(row["workflow"])}</td>'
            f'<td>{artifact_text}</td><td>{qc_label}</td><td>{html.escape(row["note"])}</td>'
            f'<td>{row.get("page_defect_count") if row.get("page_defect_count") is not None else "-"}</td>'
            f'<td>{html.escape(census_text)}</td>{author_cell}</tr>'
        )
    summary = ("".join(f"<li>{html.escape(EVIDENCE_LABELS[k])}: <strong>{counts[k]}</strong></li>" for k in EVIDENCE_LABELS))
    qc_summary = "No scheduler QC snapshot available for this release."
    if qc_snapshot:
        totals = " · ".join(f"{qc_counts[label]} {label.lower()}" for label in (*QC_LABELS.values(), "Not recorded"))
        qc_summary = f'Scheduler QC snapshot ({html.escape(qc_snapshot["as_of"])}): {totals}.'
    census_only_html = ""
    if census_only is not None:
        if set(census_only) != set(CENSUS_FIELDS) or census_only["page"] != EXPECTED_CENSUS_ONLY:
            raise PublicationError("invalid census-only entry")
        marker_count = census_only["marker_count"]
        marker_text = ("zero markers" if marker_count == 0 else
                       "1 marker" if marker_count == 1 else f"{marker_count} markers")
        census_only_style = (' class="printer-census-zero" '
                             'style="box-shadow:inset .15rem 0 #aaa;padding:.1rem .75rem"'
                             if marker_count == 0 else "")
        census_only_html = (
            f'<section id="printer-census-only"{census_only_style}><h2>Printer census only</h2>'
            f'<p><strong>{html.escape(census_only["page"])}</strong>: {marker_text} at census 7; '
            'outside the 449-page publication manifest (listed incomplete); '
            'no Alignment evidence class.</p></section>')
    browse_panel = ""
    if browse_counts:
        browse_panel = (f'<section id="reading-copies"><h2>Read the unpublished work</h2><p>'
                        f'<strong>{browse_counts["draft"]}</strong> recovered authored drafts and '
                        f'<strong>{browse_counts["printer"]}</strong> printer-only previews are available in the table. '
                        'They are reading copies, not accepted proofs. The page ID still opens the pinned Lean source '
                        'for unpublished pages. Where no preview is listed, use that Lean link.</p>'
                        '<p><a href="#browse-pages">Find a page and open its reading copy</a>.</p></section>')
    return f"""<!doctype html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width"><title>PaperPrinter aligned proofs</title><style>body{{font:16px system-ui;max-width:1180px;margin:2rem auto;padding:0 1rem}}#working-now{{background:#e7f2ff;border-left:.4rem solid #2368a2;border-radius:.35rem;padding:1rem;margin:1.25rem 0}}#working-now h2{{margin-top:0}}#working-pages{{display:block;font-size:clamp(1.7rem,5vw,3rem);color:#164d7a}}.working-metrics,.working-cards{{display:flex;gap:.8rem;flex-wrap:wrap}}.working-card{{background:#fff;border:1px solid #9bbbd5;border-radius:.3rem;padding:.65rem;min-width:15rem;flex:1}}.working-now-badge{{display:inline-block;margin-left:.4rem;padding:.1rem .35rem;border-radius:.3rem;background:#2368a2;color:#fff;font-size:.75rem}}table{{border-collapse:collapse;width:100%}}th,td{{border-bottom:1px solid #ddd;padding:.45rem;text-align:left;vertical-align:top}}tr.qc-pass{{background:#e7f2ff;box-shadow:inset .3rem 0 #2368a2}}tr[data-status=accepted]{{background:#e8f7e8;box-shadow:inset .3rem 0 #2f7d32}}tr.printer-census-zero{{box-shadow:inset .15rem 0 #aaa}}th button{{font:inherit;font-weight:700;border:0;background:transparent;padding:0;cursor:pointer;text-decoration:underline}}th button:focus-visible{{outline:2px solid #2368a2;outline-offset:3px}}code{{font-size:.9em}}.table-scroll{{overflow-x:auto;margin-top:.6rem}}#working-now summary{{cursor:pointer;font-weight:700}}.qc-pass td:nth-child(6){{font-weight:700;color:#164d7a}}</style></head><body><h1>PaperPrinter aligned proofs</h1><p>Release <code>{release_id}</code>. This is the 449-page manifest, not a claim that every page is complete.</p><p><a href="#browse-pages">Browse proofs and Lean source</a> · <a href="#working-now">Live scheduler activity</a></p>
{browse_panel}{paperprinter_workflow.render(work_snapshot)}<details aria-labelledby="catalog-summary"><summary id="catalog-summary">Release contents (not work queues)</summary><ul>{summary}</ul><p>Aligned proof links open the rendered comparison. <strong>Lean source only</strong> opens the underlying <code>Main.lean</code> on GitHub at commit <code>{LEAN_BROWSE_REV[:10]}</code>, not an aligned proof or a review record.</p></details>
{author_panel_html}<section aria-labelledby="read-quality"><h2 id="read-quality">How to read the quality signals</h2><ul>
<li><strong>Publication:</strong> A1–A7 checks the pinned inputs, render record, site coverage and order, Lean ranges and accounting, marker and old-note dispositions, and HTML integrity. A7 binds the evidence to the exact HTML. Legacy HTML and previews do not have that acceptance evidence in this release.</li>
<li><strong>Human review (A8):</strong> a separate non-author reading against Lean. This index does not report A8 verdicts.</li>
<li><strong>Scheduler QC:</strong> latest recorded outcome at release time for the page’s scheduled work, not an A7 or A8 verdict on the linked artifact. Failure may mean the QC job did not complete. No recorded outcome does not mean pass.</li>
<li><strong>Published page defects:</strong> count of literal “page defect” occurrences in the released HTML. No HTML means not applicable, not zero.</li>
<li><strong>Historical printer census:</strong> <code>\\grammargap</code> counts at census 7; zero there is not a claim of zero current defects.</li></ul></section>
<details id="working-now"><summary>Live scheduler activity</summary><strong id="working-pages">Live feed loading…</strong><p id="working-health" role="status" aria-live="polite">Checking attributed Agency jobs.</p><div class="working-metrics"><span id="working-global"></span><span id="working-cores"></span><span id="working-age"></span></div><div id="working-cards" class="working-cards"></div></details><h2 id="browse-pages">Browse all pages</h2><p id="qc-summary">{qc_summary}</p><label for="page-search">Find a page ID</label> <input id="page-search" type="search"> <label for="evidence-filter">Publication</label> <select id="evidence-filter"><option value="">All pages</option>{''.join(f'<option value="{key}">{html.escape(label)}</option>' for key, label in EVIDENCE_LABELS.items())}</select> {author_filter} <output id="result-count" aria-live="polite"></output><div class="table-scroll"><table><thead><tr><th>#</th><th>Page</th><th>Publication</th><th>Release workflow</th><th>Reading copy</th><th>Scheduler QC</th><th>Release note</th><th>Published page defects</th><th id="printer-census-heading" aria-sort="none"><button type="button" id="printer-census-sort">Historical printer census</button></th>{"<th>Authoring evidence</th>" if author_inventory else ""}</tr></thead><tbody id="publication-rows">{''.join(body)}</tbody></table></div>{census_only_html}<script>(()=>{{const heading=document.getElementById("printer-census-heading");const button=document.getElementById("printer-census-sort");const body=document.getElementById("publication-rows");let ascending=null;function compare(a,b){{const av=a.dataset.censusMarker;const bv=b.dataset.censusMarker;if(av===""||bv===""){{if(av===""&&bv!=="")return 1;if(av!==""&&bv==="")return -1;}}else{{const difference=Number(av)-Number(bv);if(difference!==0)return ascending?difference:-difference;}}return Number(a.dataset.manifestOrdinal)-Number(b.dataset.manifestOrdinal);}}button.addEventListener("click",()=>{{ascending=ascending===true?false:true;const rows=Array.from(body.rows);rows.sort(compare);rows.forEach(row=>body.appendChild(row));heading.setAttribute("aria-sort",ascending?"ascending":"descending");}});const cards=document.getElementById("working-cards");function text(id,value){{document.getElementById(id).textContent=value}}function card(row){{const node=document.createElement("article");node.className="working-card";const title=document.createElement("strong");title.textContent=(row.page&&row.page!=="-"?row.page+" — ":"")+row.activity+" / "+row.stage;const detail=document.createElement("div");detail.textContent=row.state+" · elapsed "+row.elapsed_seconds+"s · quiet "+row.quiet_age_seconds+"s";node.append(title,detail);return node}}const publicationRows=Array.from(body.rows);
document.addEventListener("click",event=>{{const link=event.target.closest('#work-board a[href^="#page-"]');if(!link)return;search.value=link.hash.slice(6);evidenceFilter.value="";if(authorFilter)authorFilter.value="";filterRows();}});
const search=document.getElementById("page-search"), evidenceFilter=document.getElementById("evidence-filter"), authorFilter=document.getElementById("author-filter");
function filterRows(){{let visible=0;const query=search.value.trim().toLowerCase();for(const row of publicationRows){{row.hidden=!(row.dataset.page.toLowerCase().includes(query)&&(!evidenceFilter.value||row.dataset.status===evidenceFilter.value)&&(!authorFilter||!authorFilter.value||row.dataset.author===authorFilter.value));if(!row.hidden)visible++;}}text("result-count",visible+" of "+publicationRows.length+" pages");}}
search.addEventListener("input",filterRows);evidenceFilter.addEventListener("change",filterRows);authorFilter?.addEventListener("change",filterRows);filterRows();
function fresh(feed){{const age=Date.now()-Date.parse(feed.generated_at);return !feed.stale&&age>=-10000&&age<60000;}}
function render(feed){{document.querySelectorAll(".working-now-badge").forEach(n=>n.remove());if(feed.health!=="ok"||!fresh(feed)){{text("working-pages","Working now unavailable");text("working-health",feed.error||"The live feed is stale or unavailable; counts are not reported as zero.");text("working-age",feed.generated_at?"Last feed: "+feed.generated_at:"");text("working-global","");text("working-cores","");cards.replaceChildren();return}}text("working-pages",feed.active_page_count+" pages processing now");text("working-health","Live attributed Agency work only; no publication or A1–A7 claim.");text("working-global",feed.global_activity_count+" global activities");text("working-cores",feed.bounded_cores+"/26 bounded cores"+(feed.unknown_core_activities?"; "+feed.unknown_core_activities+" unknown":""));text("working-age","Feed: "+feed.generated_at);cards.replaceChildren(...feed.page_rows.concat(feed.global_rows).map(card));feed.page_rows.forEach(item=>{{const row=document.querySelector('tr[data-page="'+CSS.escape(item.page)+'"] td:nth-child(2)');if(row){{const badge=document.createElement("span");badge.className="working-now-badge";badge.textContent="Working now";row.appendChild(badge)}}}})}}async function refresh(){{try{{const response=await fetch("live-status.json",{{cache:"no-store"}});if(!response.ok)throw new Error("HTTP "+response.status);render(await response.json())}}catch(error){{render({{health:"unavailable",error:"Live feed unavailable: "+error.message}})}}}}refresh();setInterval(refresh,7000);}})();</script></body></html>"""


def add_work_board_refresh(index, manifest_hash, inventory_hash, snapshot):
    # Only accept the same release manifest and non-older queue state. HTML is
    # rendered by our same-origin feed writer using the same escaping as staging.
    source = json.dumps([manifest_hash, inventory_hash, snapshot['as_of'], snapshot['state_sha256'], snapshot['ready_sha256']])
    script = """<script>(()=>{let [manifest,inventory,asOf,state,ready]=SOURCE;
async function refreshBoard(){try{
const response=await fetch("live-status.json",{cache:"no-store"});if(!response.ok)return;
const {work_board: board}=await response.json();
if(!board||board.manifest_sha256!==manifest||board.inventory_sha256!==inventory||!(Date.parse(board.as_of)>=Date.parse(asOf))||
   (board.state_sha256===state&&board.ready_sha256===ready))return;
const replacement=new DOMParser().parseFromString(board.html,"text/html").getElementById("work-board");
const current=document.getElementById("work-board");if(!replacement||!current)return;
const open=new Set([...current.querySelectorAll("details[open] summary[id]")].map(node=>node.id));
replacement.querySelectorAll("details summary[id]").forEach(node=>{node.parentElement.open=open.has(node.id)});
current.replaceWith(replacement);[asOf,state,ready]=[board.as_of,board.state_sha256,board.ready_sha256];
}catch(error){/* The dated release snapshot remains useful. */}}refreshBoard();setInterval(refreshBoard,7000);
})();</script>"""
    return index.replace("</body>", script.replace("SOURCE", source) + "</body>", 1)


def add_lane_trackers(page):
    """Add honest, independently refreshed QC and gap-filling lane panels."""
    css = """.lane-trackers{display:grid;grid-template-columns:repeat(auto-fit,minmax(18rem,1fr));gap:1rem;margin:.9rem 0}.lane-tracker{background:#fff;border-radius:.35rem;padding:.8rem;border-left:.45rem solid}.lane-tracker.qc{border-color:#2368a2;background:#e7f2ff}.lane-tracker.gap{border-color:#2f7d32;background:#e8f7e8}.lane-tracker h3{margin:0 0 .35rem}.lane-number{font-size:1.45rem;font-weight:700}.lane-health{font-weight:700}.lane-health.bad{color:#9b1c1c}"""
    panels = """<div class="lane-trackers"><article class="lane-tracker qc"><h3>QC lane</h3><div id="qc-lane-number" class="lane-number">— / 13 cores live</div><div id="qc-lane-queue">— queued</div><div id="qc-lane-health" class="lane-health">Checking replenishment…</div></article><article class="lane-tracker gap"><h3>Authoring / gap-work lane</h3><div id="gap-lane-number" class="lane-number">— / 13 cores live</div><div id="gap-lane-queue">— queued</div><div id="gap-lane-health" class="lane-health">Checking replenishment…</div></article></div>"""
    script = """<script>(()=>{function show(prefix,lane){const number=document.getElementById(prefix+'-lane-number');const queue=document.getElementById(prefix+'-lane-queue');const health=document.getElementById(prefix+'-lane-health');if(!lane){number.textContent='unavailable';queue.textContent='queue unavailable';health.textContent='live feed unavailable';health.classList.add('bad');return}number.textContent=lane.live_cores+' / '+lane.target_cores+' cores live';queue.textContent=lane.queued_items+' queued · '+lane.live_items+' active';const ok=lane.alive&&lane.replenishing;health.textContent=ok?'alive and replenished':(lane.queued_items?'Below target — queue contains tasks':'No queued tasks in feed');health.classList.toggle('bad',!ok)}async function refreshLanes(){try{const response=await fetch('live-status.json',{cache:'no-store'});if(!response.ok)throw new Error('HTTP '+response.status);const feed=await response.json();const age=Date.now()-Date.parse(feed.generated_at);const lanes=feed.health==='ok'&&!feed.stale&&age>=-10000&&age<60000&&feed.pipeline&&feed.pipeline.lanes;show('qc',lanes&&lanes.qc);show('gap',lanes&&lanes.gap_filling)}catch(_){show('qc',null);show('gap',null)}}refreshLanes();setInterval(refreshLanes,7000)})();</script>"""
    if '<div class="working-metrics">' not in page:
        raise PublicationError("working metrics insertion point missing")
    page = page.replace("</style>", css + "</style>", 1)
    page = page.replace('<div class="working-metrics">', panels + '<div class="working-metrics">', 1)
    return page.replace("</body>", script + "</body>", 1)


def attach_lean_browse(rows) -> None:
    """Link only to regular blobs at the pinned public browsing revision."""
    listing = subprocess.run(["git", "-C", str(LEAN_REPO), "ls-tree", "-r", LEAN_BROWSE_REV, "problems"],
                             capture_output=True, text=True, check=False)
    if listing.returncode:
        raise PublicationError("could not read pinned public Lean tree")
    paths = {line.split("\t", 1)[1] for line in listing.stdout.splitlines()
             if line.startswith(("100644 blob ", "100755 blob "))}
    for row in rows:
        page = row["page"]
        if row["evidence"] == "pending":
            if f"problems/{page}/lean/Main.lean" not in paths:
                raise PublicationError(f"missing pinned Lean source for {page}")
            row["lean_browse"] = True


def read_qc_snapshot(path: Path, pages: list[str], as_of: str) -> dict | None:
    try:
        source = path.read_bytes()
    except FileNotFoundError:
        return None
    dispositions = {}
    manifest_pages = set(pages)
    for item in json.loads(source).get("qc_history", []):
        page = item.get("page")
        disposition = (item.get("qc_outcome") or {}).get("disposition")
        if page in manifest_pages and disposition in QC_LABELS:
            dispositions[page] = disposition
    return {"as_of": as_of, "source_sha256": hashlib.sha256(source).hexdigest(),
            "dispositions": dispositions}


def build(args) -> tuple[Path, dict]:
    pages = load_manifest(args.manifest)
    # A static evidence release binds the live-work source bytes but does not
    # claim those leased rows are currently active; live-status.json applies
    # the expiry gate independently on every refresh.
    live_rows, live_history = load_live_work_attribution(pages, require_unexpired=False)
    states = load_state(args.state, pages, args.artifact_root)
    log_length, log_hash = validate_log(args.log, args.staging, args.public_root)
    rows = classify(pages, states, args.artifact_root)
    census, census_receipt = load_printer_census_metadata(pages)
    census_only = census[EXPECTED_CENSUS_ONLY]
    classes = {row["page"]: (row["evidence"], row["workflow"]) for row in rows}
    for row in rows:
        row["printer_census"] = census.get(row["page"])
    if classes != {row["page"]: (row["evidence"], row["workflow"]) for row in rows}:
        raise PublicationError("printer metadata changed publication classes")
    counts = Counter(row["evidence"] for row in rows)
    created = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ")
    provisional = created + "-pending"
    temp = args.staging / provisional
    if temp.exists():
        raise PublicationError(f"staging path already exists: {temp}")
    (temp / "pages").mkdir(parents=True)
    manifest_rows = []
    for row in rows:
        if row["html"]:
            destination = temp / "pages" / f"{row['page']}.html"
            shutil.copyfile(row["html"], destination)
            digest, size, source = sha256_path(destination), destination.stat().st_size, str(row["html"])
        else:
            digest, size, source = "-", 0, "-"
        manifest_rows.append([row["page"], row["ordinal"], row["evidence"], row["workflow"], source, size, digest])
    manifest_path = temp / "release-manifest.tsv"
    with manifest_path.open("w", newline="") as stream:
        writer = csv.writer(stream, delimiter="\t", lineterminator="\n")
        writer.writerow(["page", "ordinal", "evidence", "workflow", "source", "bytes", "sha256"])
        writer.writerows(manifest_rows)
    manifest_hash = sha256_path(manifest_path)
    inventory_path = getattr(args, "author_inventory", None)
    inventory = None
    inventory_bytes = inventory_path.read_bytes() if inventory_path is not None else None
    if inventory_bytes is None:
        # Carry forward only the previous release's witnessed snapshot and only
        # if this is the same manifest. A changed corpus needs a fresh audit.
        prior = (args.public_root / "current").resolve()
        prior_inventory = prior / AUTHOR_INVENTORY_NAME
        if prior_inventory.is_file():
            prior_receipt = json.loads((prior / "release-receipt.json").read_bytes())
            if prior_receipt.get("manifest_sha256") == manifest_hash:
                prior_bytes = prior_inventory.read_bytes()
                if hashlib.sha256(prior_bytes).hexdigest() != prior_receipt.get("author_inventory_sha256"):
                    raise PublicationError("prior author inventory hash differs from its receipt")
                inventory_bytes = prior_bytes
    if inventory_bytes is not None:
        inventory = read_author_inventory(inventory_bytes, manifest_hash,
                                          {row["page"] for row in rows if row["evidence"] == "pending"})
        (temp / AUTHOR_INVENTORY_NAME).write_bytes(inventory_bytes)
    release_id = f"{created}-{manifest_hash[:16]}"
    final_stage = args.staging / release_id
    os.replace(temp, final_stage)
    attach_lean_browse(rows)
    browse = None
    browse_path = final_stage / "browse"
    prior = (args.public_root / "current").resolve()
    if getattr(args, "browse_previews", False):
        if inventory is None:
            raise PublicationError("reading copies need an author inventory for this manifest")
        browse = paperprinter_browse.build(browse_path, inventory, lean_browse_url,
                                           STORAGE_ROOT, args.preview_converter.resolve(strict=True))
    elif inventory and (prior / "browse").is_dir():
        prior_receipt = json.loads((prior / "release-receipt.json").read_bytes())
        if (prior_receipt.get("manifest_sha256") == manifest_hash
                and prior_receipt.get("author_inventory_sha256") == hashlib.sha256(inventory_bytes).hexdigest()):
            browse = prior_receipt["browse"]
            paperprinter_browse.verify(prior / "browse", browse, inventory["rows"])
            shutil.copytree(prior / "browse", browse_path)
    if (prior / "browse").is_dir() and browse is None:
        raise PublicationError("refresh reading copies with --browse-previews before replacing their release")
    for row in rows:
        if browse and row["page"] in browse:
            row["browse"] = browse[row["page"]]
    qc_snapshot = read_qc_snapshot(args.scheduler_state, pages, datetime.now(timezone.utc).isoformat(timespec="seconds"))
    work_snapshot = None
    if inventory:
        queue_path = getattr(args, "scheduler_queue", None) or args.scheduler_state.with_name("ready.jsonl")
        try:
            work_snapshot = paperprinter_workflow.snapshot(args.scheduler_state, queue_path, inventory,
                                                          {row['page']: row['evidence'] for row in rows})
        except FileNotFoundError:
            pass  # No queue snapshot is not an empty queue.
    index = add_lane_trackers(render_index(rows, release_id, counts, census_only, qc_snapshot, inventory, work_snapshot))
    if work_snapshot:
        index = add_work_board_refresh(index, manifest_hash, hashlib.sha256(inventory_bytes).hexdigest(), work_snapshot)
    (final_stage / "index.html").write_text(index)
    initial_live = {
        "schema": "paperprinter-live-status/v1", "generated_at": None,
        "last_success_at": None, "health": "unavailable",
        "error": "Live feed has not yet been refreshed for this release.", "stale": True,
        "active_page_count": None, "global_activity_count": None,
        "bounded_cores": None, "unknown_core_activities": None, "core_ceiling": CORE_CEILING,
        "utilization": None, "page_rows": None, "global_rows": None,
        "source": {"supplier_path": str(LIVE_WORK_SUPPLIER),
                   "supplier_sha256": sha256_path(LIVE_WORK_SUPPLIER),
                   "log_path": str(LIVE_WORK_LOG), "log_sha256": sha256_path(LIVE_WORK_LOG)},
    }
    (final_stage / "live-status.json").write_text(json.dumps(initial_live, indent=2, sort_keys=True) + "\n")
    receipt = {
        "release_id": release_id,
        "manifest_sha256": manifest_hash,
        "source_manifest_sha256": sha256_path(args.manifest),
        "state_sha256": sha256_path(args.state),
        "publisher_sha256": sha256_path(Path(__file__)),
        "redirect_sha256": hashlib.sha256(REDIRECT).hexdigest(),
        "index_sha256": sha256_path(final_stage / "index.html"),
        "lean_browse_revision": LEAN_BROWSE_REV,
        "scheduler_qc_snapshot": qc_snapshot,
        "log_prefix": {"length": log_length, "sha256": log_hash},
        "counts": {key: counts[key] for key in ("accepted", "legacy-completed", "preview", "pending")},
        "samples": {key: next((row["page"] for row in rows if row["evidence"] == key), None)
                    for key in ("accepted", "legacy-completed", "preview", "pending")},
        "accepted_pages": [row["page"] for row in rows if row["evidence"] == "accepted"],
        "next_pages": [row["page"] for row in rows if "next" in row["workflow"].split(",")],
        "claims": {row["page"]: [row["evidence"], row["workflow"]] for row in rows},
        "printer_census": {
            "supplier_path": census_receipt["supplier_path"],
            "supplier_sha256": census_receipt["supplier_sha256"],
            "receipt_path": CENSUS_RECEIPT.relative_to(STORAGE_ROOT).as_posix(),
            "receipt_sha256": sha256_path(CENSUS_RECEIPT),
            "rows": census_receipt["rows"],
            "zero_marker_pages": census_receipt["zero_marker_pages"],
            "nonzero_marker_pages": census_receipt["nonzero_marker_pages"],
            "intersection_pages": EXPECTED_CENSUS_INTERSECTION,
            "publication_only_pages": EXPECTED_PUBLICATION_ONLY,
            "census_only_pages": [EXPECTED_CENSUS_ONLY],
            "census_only_marker_count": census_only["marker_count"],
            "incomplete_list_path": INCOMPLETE_LIST.relative_to(STORAGE_ROOT).as_posix(),
            "incomplete_list_sha256": INCOMPLETE_LIST_SHA256,
        },
        "paperprinter_live_work": {
            "supplier_path": LIVE_WORK_SUPPLIER.relative_to(STORAGE_ROOT).as_posix(),
            "supplier_sha256": sha256_path(LIVE_WORK_SUPPLIER),
            "log_path": LIVE_WORK_LOG.relative_to(STORAGE_ROOT).as_posix(),
            "log_sha256": sha256_path(LIVE_WORK_LOG),
            "attributed_rows": len(live_rows),
            "exact_page_rows": sum(row["scope"] == "page" for row in live_rows),
            "global_rows": sum(row["scope"] == "global" for row in live_rows),
            "history_rows": len(live_history),
        },
    }
    if inventory is not None:
        receipt["author_inventory_sha256"] = sha256_path(final_stage / AUTHOR_INVENTORY_NAME)
    if browse is not None:
        receipt["browse"] = browse
        receipt["browse_renderer_sha256"] = sha256_path(Path(paperprinter_browse.__file__))
    if work_snapshot:
        receipt["work_board"] = {key: work_snapshot[key] for key in
                                 ("as_of", "inventory_as_of", "state_sha256", "ready_sha256")}
    (final_stage / "release-receipt.json").write_text(json.dumps(receipt, indent=2, sort_keys=True) + "\n")
    verify_release(final_stage, rows, receipt)
    return final_stage, receipt


def verify_release(release: Path, rows, receipt: dict) -> None:
    manifest = release / "release-manifest.tsv"
    if sha256_path(manifest) != receipt["manifest_sha256"]:
        raise PublicationError("release manifest hash changed")
    with manifest.open(newline="") as stream:
        records = list(csv.DictReader(stream, delimiter="\t"))
    if len(records) != EXPECTED_PAGES:
        raise PublicationError("release manifest is not exhaustive")
    if "author_inventory_sha256" in receipt:
        inventory_path = release / AUTHOR_INVENTORY_NAME
        if sha256_path(inventory_path) != receipt["author_inventory_sha256"]:
            raise PublicationError("staged author inventory hash changed")
        read_author_inventory(inventory_path.read_bytes(), receipt["manifest_sha256"],
                              {row["page"] for row in records if row["evidence"] == "pending"})
    if "browse" in receipt:
        paperprinter_browse.verify(release / "browse", receipt["browse"],
                                   {row["page"] for row in records if row["evidence"] == "pending"})
    for record in records:
        if record["sha256"] != "-":
            page = release / "pages" / f"{record['page']}.html"
            if not page.is_file() or sha256_path(page) != record["sha256"]:
                raise PublicationError(f"copied page mismatch: {record['page']}")
    index = (release / "index.html").read_text()
    if "paperprinter_live_work" in receipt:
        live_status = release / "live-status.json"
        if not live_status.is_file():
            raise PublicationError("release omits live-status.json")
        initial_live = json.loads(live_status.read_text())
        if initial_live.get("health") != "unavailable" or initial_live.get("active_page_count") is not None:
            raise PublicationError("initial live feed fabricates a zero/live count")
        required_live_html = ["id=\"working-now\"", "live-status.json", "cache:\"no-store\"",
                              "setInterval(refresh,7000)", "aria-live=\"polite\""]
        if any(token not in index for token in required_live_html):
            raise PublicationError("index omits live dashboard polling/accessibility contract")
    expected_lean = Counter(lean_browse_url(row["page"]) for row in rows if row["evidence"] == "pending")
    actual_lean = Counter()
    for href in re.findall(r'href="([^"]+)"', index):
        if href.startswith("#"):
            if not re.search(r'\bid="' + re.escape(href[1:]) + '"', index):
                raise PublicationError(f"index anchor is missing: {href}")
            continue
        if receipt.get("lean_browse_revision") == LEAN_BROWSE_REV and href in expected_lean:
            actual_lean[href] += 1
            continue
        if href.startswith(("/", "http:", "https:")) or ".." in Path(href).parts:
            raise PublicationError(f"index link escapes release: {href}")
        if not (release / href).is_file():
            raise PublicationError(f"index link is missing: {href}")
    if "lean_browse_revision" in receipt and (
            receipt["lean_browse_revision"] != LEAN_BROWSE_REV or actual_lean != expected_lean):
        raise PublicationError("index Lean links do not match pages without canonical proof HTML")
    if "index_sha256" in receipt and sha256_path(release / "index.html") != receipt["index_sha256"]:
        raise PublicationError("staged index hash changed")
    for row in rows:
        if row["html"] and f'pages/{row["page"]}.html' not in index:
            raise PublicationError(f"index omits page link {row['page']}")
    expected_counts = Counter(row["evidence"] for row in rows)
    expected_counts = {key: expected_counts[key] for key in ("accepted", "legacy-completed", "preview", "pending")}
    expected_claims = {row["page"]: [row["evidence"], row["workflow"]] for row in rows}
    if receipt["counts"] != expected_counts or receipt["claims"] != expected_claims:
        raise PublicationError("release receipt claims/counts differ from classified rows")
    census_rows = [row for row in rows if row.get("printer_census") is not None]
    census_receipt = receipt.get("printer_census", {})
    census_only_marker_count = census_receipt.get("census_only_marker_count")
    if type(census_only_marker_count) is not int or census_only_marker_count < 0:
        raise PublicationError("release receipt census-only marker count differs")
    expected_census = {
        "rows": len(census_rows) + 1,
        "zero_marker_pages": (sum(row["printer_census"]["marker_count"] == 0 for row in census_rows)
                              + (census_only_marker_count == 0)),
        "nonzero_marker_pages": (sum(row["printer_census"]["marker_count"] != 0 for row in census_rows)
                                 + (census_only_marker_count != 0)),
        "intersection_pages": len(census_rows),
        "publication_only_pages": len(rows) - len(census_rows),
    }
    if {key: census_receipt.get(key) for key in expected_census} != expected_census:
        raise PublicationError("release receipt printer-census counts differ from joined rows")
    expected_paths = {
        "supplier_path": "paperprinter-aligned/campaign/publication/printer-census-metadata.tsv",
        "receipt_path": "paperprinter-aligned/campaign/publication/printer-census-metadata-receipt.json",
    }
    if any(census_receipt.get(key) != value for key, value in expected_paths.items()):
        raise PublicationError("release receipt printer-census paths differ")
    if any(not re.fullmatch(r"[0-9a-f]{64}", census_receipt.get(key, ""))
           for key in ("supplier_sha256", "receipt_sha256")):
        raise PublicationError("release receipt printer-census hashes are invalid")
    if (census_receipt.get("census_only_pages") != [EXPECTED_CENSUS_ONLY]
            or census_receipt.get("incomplete_list_path")
            != "paperprinter-aligned/full-run-ea428664a/incomplete-19-from-apm-lean-README.txt"
            or census_receipt.get("incomplete_list_sha256") != INCOMPLETE_LIST_SHA256):
        raise PublicationError("release receipt census-only authority differs")
    census_only_marker_text = ("zero markers" if census_only_marker_count == 0 else
                               "1 marker" if census_only_marker_count == 1
                               else f"{census_only_marker_count} markers")
    census_only_text = (f"<strong>{EXPECTED_CENSUS_ONLY}</strong>: {census_only_marker_text} at census 7; "
                        "outside the 449-page publication manifest (listed incomplete); "
                        "no Alignment evidence class.")
    if census_only_text not in index:
        raise PublicationError("index omits or changes census-only entry")
    verify_index_claims(index, receipt)


def parse_index_claims(text: str) -> tuple[dict[str, int], dict[str, tuple[str, str]]]:
    counts = {}
    for key, label in EVIDENCE_LABELS.items():
        match = re.search(rf"<li>{re.escape(label)}: <strong>(\d+)</strong></li>", text)
        if not match:
            raise PublicationError(f"index omits labelled count: {label}")
        counts[key] = int(match.group(1))
    rows = {}
    pattern = re.compile(
        r'<tr data-status="([^"]+)"[^>]*><td>\d+</td><td>(?:<a [^>]+>)?([^<]+)(?:</a>)?</td>'
        r'<td>[^<]*</td><td>([^<]*)</td>'
    )
    for status, page, workflow in pattern.findall(text):
        page = html.unescape(page)
        if page in rows:
            raise PublicationError(f"index contains duplicate page row: {page}")
        rows[page] = (status, html.unescape(workflow))
    return counts, rows


def verify_index_claims(text: str, receipt: dict) -> None:
    counts, rows = parse_index_claims(text)
    if counts != receipt["counts"]:
        raise PublicationError(f"index counts differ: {counts} != {receipt['counts']}")
    claims = {page: tuple(claim) for page, claim in receipt["claims"].items()}
    if len(claims) != EXPECTED_PAGES:
        raise PublicationError(f"receipt has {len(claims)} page claims, expected {EXPECTED_PAGES}")
    if rows.keys() != claims.keys():
        missing = sorted(claims.keys() - rows.keys())
        extra = sorted(rows.keys() - claims.keys())
        raise PublicationError(f"index page partition differs; missing={missing} extra={extra}")
    for page, claim in claims.items():
        if rows[page] != claim:
            raise PublicationError(f"index claim differs for {page}: {rows[page]} != {claim}")


def append_log(path: Path, receipt: dict, result: str) -> None:
    if not path.exists():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(LOG_HEADER)
    with path.open("a") as stream:
        stream.write(f"{datetime.now(timezone.utc).isoformat()}\t{receipt['release_id']}\t-\t-\t{result}\n")


def publish(args, stage: Path, receipt: dict) -> None:
    root = args.public_root
    releases = root / "releases"
    archive = args.archive
    releases.mkdir(parents=True, exist_ok=True)
    archive.mkdir(parents=True, exist_ok=True)
    old_current = os.readlink(root / "current") if (root / "current").is_symlink() else None
    destination = releases / receipt["release_id"]
    if destination.exists():
        raise PublicationError("release destination already exists")
    os.replace(stage, destination)
    archive_run = archive / receipt["release_id"]
    archive_run.mkdir()
    for child in list(root.iterdir()):
        if child.name not in {"releases", "current"}:
            if child.name == "index.html" and child.is_file() and child.read_bytes() == REDIRECT:
                continue
            else:
                os.replace(child, archive_run / child.name)
    redirect_tmp = root / ".index.html.next"
    redirect_tmp.write_bytes(REDIRECT)
    os.replace(redirect_tmp, root / "index.html")
    current_tmp = root / ".current.next"
    current_tmp.symlink_to(Path("releases") / receipt["release_id"])
    os.replace(current_tmp, root / "current")
    try:
        verify_public_tree(root, receipt)
        verify_http(args.public_url, receipt)
    except Exception:
        if old_current is None:
            (root / "current").unlink(missing_ok=True)
        else:
            rollback = root / ".current.rollback"
            rollback.symlink_to(old_current)
            os.replace(rollback, root / "current")
        append_log(args.log, receipt, "FAIL")
        raise
    append_log(args.log, receipt, "PASS")


def verify_public_tree(root: Path, receipt: dict) -> None:
    if {entry.name for entry in root.iterdir()} != {"index.html", "current", "releases"}:
        raise PublicationError("public root has unexpected entries")
    current = root / "current"
    if not current.is_symlink():
        raise PublicationError("current is not a symlink")
    target = (root / os.readlink(current)).resolve()
    releases = (root / "releases").resolve()
    if releases not in target.parents:
        raise PublicationError("current points outside releases")
    if sha256_path(root / "index.html") != receipt["redirect_sha256"]:
        raise PublicationError("public redirect hash mismatch")
    if receipt["release_id"] not in (target / "index.html").read_text():
        raise PublicationError("public release index does not name release")


def fetch(url: str) -> bytes:
    with urllib.request.urlopen(url, timeout=20) as response:
        if response.status != 200:
            raise PublicationError(f"HTTP {response.status} for {url}")
        return response.read()


def verify_http(public_url: str, receipt: dict) -> None:
    root = fetch(public_url)
    if hashlib.sha256(root).hexdigest() != receipt["redirect_sha256"]:
        raise PublicationError("public URL does not serve the fixed redirect")
    index = fetch(urljoin(public_url, "current/"))
    if "index_sha256" in receipt and hashlib.sha256(index).hexdigest() != receipt["index_sha256"]:
        raise PublicationError("public index hash differs from staged index")
    text = index.decode()
    if receipt["release_id"] not in text:
        raise PublicationError("current HTTP index does not name release")
    verify_index_claims(text, receipt)
    if "author_inventory_sha256" in receipt:
        data = fetch(urljoin(public_url, "current/" + AUTHOR_INVENTORY_NAME))
        if hashlib.sha256(data).hexdigest() != receipt["author_inventory_sha256"]:
            raise PublicationError("public author inventory hash differs from staged inventory")
    for kind in ("draft", "printer"):
        sample = next((page for page, meta in receipt.get("browse", {}).items() if meta["kind"] == kind), None)
        if sample:
            data = fetch(urljoin(public_url, f"current/browse/{sample}.html"))
            if hashlib.sha256(data).hexdigest() != receipt["browse"][sample]["html_sha256"]:
                raise PublicationError(f"public reading copy differs from staged bytes: {sample}")
    for key in ("accepted", "legacy-completed", "preview"):
        sample = receipt["samples"][key]
        if sample and not fetch(urljoin(public_url, f"current/pages/{sample}.html")):
            raise PublicationError(f"empty HTTP sample for {key}")


def options(argv=None):
    parser = argparse.ArgumentParser()
    base = Path("/home/joe/storage/paperprinter-aligned/full-run-ea428664a")
    parser.add_argument("--artifact-root", type=Path, default=base)
    parser.add_argument("--manifest", type=Path, default=base / "completed-449.txt")
    parser.add_argument("--state", type=Path, default=Path("/home/joe/code/futon3c/holes/excursions/paperprinter-alignment-state.tsv"))
    parser.add_argument("--staging", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/release-staging"))
    parser.add_argument("--archive", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/public-archive-pre-v1"))
    parser.add_argument("--log", type=Path, default=Path("/home/joe/storage/paperprinter-aligned/publication-log.tsv"))
    parser.add_argument("--public-root", type=Path, default=Path("/var/www/zone.hyperreal.enterprises/wip/paperprinter-aligned"))
    parser.add_argument("--public-url", default="https://zone.hyperreal.enterprises/wip/paperprinter-aligned/")
    parser.add_argument("--scheduler-state", type=Path, default=STORAGE_ROOT /
                        "paperprinter-aligned/campaign/scheduler/state.json")
    parser.add_argument("--scheduler-queue", type=Path, help="ready.jsonl (default: beside scheduler state)")
    parser.add_argument("--author-inventory", type=Path, help="hash-bound author inventory for this release manifest")
    parser.add_argument("--browse-previews", action="store_true", help="build isolated draft and printer reading copies")
    parser.add_argument("--preview-converter", type=Path, default=Path.home() / ".local/bin/latexml_oxide")
    parser.add_argument("--publish", action="store_true")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    args = options(argv)
    try:
        stage, receipt = build(args)
        if args.publish:
            publish(args, stage, receipt)
            print(f"PUBLISHED {receipt['release_id']} counts={receipt['counts']}")
        else:
            print(f"BUILT {stage} counts={receipt['counts']}")
        return 0
    except (OSError, ValueError, PublicationError) as error:
        print(f"PUBLICATION FAILED: {error}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
