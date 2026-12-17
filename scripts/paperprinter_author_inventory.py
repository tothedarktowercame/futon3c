#!/usr/bin/env python3
"""Inventory retained author evidence without checking out, executing or publishing it."""
import argparse
from collections import defaultdict
import csv
from datetime import datetime, timezone
import hashlib
import json
from pathlib import Path
import re
import subprocess

from paperprinter_scheduler import records_path

ROOT = 'paperprinter-aligned/full-run-ea428664a'
UNITS = 'paperprinter-aligned/campaign/units'
SINCE = '2026-12-15T00:00:00Z'
SCHEMA = 'paperprinter-author-inventory/v1'
LABELS = {
    'packet': 'Rendered packet candidate',
    'partial': 'Partial authoring located',
    'blocked': 'Blocker receipt located',
    'checkpoint': 'Other checkpoint located',
    'missing-input': 'Approved records not found',
    'unlocated': 'No retained evidence located',
}
READY = re.compile(r'^\s*(?:[-*] )?(?:status|disposition)\s*:\s*[`* ]*PAGE PACKET READY FOR INDEPENDENT REVIEW\b', re.I | re.M)
BLOCKED = re.compile(r'^\s*(?:[-*] )?(?:status|disposition)\s*:\s*[`* ]*(?:(?:WIP REPAIR / )?EXACT [^\n]*?BLOCKER|TYPED BLOCKER|BLOCKED\b|DEADLINE MISS)', re.I | re.M)
PAGE_PREFIX = re.compile(r'^([a-z][a-zA-Z0-9]{5})(?=[-_.]|$)')


def sha(data):
    return hashlib.sha256(data).hexdigest()


def git(repo, *args):
    return subprocess.check_output(['git', '-C', str(repo), *args])


class Blobs:
    def __init__(self, process):
        self.process = process

    def get(self, commit, path):
        proc = self.process
        proc.stdin.write(f'{commit}:{path}\n'.encode())
        proc.stdin.flush()
        fields = proc.stdout.readline().split()
        if not fields:
            raise ValueError('git cat-file stopped')
        if fields[-1] == b'missing':
            return None
        if len(fields) != 3:
            raise ValueError(f'unexpected git cat-file response: {fields!r}')
        value = proc.stdout.read(int(fields[2]))
        if proc.stdout.read(1) != b'\n':
            raise ValueError('truncated git object')
        return value if fields[1] == b'blob' else None


def candidates_from_history(history, pages):
    for block in history.split('\x1e')[1:]:
        head, *paths = block.strip().splitlines()
        commit, date = head.split('\t')
        grouped = defaultdict(set)
        for path in paths:
            name = Path(path).name
            match = PAGE_PREFIX.match(name)
            if match and match[1] in pages:
                grouped[match[1]].add(path)
        for page, paths in grouped.items():
            yield (date, commit, page, sorted(paths))


def scan(history, pages, blobs):
    findings = {page: {} for page in pages}
    def keep(page, kind, item):
        findings[page].setdefault(kind, item)

    for date, commit, page, paths in sorted(candidates_from_history(history, pages),
                                             key=lambda item: (datetime.fromisoformat(item[0]), item[1]),
                                             reverse=True):
        evidence = findings[page]
        # A same-commit author readiness receipt and matching full-page HTML
        # identify a candidate, not independently established coverage or QC.
        html_paths = [f'{ROOT}/{folder}/{page}.html' for folder in ('html', 'source')]
        html_hashes = {}
        for path in paths:
            if path.lower().endswith('.html'):
                if path in html_paths:
                    keep(page, 'checkpoint', {'commit': commit, 'path': path, 'at': date})
                elif re.search(r'authored|fragment|prefix|batch', Path(path).name, re.I):
                    keep(page, 'partial', {'commit': commit, 'path': path, 'at': date})
            if not path.lower().endswith('.md'):
                continue
            raw = blobs.get(commit, path)
            if not raw:
                continue
            text = raw.decode(errors='replace')
            ref = {'commit': commit, 'path': path, 'at': date}
            keep(page, 'checkpoint', ref)
            if 'blocked' not in evidence and (BLOCKED.search(text) or
                    re.search(r'^#.*\b(?:blocker|deadline receipt)\b', text[:500], re.I | re.M)):
                keep(page, 'blocked', ref)
            if (re.search(r'^\s*(?:[-*] )?(?:status|disposition):\s*[*` ]*WIP FRAGMENT\b', text, re.I | re.M)
                    or re.search(r'^Disposition:\s*DEADLINE MISS[^\n]*declaration-complete[^\n]*prefix', text, re.I | re.M)):
                keep(page, 'partial', ref)
            if 'packet' in evidence or not READY.search(text):
                continue
            for html_path in html_paths:
                if html_path not in html_hashes:
                    data = blobs.get(commit, html_path)
                    html_hashes[html_path] = sha(data) if data and re.search(br'<html[\s>]', data[:4096], re.I) else None
                digest = html_hashes[html_path]
                if digest and re.search(r'\b' + digest + r'\b', text):
                    keep(page, 'packet', {**ref, 'html_path': html_path, 'html_sha256': digest})
                    break
    return findings


def inventory(repo, manifest, scheduler):
    original = manifest.read_bytes()
    pages = {row['page'] for row in csv.DictReader(original.decode().splitlines(), delimiter='\t')
             if row['evidence'] == 'pending'}
    if not pages:
        raise ValueError('manifest has no pending rows')
    state_bytes = scheduler.read_bytes()
    state = json.loads(state_bytes)
    tasks = defaultdict(list)
    for task in state['tasks'].values():
        tasks[task['page']].append(task)
    history = git(repo, 'log', '--all', '--no-merges', f'--since-as-filter={SINCE}',
                  '--format=%x1e%H%x09%cI', '--name-only', '--diff-filter=AM', '--', ROOT, UNITS)
    with subprocess.Popen(['git', '-C', str(repo), 'cat-file', '--batch'],
                          stdin=subprocess.PIPE, stdout=subprocess.PIPE) as proc:
        findings = scan(history.decode(), pages, Blobs(proc))
        proc.stdin.close()
        if proc.wait() != 0:
            raise ValueError('git cat-file failed')
    rows = {}
    for page in sorted(pages):
        evidence = findings[page]
        records = records_path(page)
        category = next((key for key in ('packet', 'partial', 'blocked', 'checkpoint') if key in evidence),
                        'unlocated' if records else 'missing-input')
        rows[page] = {'category': category, 'evidence': evidence,
                      'approved_records_run': records.parent.parent.name if records else None,
                      'author_dispatches': sum(t.get('kind') == 'author' for t in tasks[page])}
    return {'schema': SCHEMA, 'as_of': datetime.now(timezone.utc).isoformat(timespec='seconds'),
            'git_since': SINCE, 'manifest_sha256': sha(original), 'scheduler_sha256': sha(state_bytes),
            'scheduler_as_of': state.get('updated_at'), 'rows': rows}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--storage', type=Path, default=Path.home() / 'storage')
    parser.add_argument('--manifest', type=Path, required=True)
    parser.add_argument('--scheduler', type=Path, required=True)
    args = parser.parse_args()
    print(json.dumps(inventory(args.storage, args.manifest, args.scheduler), sort_keys=True, indent=2))


if __name__ == '__main__':
    main()
