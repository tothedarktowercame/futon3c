#!/usr/bin/env python3
import json, sys, hashlib
from pathlib import Path
from datetime import datetime

def load_fixtures(path=None):
    p = Path(path).expanduser() if path else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
    if not p.exists():
        raise FileNotFoundError(str(p))
    items=[]
    with p.open() as f:
        for line in f:
            try:
                obj=json.loads(line)
                items.append(obj)
            except Exception:
                continue
    return items, p

def fixture_hash(p:Path):
    h=hashlib.sha1()
    with p.open('rb') as f:
        while True:
            b=f.read(8192)
            if not b: break
            h.update(b)
    return h.hexdigest()

def write_summary(outdir, name, counts, samples, fixture_path):
    outdir=Path(outdir)
    outdir.mkdir(parents=True, exist_ok=True)
    ts=datetime.utcnow().strftime('%Y%m%d-%H%M%S')
    summary={'detector': name, 'counts': counts, 'samples': samples, 'fixture': str(fixture_path), 'fixture_hash': fixture_hash(Path(fixture_path)), 'timestamp': ts}
    outpath=outdir/f"{ts}-{name}.json"
    outpath.write_text(json.dumps(summary, indent=2))
    return outpath
