#!/usr/bin/env python3
import sys, json
from pathlib import Path
p = Path(sys.argv[1]).expanduser() if len(sys.argv)>1 else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
from detector_common import load_fixtures, write_summary
items, fixture_path = load_fixtures(str(p))
from pathlib import Path
fixture_path = Path(fixture_path).expanduser()
count=0
samples=[]
for i,obj in enumerate(items):
    note=obj.get('note','') if isinstance(obj.get('note'),str) else ''
    note_l=note.lower()
    # heuristic: C6(a) if note indicates missing source or lacks evidence-phrasing
    if 'source' in obj and not obj.get('source'):
        count+=1
        if len(samples)<5:
            samples.append({'i':i,'page':obj.get('page'),'note_preview':note_l[:200]})
    elif any(pat in note_l for pat in ('no source','unknown','unsourced','no reference','no evidence')):
        count+=1
        if len(samples)<5:
            samples.append({'i':i,'page':obj.get('page'),'note_preview':note_l[:200]})
outpath = write_summary(Path.home()/"storage/paperprinter-aligned/detector-results", 'c6a', {'count':count}, samples, fixture_path)
print(f"c6a\tpass\t{count}c6a_candidates_found\tsummary:{outpath}")
