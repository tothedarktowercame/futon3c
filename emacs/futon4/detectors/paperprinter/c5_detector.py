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
    note=obj.get('note','').lower() if isinstance(obj.get('note'),str) else ''
    if any(k in note for k in ('but','however','on the other hand','contradict','contradiction','instead','rather than')):
        count+=1
        if len(samples)<5:
            samples.append({'i':i,'page':obj.get('page'),'note_preview':note[:200]})
outpath = write_summary(Path.home()/"storage/paperprinter-aligned/detector-results", 'c5', {'count':count}, samples, fixture_path)
print(f"c5\tpass\t{count}c5_candidates_found\tsummary:{outpath}")
