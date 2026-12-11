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
    cls=obj.get('cls')
    # heuristic: C4(a) if cls is 'defect' and note contains antagonistic keywords
    if cls=='defect' and any(k in note for k in ('conflict','antagon','contradict','but','however','on the other hand')):
        count+=1
        if len(samples)<5:
            samples.append({'i':i,'page':obj.get('page'),'note_preview':note[:200]})
outpath = write_summary(Path.home()/"storage/paperprinter-aligned/detector-results", 'c4a', {'count':count}, samples, fixture_path)
print(f"c4a\tpass\t{count}c4a_candidates_found\tsummary:{outpath}")
