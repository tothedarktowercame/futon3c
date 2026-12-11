#!/usr/bin/env python3
import sys, json
from pathlib import Path
p = Path(sys.argv[1]).expanduser() if len(sys.argv)>1 else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
from detector_common import load_fixtures, write_summary
items, fixture_path = load_fixtures(str(p))
from pathlib import Path
fixture_path = Path(fixture_path).expanduser()

if not p.exists():
    print("c1\tfail\tfixtures-missing")
    sys.exit(2)
count=0
samples=[]
for i,obj in enumerate(items):
    note=obj.get('note')
    cls=obj.get('cls')
    if note and isinstance(note,str) and cls:
        count+=1
        if len(samples)<5:
            samples.append({'i':i,'page':obj.get('page'),'cls':cls,'note_preview':note[:200]})

outpath = write_summary(Path.home()/"storage/paperprinter-aligned/detector-results", 'c1', {'count':count}, samples, fixture_path)
print(f"c1\tpass\t{count}notes_found\tsummary:{outpath}")
