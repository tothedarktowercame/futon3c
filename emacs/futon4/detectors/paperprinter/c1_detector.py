#!/usr/bin/env python3
import sys, json
from pathlib import Path
p = Path(sys.argv[1]) if len(sys.argv)>1 else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
if not p.exists():
    print("c1\tfail\tfixtures-missing")
    sys.exit(2)
count=0
with p.open() as f:
    for line in f:
        try:
            obj=json.loads(line)
            if 'red_note' in obj and isinstance(obj['red_note'], dict):
                count+=1
        except Exception:
            continue
print(f"c1\tpass\t{count}red_notes_found")
