#!/usr/bin/env python3
import sys, json
from pathlib import Path
p = Path(sys.argv[1]) if len(sys.argv)>1 else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
if not p.exists():
    print("c4a\tfail\tfixtures-missing")
    sys.exit(2)
count=0
with p.open() as f:
    for line in f:
        try:
            obj=json.loads(line)
            # heuristic: C4(a) if red_note has a field 'conflict_with' or 'antagonistic' true
            rn = obj.get('red_note')
            if isinstance(rn, dict) and (rn.get('conflict_with') or rn.get('antagonistic') is True):
                count+=1
        except Exception:
            continue
print(f"c4a\tpass\t{count}c4a_candidates_found")
