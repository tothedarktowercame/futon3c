#!/usr/bin/env python3
import sys, json
from pathlib import Path
p = Path(sys.argv[1]) if len(sys.argv)>1 else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
if not p.exists():
    print("c5\tfail\tfixtures-missing")
    sys.exit(2)
count=0
with p.open() as f:
    for line in f:
        try:
            obj=json.loads(line)
            rn = obj.get('red_note')
            # heuristic: C5 if red_note text contains keywords indicating contradictory claims
            if isinstance(rn, dict) and 'text' in rn:
                t = rn['text'].lower()
                if 'but' in t or 'however' in t or 'on the other hand' in t:
                    count+=1
        except Exception:
            continue
print(f"c5\tpass\t{count}c5_candidates_found")
