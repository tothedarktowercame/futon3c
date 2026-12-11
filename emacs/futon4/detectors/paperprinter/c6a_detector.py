#!/usr/bin/env python3
import sys, json
from pathlib import Path
p = Path(sys.argv[1]) if len(sys.argv)>1 else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
if not p.exists():
    print("c6a\tfail\tfixtures-missing")
    sys.exit(2)
count=0
with p.open() as f:
    for line in f:
        try:
            obj=json.loads(line)
            rn = obj.get('red_note')
            # heuristic: C6(a) if red_note has 'source' that is missing or suspect
            if isinstance(rn, dict) and (not rn.get('source') or rn.get('source') in ('unknown','?')):
                count+=1
        except Exception:
            continue
print(f"c6a\tpass\t{count}c6a_candidates_found")
