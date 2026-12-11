#!/usr/bin/env python3
import json, sys
from pathlib import Path

def validate(path=None):
    p = Path(path) if path else Path.home()/"storage/paperprinter-aligned/scholia-3pages.jsonl"
    if not p.exists():
        print("missing-fixtures", p)
        return 2
    required = ['page','cls','note']
    problems=0
    total=0
    with p.open() as f:
        for i,line in enumerate(f):
            total+=1
            try:
                obj=json.loads(line)
            except Exception:
                print(i, 'bad-json')
                problems+=1
                continue
            for k in required:
                if k not in obj:
                    print(i, 'missing', k)
                    problems+=1
    print('checked', total, 'problems', problems)
    return 0 if problems==0 else 1

if __name__=='__main__':
    sys.exit(validate(sys.argv[1] if len(sys.argv)>1 else None))
