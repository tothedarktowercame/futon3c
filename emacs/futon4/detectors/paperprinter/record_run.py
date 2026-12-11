#!/usr/bin/env python3
import sys, json, time
from pathlib import Path

def record(detector, summary_path):
    log=Path.home()/"storage/paperprinter-aligned/observations.log"
    ts=time.time()
    entry={'timestamp':ts,'detector':detector,'summary':str(summary_path)}
    log.parent.mkdir(parents=True,exist_ok=True)
    with log.open('a') as f:
        f.write(json.dumps(entry)+'\n')
    return log

if __name__=='__main__':
    if len(sys.argv)<3:
        print('usage: record_run.py <detector> <summary_path>')
        sys.exit(2)
    record(sys.argv[1], sys.argv[2])
    print('recorded')
