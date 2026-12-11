#!/usr/bin/env python3
import time, subprocess, os
from pathlib import Path

FIX='~/storage/paperprinter-aligned/scholia-3pages.jsonl'
FIX=Path(FIX).expanduser()
STOPFILE=Path('/tmp/stop-paperprinter-daemon')
SLEEP=60

def run_det(name, script):
    try:
        p=subprocess.run(['python3', script, str(FIX)], capture_output=True, text=True)
        out=p.stdout.strip()
        err=p.stderr.strip()
        # record run using record_run.py
        subprocess.run(['python3', str(Path(__file__).parent/'record_run.py'), name, out.split('summary:')[-1] if 'summary:' in out else ''])
        return out, err, p.returncode
    except Exception as e:
        return '', str(e), 3

if __name__=='__main__':
    scripts=['c1_detector.py','c4a_detector.py','c5_detector.py','c6a_detector.py']
    scripts=[str(Path(__file__).parent/s) for s in scripts]
    while True:
        if STOPFILE.exists():
            print('stop file present; exiting')
            break
        for s in scripts:
            out,err,rc=run_det(Path(s).name.replace('.py',''), s)
            print('ran',s,rc)
        time.sleep(SLEEP)
