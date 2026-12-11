import subprocess
import json
from pathlib import Path

def run_detector(cmd_list):
    p = subprocess.run(cmd_list, capture_output=True, text=True)
    print(p.stdout)
    print(p.stderr)
    assert p.returncode==0

from pathlib import Path
ROOT = Path(__file__).resolve().parent
FIX='~/storage/paperprinter-aligned/scholia-3pages.jsonl'

def test_c1_runs():
    run_detector(['python3', str(ROOT/'../c1_detector.py'), FIX])

def test_c4a_runs():
    run_detector(['python3', str(ROOT/'../c4a_detector.py'), FIX])

def test_c5_runs():
    run_detector(['python3', str(ROOT/'../c5_detector.py'), FIX])

def test_c6a_runs():
    run_detector(['python3', str(ROOT/'../c6a_detector.py'), FIX])

def test_summaries_exist():
    p=Path.home()/"storage/paperprinter-aligned/detector-results"
    assert p.exists()
    files=list(p.glob('*.json'))
    assert len(files)>0
