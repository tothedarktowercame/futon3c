import subprocess
import json
from pathlib import Path

def run_detector(cmd):
    p = subprocess.run(cmd, shell=True, capture_output=True, text=True)
    print(p.stdout)
    assert p.returncode==0

def test_c1_runs():
    run_detector('python3 ../c1_detector.py ~/storage/paperprinter-aligned/scholia-3pages.jsonl')

def test_c4a_runs():
    run_detector('python3 ../c4a_detector.py ~/storage/paperprinter-aligned/scholia-3pages.jsonl')

def test_c5_runs():
    run_detector('python3 ../c5_detector.py ~/storage/paperprinter-aligned/scholia-3pages.jsonl')

def test_c6a_runs():
    run_detector('python3 ../c6a_detector.py ~/storage/paperprinter-aligned/scholia-3pages.jsonl')

def test_summaries_exist():
    p=Path.home()/"storage/paperprinter-aligned/detector-results"
    assert p.exists()
    files=list(p.glob('*.json'))
    assert len(files)>0
