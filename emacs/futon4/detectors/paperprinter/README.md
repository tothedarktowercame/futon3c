This directory contains detectors for the paperprinter pilot.

Detectors implemented as simple Python scripts that read JSONL fixtures
at ~/storage/paperprinter-aligned/scholia-3pages.jsonl and emit a one-line
report to stdout with format: <detector-id>\t<pass|fail>\t<details>

Stubs:
- c1_detector.py    # presence/format checks for red-note fields
- c4a_detector.py   # heuristic for C4(a)
- c5_detector.py    # heuristic for C5
- c6a_detector.py   # heuristic for C6(a)

Tests are under tests/detectors using pytest; they run against the JSONL
fixtures path provided by the environment variable PP_FIXTURES or the
default path in the work plan.