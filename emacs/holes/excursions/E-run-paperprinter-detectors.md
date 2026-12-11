Title: E-run-paperprinter-detectors

Requisition: E-run-paperprinter-detectors — run cheap PaperPrinter detectors over scholia-3pages.jsonl

Summary:
Please run the cheap PaperPrinter detectors suite against ~/storage/paperprinter-aligned/scholia-3pages.jsonl and produce a JSON report of detected red-note matches.

Details:
- Detectors to run: C1 (name-collision), C4a (last-printed-proposition vs goal_tex), C5 (over-printing/repeated-formula), C6a (rendered-name vs witness E usage).
- Input fixture: ~/storage/paperprinter-aligned/scholia-3pages.jsonl
- Output: write JSON results to /tmp/paperprinter-detectors-<agent-id>.json and stdout a one-line summary: counts per class and path to JSON.
- If any detector cannot run because of missing code or data, report which detector and why.

Return format: JSON with keys {"detector":"C1","matches":[...],"errors":[...]}, one object per detector, and an overall summary.

Auth: use your Kimi identity. If you need a fuller spec for detectors, ask for it in a follow-up bell.

Notes:
- Respect the repository layout under /home/joe/code and the storage area under ~/storage.
- Write any temporary files under /tmp and the definitive JSON to /tmp/paperprinter-detectors-<agent-id>.json.
