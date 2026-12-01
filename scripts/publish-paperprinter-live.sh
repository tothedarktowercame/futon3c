#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
python3 scripts/paperprinter_reconstruction_intake.py
python3 scripts/paperprinter_live_page.py
