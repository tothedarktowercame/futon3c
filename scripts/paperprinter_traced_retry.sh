#!/bin/bash
set -euo pipefail

base=/home/joe/storage/paperprinter-corpus/runs/R5-2c375a1-alignment-unblock
retry=/home/joe/storage/paperprinter-corpus/runs/R5-2c375a1-alignment-traced-retry
list=/tmp/paperprinter-r5-traced-retry.txt

while [ ! -f "$base/DONE" ]; do sleep 30; done
awk -F '\t' '$8 != "ok" {print $2}' "$base/results.tsv" > "$list"
[ -s "$list" ] || exit 0
[ ! -e "$retry" ] || { echo "refuse: $retry exists" >&2; exit 2; }

cd /home/joe/storage/paperprinter-corpus
PAPERPRINTER_TRACE=1 PROOF_TIMEOUT=1200 TIMEOUT=3600 HEAVY_PRIO=10 \
  bash corpus-run5.sh /home/joe/worktrees/mfuton-share/claude-6-r5 \
  R5-2c375a1-alignment-traced-retry 2 "$list"
