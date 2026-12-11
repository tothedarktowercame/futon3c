#!/usr/bin/env bash
# Build a standalone fictional walkthrough, not a snapshot of the private hub.
set -euo pipefail
if [[ $# != 1 ]]; then
  echo "Usage: $0 NEW_OUTPUT_DIRECTORY" >&2
  exit 2
fi
script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
source_dir="$script_dir/../resources/arxana/together"
mkdir -- "$1"
install -m 0644 -- "$source_dir/review-story/"{index.html,story.css,story.js,reading.mjs,reading-ui.js} "$1/"
install -m 0644 -- "$source_dir/web/"{binding.js,together.js,notes.js,style.css} "$1/"
python3 "$script_dir/build-arxana-review-reading.py" "$1"
