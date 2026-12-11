#!/usr/bin/env bash
# Build a standalone fictional walkthrough, not a snapshot of the private hub.
set -euo pipefail
if [[ $# != 1 ]]; then
  echo "Usage: $0 NEW_OUTPUT_DIRECTORY" >&2
  exit 2
fi
source_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../resources/arxana/together" && pwd)
mkdir -- "$1"
install -m 0644 -- "$source_dir/review-story/"{index.html,story.css,story.js} "$1/"
install -m 0644 -- "$source_dir/web/"{binding.js,together.js,notes.js,style.css} "$1/"
