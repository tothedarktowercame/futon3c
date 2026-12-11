#!/usr/bin/env bash
# Build the public static demo in a new directory; do not copy the private UI or its data.
set -euo pipefail
if [[ $# != 1 ]]; then
  echo "Usage: $0 NEW_OUTPUT_DIRECTORY" >&2
  exit 2
fi
source_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../resources/arxana/together" && pwd)
mkdir -- "$1"
install -m 0644 -- "$source_dir/demo/"{index.html,demo.css,demo.js} "$1/"
install -m 0644 -- "$source_dir/web/"{binding.js,together.js,notes.js,style.css} "$1/"
