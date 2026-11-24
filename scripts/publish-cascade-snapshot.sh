#!/usr/bin/env bash
# Publish the live pipeline-pattern-cascade as a SELF-CONTAINED page under the
# Caddy docroot, with its data inlined, plus a cached bundle of the same sections
# for the Emacs Org view (M-x cascade-live).
#
# Why a snapshot rather than the live-fetching page: the source HTML fetches
# http://localhost:7070. Served over HTTPS from zone.hyperreal.enterprises that
# is blocked as mixed content, and "localhost" would mean the *visitor's*
# machine, not this host. So we fetch here, inline the JSON, and publish static.
#
# Zero hand-typed rows: every number comes from the live endpoints below.
#
# The endpoints are fetched on every run (they are the change detector); the
# derived sections (ways-of-working, argument report, partition-tree) are
# assembled by scripts/cascade_bundle.py with per-section inputs-sha256 caching
# into ${CASCADE_BUNDLE_DIR:-$HOME/storage/cascade-live/bundle}. The HTML
# inlining reads the same bundle files, so page and bundle cannot disagree.
set -euo pipefail

BASE="${CASCADE_BASE:-http://localhost:7070}"
export CASCADE_SRC="${CASCADE_SRC:-/home/joe/code/futon3c/holes/excursions/pipeline-pattern-cascade-live.html}"
export CASCADE_WIP="${CASCADE_WIP:-/home/joe/code/futon3c/holes/excursions/wip-cards.json}"
export CASCADE_THESIS="${CASCADE_THESIS:-/home/joe/code/futon3c/holes/excursions/apex-thesis.json}"
export CASCADE_ARGUMENT_DIR="${CASCADE_ARGUMENT_DIR:-/home/joe/code/futon7/holes/argument-graph}"
export CASCADE_OUT="${CASCADE_OUT:-/var/www/zone.hyperreal.enterprises/wip/pipeline-pattern-cascade.html}"
TRIES="${CASCADE_TRIES:-6}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

# Cold substrate reads may degrade individual graph sections. HTTP 200 is still
# a valid honest-hole snapshot; the renderer makes each failed section visible.
fetch() {
  local name="$1" path="$2" required="$3"
  local dest="$WORK/$name.json"
  local i=1 code
  while [ "$i" -le "$TRIES" ]; do
    code=$(curl -s -m 90 -o "$dest" -w '%{http_code}' "$BASE$path" || echo 000)
    if [ "$code" = "200" ]; then
      echo "  $path -> HTTP 200 ($(stat -c%s "$dest") bytes, try $i)" >&2
      return 0
    fi
    echo "  $path -> HTTP $code (try $i/$TRIES): $(head -c 120 "$dest" 2>/dev/null)" >&2
    i=$((i + 1))
    sleep $((i * 3))
  done
  if [ "$required" = "required" ]; then
    echo "FATAL: $path never returned 200 in $TRIES tries; refusing to publish a stale page." >&2
    exit 1
  fi
  echo "  $path optional - omitted from snapshot" >&2
  echo "null" > "$dest"
}

echo "Fetching live cascade from $BASE ..." >&2
fetch summary "/api/alpha/cascade-real"       required
fetch graph   "/api/alpha/cascade-real/graph" required
fetch forward "/api/alpha/forward-model"      optional

export CASCADE_BASE="$BASE"
export CASCADE_WORK="$WORK"
export CASCADE_SCRIPTS_DIR="$(dirname "$0")"
export CASCADE_WOW="${CASCADE_WOW:-/home/joe/code/futon3c/holes/excursions/ways-of-working.json}"
export CASCADE_WOW_PROBE="${CASCADE_WOW_PROBE:-/home/joe/code/futon3c/scripts/ways-of-working-probe.py}"
# Optional overrides passed through for tests: CASCADE_BUNDLE_DIR, CASCADE_GIRAFFE,
# CASCADE_LAYERS, CASCADE_INTERMEDIATE, CASCADE_WOW_RESULTS_DIR.

python3 "$(dirname "$0")/cascade_bundle.py"
