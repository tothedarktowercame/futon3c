#!/usr/bin/env bash
# Write wip/cascade-live.html, then check the published file from outside its generator.
# Run by cascade-live-page.timer through p4ng/publish-job.py, so a failure of either step shows on
# wip/publish-status.html. The page itself says when it is stale (it carries its own writing time),
# so a stopped timer cannot pass for a current page.
#
# The generator refuses to write when its own checks fail; the page then keeps its old writing
# time and goes stale in view. The verifier always runs, so the verdict file is never older than
# the page it describes.
set -u
cd "$(dirname "$0")/.."
PAGE=${CASCADE_LIVE_OUT:-/var/www/zone.hyperreal.enterprises/wip/cascade-live.html}
NODE=${NODE:-$(command -v node || echo "$HOME/.nvm/versions/node/v24.9.0/bin/node")}
# CASCADE_LIVE_SKIP_GEN=1: check the page that is already there (cascade_live_serve.py wrote it).
if [ "${CASCADE_LIVE_SKIP_GEN:-}" = 1 ]; then gen=0; else python3 scripts/cascade_live_page.py; gen=$?; fi
# A writing made here is recorded under the key the on-request server compares, so the server does
# not write the page a second time (and open a second unchecked minute) on the next request.
if [ "${CASCADE_LIVE_SKIP_GEN:-}" != 1 ] && [ "$gen" -eq 0 ] && [ -z "${CASCADE_LIVE_OUT:-}" ]; then
  python3 -c 'import sys; sys.path.insert(0, "scripts"); import cascade_live_serve as s; s.keep_key(s.source_key())' || true
fi
# The fourth promise: walk the page in a browser, then judge what the walk saw with ramo.
# (npm ci --ignore-scripts in js/cascade-live-guarantees once; the browser is Playwright's cached Chromium.)
nav=1
# Names unique to this run: a manual run and the timer's run once shared them and one removed the
# other's file mid-walk.
FACTS=$(mktemp /tmp/cascade-live-facts.XXXXXX); NAVTMP="${PAGE%.html}.nav.$$.tmp"
if "$NODE" js/cascade-live-guarantees/walk.js "$PAGE" > "$FACTS"; then
  "$NODE" js/cascade-live-guarantees/guarantees.js "$FACTS" > "$NAVTMP"; nav=$?
  mv "$NAVTMP" "${PAGE%.html}.nav.json"
fi
HERD=${CAPACITY_HERD_OUT:-/var/www/zone.hyperreal.enterprises/wip/capacity-herd.html}
ASSET_SRC=assets/cascade-live/kindness-cascade-joe.webp
ASSET_OUT=${CAPACITY_HERD_ASSET_OUT:-"$(dirname "$HERD")/kindness-cascade-joe.webp"}
asset=1
if [ "$gen" -eq 0 ]; then
  ASSET_TMP="${ASSET_OUT}.$$.tmp"
  if cp "$ASSET_SRC" "$ASSET_TMP" && chmod 0644 "$ASSET_TMP" && mv "$ASSET_TMP" "$ASSET_OUT" && cmp -s "$ASSET_SRC" "$ASSET_OUT"; then
    asset=0
  else
    rm -f "$ASSET_TMP"
  fi
fi
"$NODE" js/cascade-live-guarantees/herd-check.js "$HERD"; herd=$?
rm -f "$FACTS"
python3 scripts/cascade_live_verify.py "$PAGE"; ver=$?
[ "$gen" -eq 0 ] && [ "$nav" -eq 0 ] && [ "$asset" -eq 0 ] && [ "$herd" -eq 0 ] && [ "$ver" -eq 0 ]
