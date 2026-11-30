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
python3 scripts/cascade_live_page.py; gen=$?
# The fourth promise: walk the page in a browser, then judge what the walk saw with ramo.
# (npm ci --ignore-scripts in js/cascade-live-guarantees once; the browser is Playwright's cached Chromium.)
nav=1
if "$NODE" js/cascade-live-guarantees/walk.js "$PAGE" > "${PAGE%.html}.facts.tmp"; then
  "$NODE" js/cascade-live-guarantees/guarantees.js "${PAGE%.html}.facts.tmp" > "${PAGE%.html}.nav.tmp"; nav=$?
  mv "${PAGE%.html}.nav.tmp" "${PAGE%.html}.nav.json"
fi
rm -f "${PAGE%.html}.facts.tmp"
python3 scripts/cascade_live_verify.py "$PAGE"; ver=$?
[ "$gen" -eq 0 ] && [ "$nav" -eq 0 ] && [ "$ver" -eq 0 ]
