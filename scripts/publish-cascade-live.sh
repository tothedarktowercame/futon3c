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
python3 scripts/cascade_live_page.py; gen=$?
python3 scripts/cascade_live_verify.py; ver=$?
[ "$gen" -eq 0 ] && [ "$ver" -eq 0 ]
