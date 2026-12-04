#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
write=false
case "${1:-}" in
  "") ;;
  --write) write=true ;;
  *) echo "usage: $0 [--write]" >&2; exit 2 ;;
esac
export FUTON3C_PORT=0 FUTON3C_DRAWBRIDGE_PORT=0 FUTON3C_IRC_PORT=0 FUTON1A_PORT=0 FUTON1B_EMBED=0
clojure -Sdeps '{:paths ["src" "dev"]}' -M -e "
(require '[futon3c.watcher.commit-mission-attribution :as a])
(when $write (println {:before (a/commit-mission-edge-count)}))
(prn (a/backfill-edges! {:write? $write}))
(when $write (println {:after (a/commit-mission-edge-count)}))
(shutdown-agents)
"
