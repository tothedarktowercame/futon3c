#!/usr/bin/env bash
set -euo pipefail

repo=/home/joe/hazel
demo="$repo/demo"
run_dir=$(mktemp -d /tmp/hazel-notice-demo.XXXXXX)

cd "$repo"

clojure -M demo/notice_room_observe.clj \
  > "$run_dir/notice.hz" 2> "$run_dir/notice.cert"
OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  "$run_dir/notice.hz" demo/notice-room-look.ndjson \
  > "$run_dir/notice.look" 2> "$run_dir/notice.err"
rg -F '"value":"(true, true, true, true, true, true, true)"' "$run_dir/notice.look"

python3 "$demo/r2_readback_observe.py" --state-dir "$run_dir/r2-state" \
  > "$run_dir/r2.hz" 2> "$run_dir/r2.cert"
OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  "$run_dir/r2.hz" demo/r2-readback-look.ndjson \
  > "$run_dir/r2.look" 2> "$run_dir/r2.err"
rg -F 'read-back-lag-open: not a claim that R2 is closed' "$run_dir/r2.look"

python3 "$demo/r19_preference_observe.py" --state-dir "$run_dir/r19-state" \
  > "$run_dir/r19.hz" 2> "$run_dir/r19.cert"
OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  "$run_dir/r19.hz" demo/r19-preference-look.ndjson \
  > "$run_dir/r19.look" 2> "$run_dir/r19.err"
rg -F 'term-present-not-imported' "$run_dir/r19.look"

python3 "$demo/r8_mismatch_observe.py" --state-dir "$run_dir/r8-state" \
  > "$run_dir/r8.hz" 2> "$run_dir/r8.cert"
OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  "$run_dir/r8.hz" demo/r8-mismatch-look.ndjson \
  > "$run_dir/r8.look" 2> "$run_dir/r8.err"
rg -F 'f-pi-join-absent: not a claim that R8 is closed' "$run_dir/r8.look"

if rg -q '"status":"refused"' "$run_dir"/*.look; then
  echo "unexpected Hazel refusal; artifacts: $run_dir" >&2
  exit 1
fi

echo "notice demo verified; artifacts: $run_dir"
