#!/usr/bin/env bash
set -euo pipefail

demo_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
wm_dir="$HOME/code/futon2/holes/types/wm"
hazel_root="$HOME/hazel"
run_dir=$(mktemp -d /tmp/hazel-notice-demo.XXXXXX)

replay() {
  local name="$1" room="$2" ops="$3" input rc
  for input in "$room" "$ops"; do
    if [[ ! -f "$input" || ! -r "$input" ]]; then
      printf 'Missing or unreadable Hazel replay input: %s\n' "$input" >&2
      return 1
    fi
  done
  (cd "$hazel_root" && OPAMSWITCH=hazel-5.4 opam exec -- "$hazel_root/hazel" --built headless-session "$room" "$ops") \
    > "$run_dir/$name.look" 2> "$run_dir/$name.err" || {
    rc=$?
    cat "$run_dir/$name.err" >&2
    return "$rc"
  }
}

cd "$run_dir"

clojure -M "$demo_dir/notice_room_observe.clj" \
  > "$run_dir/notice.hz" 2> "$run_dir/notice.cert" || {
  rc=$?
  cat "$run_dir/notice.cert" >&2
  exit "$rc"
}
replay notice "$run_dir/notice.hz" "$demo_dir/notice-room-look.ndjson"
rg -F '"value":"(true, true, true, true, true, true, true)"' "$run_dir/notice.look"

python3 "$wm_dir/r2_readback_observe.py" --state-dir "$run_dir/r2-state" \
  > "$run_dir/r2.hz" 2> "$run_dir/r2.cert"
replay r2 "$run_dir/r2.hz" "$wm_dir/r2-readback-look.ndjson"
rg -F 'read-back-lag-open: not a claim that R2 is closed' "$run_dir/r2.look"

python3 "$wm_dir/r19_preference_observe.py" --state-dir "$run_dir/r19-state" \
  > "$run_dir/r19.hz" 2> "$run_dir/r19.cert"
replay r19 "$run_dir/r19.hz" "$wm_dir/r19-preference-look.ndjson"
rg -F 'term-present-not-imported' "$run_dir/r19.look"

# R8 still imports the minus40 observer, which moved with Cascade Live.
PYTHONPATH="$demo_dir${PYTHONPATH:+:$PYTHONPATH}" PYTHONDONTWRITEBYTECODE=1 \
  python3 "$wm_dir/r8_mismatch_observe.py" --state-dir "$run_dir/r8-state" \
  > "$run_dir/r8.hz" 2> "$run_dir/r8.cert"
replay r8 "$run_dir/r8.hz" "$wm_dir/r8-mismatch-look.ndjson"
rg -F 'f-pi-join-absent: not a claim that R8 is closed' "$run_dir/r8.look"

if rg -q '"status":"refused"' "$run_dir"/*.look; then
  echo "unexpected Hazel refusal; artifacts: $run_dir" >&2
  exit 1
fi

echo "notice demo verified; artifacts: $run_dir"
