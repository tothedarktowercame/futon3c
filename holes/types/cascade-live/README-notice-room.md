# Notice room

This observer reads the published Cascade Live map and constructs the Hazel
Notice room from its seven unmarked FUTON areas. It certifies only that
published classification; an unmarked FUTON area is not by itself a claim
that the corresponding War Machine theory join is closed.

```sh
clojure -M demo/notice_room_observe.clj 2> /tmp/notice-room-certificate.edn | \
  OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  - demo/notice-room-look.ndjson
```

Expected initial value:

```text
(true, true, true, true, true, true, true)
```

The positions are K12, K2, K8, K9, R2, R8, and R19. The stderr certificate
labels every position, hashes the published page, and declares the reduction
`published-map-marker-only`.

## Child room: R2 read-back

The R2 child room remains as evidence about the read-back implementation and
its controls; it no longer determines the FUTON parent marker:

- `r2_readback_observe.py` reads the real WM tick-record directory and emits
  a provenance-bearing, watermarked certificate.
- `r2-readback-state/observations.jsonl` is the persistent observation
  journal; `cursor.json` records the newest input seen.
- `r2-readback-look.ndjson` exposes the partition and negative controls in
  Hazel.

The verified child-room value on 2026-11-30 was
`(true, false, true, 291, "read-back-lag-open: not a claim that R2 is closed")`:
25 of 316 acts had been read back and 291 remained unread. Emptying a copy of
the observation journal while preserving its cursor reduced the read-back
count to zero, so the watermark is not mistaken for memory of an observation.

This is the parent/child rule for later repairs: a child witness may make a
gap more precise, but only an explicit parent contract changes the area's
published state.

## Child room: R19 mission preference

The R19 child room remains as evidence. `r19_preference_observe.py` reads a
real mission target at click time, records its SHA-256 identity, extracts C
and U-t terms under explicit caps, and checks the receiving Lean modules at
declaration grain. Its typed state is `term-present-not-imported`; absent and
hash-mismatched targets yield no preference terms. The child observation
ledger is domain evidence, not agent memory. Room-relative agent recall uses
the existing minus40 adapter in `minus40_room_observe.py`.

## Child room: R8 present-fit mismatch

The R8 child room remains as evidence. `r8_mismatch_observe.py` follows the newest
Giraffe run into its read-only content-addressed store, re-hashes every pinned
source, reads mutation evidence, and checks the F-pi declaration and receiving
imports. Its typed state is `f-pi-join-absent: not a claim that R8 is closed`.
The named fresh control `:M-capability-levels` must exist and remain outside
the mismatch set. Related minus40 IDs come from a live, read-only query through
`minus40_room_observe.py`; none are asserted by the child room.

## Verify the bounded demo

`verify_notice_demo.sh` runs the parent and all three child rooms against real
inputs, using isolated temporary state for R2, R19, and R8. Passing means the
parent agrees with the published FUTON map and the three child observers still
reproduce their domain evidence. Their War Machine join states do not reopen
the layer-local FUTON room.
