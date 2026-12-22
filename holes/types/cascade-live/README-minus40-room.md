# minus40 room adapter

This child-room adapter gives Hazel standard, read-only access to the existing
minus40 system. It imports `/home/joe/code/minus40/scripts/m40.py` and calls
its store-backed `text_search` and `find` functions; it creates no memory
store and writes no memories.

```sh
cd /home/joe/hazel
python3 demo/minus40_room_observe.py operator turns observations \
  > /tmp/minus40-room.hz 2> /tmp/minus40-room-certificate.json
OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  /tmp/minus40-room.hz demo/minus40-room-look.ndjson
```

The certificate carries the query terms, retrieval time, minus40 endpoint,
index time, store-checked hit count, stable memory IDs, and returned lines.
The Hazel value labels their epistemic status
`retrieved-memory-is-a-lead-not-a-world-fact`.

Every run also asks minus40 for a fixed impossible identifier. The adapter
refuses to emit a Hazel program if that negative-control query returns any
memory. This checks absence handling without introducing a second store.
