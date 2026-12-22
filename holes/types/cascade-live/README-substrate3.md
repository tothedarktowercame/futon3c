# Substrate-3 Notice demo

This is a deliberately small executable-specification slice of Cascade Live's
Notice/PERCEIVE room. `candidates_from_observation` represents the surveyed,
currently working path from structured observation to candidate action space.
Its positive agreement and negative control both evaluate to `true`.
`prediction_error` represents the adjacent feature-missing path and begins as
an executable typed hole.

Run the whole command stream in one warm Hazel process:

```sh
OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  demo/substrate3-notice.hz demo/substrate3-notice.ndjson
```

For live Clojure observations, pipe the read-only substrate-2 adapter into the
same warm-session command (the certificate envelope is printed on stderr):

```sh
clojure -M demo/substrate2_observe.clj | \
  OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  - demo/substrate3-notice.ndjson
```

The adapter makes two bounded calls to substrate-2's evidence text index. It
looks up `M-cascade-live-causal` as the positive observation and a namespaced,
deliberately absent sentinel as the negative control. It requires the store to
return `:ok`, an integer `:count`, and `:index-as-of`; otherwise it refuses to
generate the Hazel program. `FUTON_SUBSTRATE_URL` selects another store.

The first observation reports an open hole. The accepted structural edit uses
Hazel's existing `update_definition` tool and closes it. The snapshot reports
the completed executable specification. The final stale write is refused with
`revision_conflict`, demonstrating the minimal compare-and-swap boundary that
a collaborative client can build on.

The command protocol is one JSON object per line:

- `{"op":"observe"}` reads the live program and value.
- `{"op":"look"}` is the MUD-facing spelling of the same read-only projection.
- `{"op":"snapshot"}` emits a lossless textual snapshot (`¿` preserves holes).
- `{"op":"step","expected_revision":N,"tool":"...","args":{...}}` applies
  one of Hazel's structural editor tools to the retained zipper.

The stderr EDN is the Clojure-side observation certificate, including query,
count, `index-as-of`, and the substrate's index basis. Hazel's NDJSON output is
the independently evaluated specification side. The remaining certificate
work is to bind these two outputs into one signed or content-addressed record;
the demo currently leaves them as adjacent, inspectable records.
