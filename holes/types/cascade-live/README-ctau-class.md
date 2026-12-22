# Class C_tau child room

This child observes the newest non-projection WM tick record and reads its
`[:loop-node-exercise :by-node :CTAU-CLASS]` receipt.  It also runs the
existing `run_readiness.py --class-emission-control`, which forges an
unconsumed class receipt and requires the readiness check to reject it.

The first tuple position may become `true` from measured subsystem evidence.
`futon_ctau_interpretation` intentionally remains a Hazel hole: the War
Machine is a reference subsystem, not FUTON's specification.  Filling that
hole requires a FUTON-layer account of what the class preference means in
interactive use.

Run from `/home/joe/hazel`:

```sh
clojure -M demo/ctau_class_observe.clj 2>/tmp/ctau-class-cert.edn |
  OPAMSWITCH=hazel-5.2 opam exec -- \
  ./hazel headless-session - demo/ctau-class-look.ndjson
```
