# Keep an Account room

This observer reads the published Cascade Live map and constructs the Hazel
parent room for FUTON's **Keep an Account** step. It expects five presently
unmarked blocks—R3, R7, K10, K11 and K7—and two marked gaps, R1 and R3a.

```sh
clojure -M demo/account_room_observe.clj 2> /tmp/account-room-certificate.edn | \
  OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  - demo/account-room-look.ndjson
```

Expected value:

```text
(true, true, true, true, true, ?, ?, "observable-projection-not-identity")
```

The final field declares the analogy behind `R1 = Cascade Live`: Cascade Live
is an observable projection of recorded beliefs, not an assertion that the
rendered page is identical to the runtime belief state used for selection.
The observer certifies only published map markers. Each claimed-clear block
still needs a survey of its source, witness, and negative control before it is
treated as an implementation exemplar.
