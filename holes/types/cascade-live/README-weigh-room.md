# Weigh room

This parent observer reads the published Cascade Live map and exposes the
Weigh step output plus all four FUTON parts as holes. It expects ten current
gaps: the step has one; R4 has three; R5, Token C_tau, and Class C_tau each
have two.

```sh
clojure -M demo/weigh_room_observe.clj 2> /tmp/weigh-room-certificate.edn | \
  OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  - demo/weigh-room-look.ndjson
```

Expected value:

```text
(?, ?, ?, ?, ?, 1, 3, 2, 2, 2, "futon-process-gaps-not-wm-joins")
```

The final field is a boundary rule: a missing FUTON input, output, or producer
must be filled by FUTON process evidence. A War Machine Lean join is relevant
only as separately labelled subsystem correspondence.
