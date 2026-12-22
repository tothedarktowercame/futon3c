# Requirement: open missions link to benefits

Cascade Live's producer currently states the requirement more precisely as:
every open work item reaches something a population could do. It defines a
benefit as a capability of a population and accepts two paths:

1. item `builds` a population capability directly;
2. item `builds` a capability that positively `enlarges` a population
   capability, with exactly one hop.

This observer runs that same reduction against the live substrate-2 cascade
links and the current open-item population from `relation.json`. It reports a
named `satisfied`, `partial`, or `unsatisfied` status, numerator, denominator,
direct and indirect counts, and the unreached remainder.

The negative control is the observed build link to `G6`. Since `G6` is not a
population capability and has no positive enlarges path to one, that item must
remain in the unreached remainder.

The current page prints these counts inside the backlog card but constructs
the card with an empty state, so the partial requirement has no visible state
badge. A UI repair should show this as a first-class requirement with its
definition and denominator, and link its remainder to the existing drilldown.

Run:

```sh
cd /home/joe/hazel
python3 demo/mission_benefit_requirement_observe.py \
  2>/tmp/mission-benefit-cert.json |
  OPAMSWITCH=hazel-5.2 opam exec -- \
  ./hazel headless-session - demo/mission-benefit-requirement-look.ndjson
```

## Enforced production boundary

The surveying observer above is intentionally not an admissible production
adapter: it imports `cascade_store` and owns a second copy of the rule.  The
JVM producer is now `futon3c.cascade.mission-benefit-invariant`; it uses the
existing `futon3c.cascade.store-links/item-paths` rule and emits one
content-addressed invariant certificate.

`mission_benefit_certificate_adapter.py` accepts that certificate on stdin.
It checks identity, schema, partition arithmetic, status consistency, and the
counterexample count, but cannot read relation.json or the cascade store.
`certificate_adapter_guard.py` enforces its manifest and refuses filesystem,
network, subprocess, and domain imports.

```sh
cd /home/joe/code/futon3c
clojure -M -m futon3c.cascade.mission-benefit-invariant \
  > /tmp/missions-reach-benefits.json
cd /home/joe/hazel
python3 demo/certificate_adapter_guard.py \
  demo/mission-benefit-adapter-manifest.json
python3 demo/mission_benefit_certificate_adapter.py \
  < /tmp/missions-reach-benefits.json | \
  OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session - \
  demo/mission-benefit-certificate-look.ndjson
```
