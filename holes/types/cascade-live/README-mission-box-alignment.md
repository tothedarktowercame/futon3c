# Mission backlog to FUTON mechanism boxes

This observer reads the three current work-grammar inputs and measures the
join Joe asked about.

Today, backlog items can `build` capabilities or `serve` benefits.
Capabilities and benefits are placed at the five-stage level. Mechanism box
status is independently written in `harness-map.json`. There is no recorded
item → mechanism-contract edge, so missions are not presently specified as
fills for red boxes.

`item:E-R2-red-ring-fill` is the negative control. Its name resembles a box
repair, but its recorded edge is only `marked`; the observer requires that it
not be credited as filling R2 by name.

The open `mission_to_mechanism_contract` hole should eventually be filled by
a typed link such as:

```text
(item-id, mechanism-id, contract-hole-id, expected-change,
 implementation-witness, independent-check, supersedes)
```

A mission may enlarge a capability without repairing a mechanism, and a
mechanism may be repaired by work that was not originally filed as a mission.
The typed link, not naming or stage co-location, decides.

Run:

```sh
cd /home/joe/hazel
python3 demo/mission_box_alignment_observe.py 2>/tmp/mission-box-cert.json |
  OPAMSWITCH=hazel-5.2 opam exec -- \
  ./hazel headless-session - demo/mission-box-alignment-look.ndjson
```
