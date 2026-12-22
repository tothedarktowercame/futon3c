# FUTON hierarchy parent room

This observer reads the two current hierarchy inputs at runtime:

- `/home/joe/code/p4ng/empirics-futon/control-stages.edn`
- `/home/joe/storage/cascade-live/work-grammar/harness-map.json`

It projects purpose → five control functions → 25 mechanism children → the
human harness-map witness for each child.  Counts are computed separately for
the loop and assurance bands and for `R`, `P`, and `-` harness states.  `SCAN`
is labelled `renderer-added`; it is not misreported as one of the 24 declared
control-stage nodes.

The source comparison does not identify an intended ten-box reduction, so
`ten_box_reduction` remains a Hazel hole.  `purpose_to_function` is also a
hole because neither runtime input provides that mapping.  The value includes
an unknown-mechanism negative control and the layer rule
`observable-projection-not-identity`.

```sh
python3 demo/futon_hierarchy_observe.py \
  2> /tmp/futon-hierarchy-certificate.json | \
  OPAMSWITCH=hazel-5.2 opam exec -- ./hazel headless-session \
  - demo/futon-hierarchy-look.ndjson
```
