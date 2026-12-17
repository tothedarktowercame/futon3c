# Right-action `benefitPath` combiner v0

This is the first executable fixture for the typed-combiner amendment in
`../RIGHT-ACTION-SHORTCODE-DESIGN-V0.md`.  It is not a benefit model or a live
dispatcher.

The combiner always synthesizes a `proposed-benefit-path` contribution from a
capability and holder.  Its checking side retains three independent contextual
obligations: path observation, participant confirmation, and harm review.  It
certifies the fixture only when all three inputs are present.

Run from `/home/joe/hazel`:

```sh
OPAMSWITCH=hazel-5.2 opam exec -- ./hazel --built headless-session \
  /home/joe/code/futon3c/holes/excursions/right-action-combiners/benefit-path-v0.hz \
  /home/joe/code/futon3c/holes/excursions/right-action-combiners/look.ndjson \
  > /home/joe/code/futon3c/holes/excursions/right-action-combiners/transcript.ndjson
python3 /home/joe/code/futon3c/holes/excursions/right-action-combiners/verify.py \
  /home/joe/code/futon3c/holes/excursions/right-action-combiners/transcript.ndjson
```

The retained transcript is execution evidence for this fixture only.  It does
not promote any real collaboration or reader benefit.
