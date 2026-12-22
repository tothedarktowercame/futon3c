# How FUTON mechanism boxes account for themselves

The 25 R/CTAU boxes are control mechanisms. The declared ways of working are
institutions governing people and agents. They are different kinds of object:
a mechanism can be implemented without saying who must maintain or respond to
it, and an institution can govern a wire between several mechanisms.

The old Pipeline Pattern Cascade carried an ADICO/IG encoding for the ways of
working. That encoding is a parsed description, not implementation. The
current harness still places all 16 declared ways on boxes or wires, and every
placed way has an ADICO statement family. But only 9 of the 25 boxes have a
way placed directly on them.

The institutional source contains 19 candidates, three of them shadow drafts.
All 69 source statements parse successfully through IG-Parser. Only three
institutions are marked as having an existing working sanction:
`status-is-known`, `selection-gives-a-reason`, and `inbox-zero`. Thus “encoded
in IG 2.0,” “has a probe,” and “is enforced” are three separate states.

R10 is the negative control: it is marked realised and has implementation
prose, but no direct way. That prose cannot by itself answer who is obliged to
keep the scheduler running, under what activation condition, or what follows
when it does not run.

Each box should eventually carry four linked accounts:

1. **Mechanism contract:** typed inputs, outputs, and the invariant it serves.
2. **Institutional account:** applicable ADICO statements—actor, deontic,
   aim, object, activation condition, and Or Else—or an explicit ruling that
   no separate institution is needed.
3. **Runtime account:** current observation, negative control, and warrant.
4. **Repair account:** missions attached to named contract holes, never by
   title resemblance alone.

`mechanism_to_enforced_institution` remains open because the present data does
not decide which of the 16 unpaired boxes need their own institution, which
inherit one from a wire or stage, which are purely internal mechanisms, and
whether a parsed institution has a working enforcement path.

Run:

```sh
cd /home/joe/hazel
python3 demo/box_accountability_observe.py 2>/tmp/box-account-cert.json |
  OPAMSWITCH=hazel-5.2 opam exec -- \
  ./hazel headless-session - demo/box-accountability-look.ndjson
```
