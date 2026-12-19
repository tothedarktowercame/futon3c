# ppq printing decisions (claude-44, 2026-12-19)

Held ppq items asked for printing-design rulings. Joe's standing rule (2026-09-17, 2026-11-15):
technical and vocabulary choices are settled by the agent, with the reason recorded, and Joe judges
results. These are those rulings. The bar is the APM walk readability standard (2026-11-12): a
generated proof reads like a paper proof. Overturn any of them by editing this file; ppq packets
quote it.

**D1. Which rewrite lemmas a sentence names.** A sentence names every lemma the *author wrote* in the
tactic (a `rw [...]` list, `simp [...]`, `simpa [...] using`), except routine algebraic normalisation
(associativity, commutativity, units and zeros, `pow_two`, `sub_eq_add_neg`, numeral casts such as
`Nat.cast_one`), which may be covered by a named procedure ("rearranging", "simplifying"). Lemmas the
author did not write are not printed: default simp-set lemmas (`Real.sqrt_zero`, `*._simp_N`),
instances (`*.to_*`, `*Class` instances), and side-condition proofs. Why: a paper proof cites the
facts that carry the argument and summarises bookkeeping; the author's explicit list is the best
available record of which facts carry it. (Items g8f3cebf6, gc3ec381f.)

**D2. The checker follows D1.** The room checker does not flag a lemma D1 says need not be printed,
provided the owning sentence names the procedure (simp, ring, norm_num, linarith, ...). This extends the
existing E_DECISION_PROCEDURE_INTERIOR treatment. Instances and side-condition proofs are filtered by
what they are (instance attribute, proposition role), not by name patterns where Lean metadata exists.

**D3. A side goal printed as a named procedure** ("ring normalisation") is exempt from listing the
lemmas inside the procedure's certificate. Same reason as D2. (Item g37a5112c, group 1.)

**D4. Dropped blocks are producer defects, not citation questions.** A whole `calc` block or a goal
`rw` that prints no step (m96A03 lines 41-62; m99J05 `hsquare`) is a printer omission and gets its own
item.

**D5. Score against the base, not the archive; check fixes in batches (revised 2026-12-19, Joe).**
The archived run R5-2c375a1 was printed at 2c375a158, about 870 commits before the base 5ffb3ba77;
several families are already reduced there (regularity leaves: 27 marks to 1 on the 23-page render
`g4-data-fields.ilFr26/pass`). Workers read that render and the archive; they do not render to verify a
fix. A fix names the pages and places it expects to clear and goes into the ledger (`ppq.py ledger`).
At the end of a cycle the pending fixes are merged on one branch and rendered once, and the expected
clears are checked there. A worker may render at most 2 pages, render step only, when a field it needs
is in neither source. Why: per-fix render, dump and score took minutes per page under load and pushed
the machine past its share (load 41 against 26); in the pilot, the integration-1 batch render found no
interference among seven fixes, so per-fix checking bought little. Still no census.

**D6. Missing readings are written in batches**, most frequent first, from
`~/storage/paperprinter-queue/readings/missing-ranked.tsv` (library names only; project lemmas,
generated lemmas and logic connectives are excluded and handled structurally). A reading is checked
against the Mathlib statement in the apm-lean build before it is written.

**D7. A regularity fact built from closure rules is elided when its owning sentence names the property**
(2026-12-19). A chain such as `Continuous.comp'`/`.neg`/`.const_mul`/`.sub` under a continuity claim
reads on paper as "continuous as a composite of continuous maps". The printer states the property; the
checker treats the combinator chain like closure leaves. A theorem leaf inside the chain that is not a
closure rule (`Real.continuous_sinc`) must still be named.

**D8. The checker is revised once, then frozen (Joe, 2026-12-19).** Joe did not ask for a checker and will
not pay for maintaining one as the queue runs. All checker defects found so far are fixed in one revision
(C1-C7 in `checker-revision-1.md`), the result is pinned by sha256, and from then on queue workers do not
change or propose changes to the checker. A place a worker believes is a checker false positive is
returned as `false-positive` with its evidence, goes to the dispute list, and is looked at once, at the
end-of-cycle batch check. The queue moves on.
