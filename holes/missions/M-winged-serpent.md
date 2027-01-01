# M-winged-serpent: 蜴, the Circus's own dispatcher

**Status:** HEAD (2027-01-01). Held: 蜴 is to pick up where M-pattern-donkey
and E-pattern-monkey leave off, once they stabilise. Nothing is to be built
under this mission before then, and 蜴 is left out of the Circus mode-line
block until it exists.

**Related:** [M-repl-circus](M-repl-circus.md) (closed; open items in
[E-circus-in-practice](../excursions/E-circus-in-practice.md)),
[M-pattern-donkey](M-pattern-donkey.md) (WIP),
[E-pattern-monkey](../excursions/E-pattern-monkey.md) (WIP),
[E-seven-animals-seven-factors](../excursions/E-seven-animals-seven-factors.md).

## HEAD

Joe, 2027-01-01 (answering whether 蜴 belongs in the Circus mode-line block):

> "We can leave 蜴 out until it exists, but we should think about what it
> actually does in M-winged-serpent.md — right now Mojira is used *by me* for
> dispatch, via the ※ semantics.  Something comparable may be useful for the
> system to run on its own to rejig the graph under whatever circumstances
> make sense.  I believe we did a LOT of work in M-repl-circus that would help
> to make sense of what the other animals are doing, and pattern-monkey /
> pattern-donkey are current WIP.  But 蜴 can pick up where all of that leaves
> off once it stabilises."

Earlier statements about 蜴:

- Joe, 2026-12-07 (recorded in `emacs/xiaoxiang-preview.el`): "蜴 designates a
  reptile whose body temperature changes and adapts in response to its
  environment, representing a lizard"; 驴 is the lowest gear of the Circus
  and 蜴 the highest.
- E-seven-animals-seven-factors, row 7: 蜴 sits in the position of equanimity;
  Joe: "fast but highly efficient work". That note reads the high gears
  (猴, Giraffe, 蜴) as the ones that settle, gather and even out.

Joe, 2027-01-01, later the same day (after the Circus mode-line block showed
the animals working at once):

> "Maybe what we should study is a possible relationship between 猴 and 蜴
> as regards the pattern voting and revision from agents.  Given that 蜴
> focuses on relationships, the voting that comes from my discussion partner
> (e.g. claude-1) could reshape the network, so e.g. 名分有据 is less likely to
> be surfaced next time in a similar context.  猴 was supposed to be helping
> with this but maybe that's too much to ask for one monkey."

The example: on 2027-01-01 驴 offered `象/名分有据` (on whose authority an act
is done) for Joe's turn about the `ma-enabled.txt` allow-list, and claude-1
ended `Pattern 象/名分有据: rejected — ...` with the reason.

### Where a vote goes today (claude-1, 2027-01-01, read from the code)

- **Within one session it already reaches 驴.** `lu_rerank.clj`
  `recent-rejections` (about :190) collects the session's recent scope
  rejections with their reasons and puts them in the rerank prompt ("pick one
  of them again only if this turn's situation is different"). A rejection
  therefore changes selection only for the rest of the same session.
- **Across sessions it reaches nothing that selects.** 猴's settle path writes
  `:pattern_feedback` / `:pattern_maintenance` per turn (E-pattern-monkey). The
  pattern board (`futon3c.agency.pattern-board`, run by
  `scripts/pattern_board.clj`, last output `~/storage/c67/pattern-board-2026-12-20.md`)
  counts outcomes, and threshold rules write proposal records (`f38e34886`,
  `1df5b8ca6`): 3 scope rejections within one focus propose a selection
  change, across unrelated focuses a text change to the IF. E-pattern-monkey's
  order of work item 6, "adjudication receipts and the separately gated
  selection consumer", is not built: no proposal has ever changed what 驴
  offers.

### A division to test in IDENTIFY

猴 diagnoses: it reads each settled turn's vote and writes proposals about one
pattern (rewrite its text, or change where it is offered). 蜴 would be the
consumer item 6 lacks: it decides when the accumulated proposals justify
changing the relationships 驴 selects through (which focus or context a pattern
is linked to, and how strongly), makes that change, and records it so the next
similar turn can be checked against it. That is "rejig the graph under
whatever circumstances make sense" with a concrete input. Open: whether the
relationships are the GCC edges, the rerank pool's ordering, or both; and what
record shows a change was right (the next offers in a similar context, scored
by the same votes).

## Material to read before IDENTIFY

- **※ as Joe uses it now:** `futon4/dev/mojira-dispatch.el` (<f9>), and the
  "Mana as the dual of ※" paragraph in M-repl-circus: ※ is what costs at
  most five keystrokes. The loop improves by moving items from the mana
  side to the ※ side.
- **What the other animals do:** the Circus table and "How the animals fit
  together today" in M-repl-circus.
- **Pattern use and maintenance (WIP):** M-pattern-donkey (per-frame pattern
  use) and E-pattern-monkey (猴 updating pattern text and repointing; its
  "Pattern board and threshold proposals" section and order of work).
- **Right-action shortcodes:**
  `holes/excursions/RIGHT-ACTION-SHORTCODE-DESIGN-V0.md`, a design probe that
  takes ※ as one of its references.

## Open question for IDENTIFY

What would 蜴 dispatch, and when would it do so without Joe? That means the
circumstances under which rejigging the graph "makes sense", and the record
that shows it did.
