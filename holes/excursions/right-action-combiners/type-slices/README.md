# Arthur / Simondon: two directions of a Hazel type mismatch

Open `M-x hazel-type-slicing`, then use `c` to choose a view. The main buffer shows the input Hazel receives; the pane on the right shows the reason for the view and the actual output from the built Hazel CLI. The original Incubator room is not modified; `M-x hazel-incubator-definition` browses its verified definitions.

| View | What it isolates | What Hazel reports |
|---|---|---|
| Mismatch | Arthur's port-compatible assembly in Simondon's coherence context | Expected `Coherence`, got `ports_fit=Bool, route=String`. |
| Synthesis | Keep the producer, replace its consumer with an intentionally wrong `Int` annotation. | The same actual record type is reported without the original consumer. |
| Analysis | Keep the consumer, replace the producer with an intentionally wrong `0` argument. | The same expected `Coherence` is reported without the original producer. |
| Context with a hole | Put `¿` in the consumer's context instead of a wrong probe. | No static error; the source still contains an unresolved hole. |
| Two synthetic witnesses | Use two well-shaped `Coherence` records with the same assembled route. | Both are well typed, but bypassing refusal gives `false` and preserving it gives `true` in this small predicate. |

The two diagnostic probes illustrate the distinction in *Bidirectional Type Slicing* (Carroll, Madhavapeddy, Omar, arXiv:2607.12197, §1.2). These are hand-selected explanatory projections with deliberate type-error probes, not generated or proven-minimal type slices. The model is an independent toy derived from the Incubator example and [right-action design](../../RIGHT-ACTION-SHORTCODE-DESIGN-V0.md), not an assessment of either pilot. `Coherence` in this toy is only the shape of the supplied record; a well-typed record or `true` from a synthetic case is not an empirical witness. Recurrence and benefits are outside this tiny model.