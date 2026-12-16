# p(bloom) finite-kernel scenario calculation

The day-zero causal receipt says that the collaboration effect is identified
but not empirically estimated. That remains true. This companion calculation
answers a different question: **what numbers follow if we publish a few
plausible stochastic assumptions and compose them?**

`pbloom-markov-scenarios-v1.edn` contains three editable assumption sets. Every
number is marked `:illustrative-assumption`; none is presented as an
observation. The checker interprets each link from collaboration (`C1`) to
lasting population capability (`C7`) as a binary stochastic kernel. It fixes
`C1` first to zero and then to one, composes the kernels, and reports the
causal contrast.

This is the finite-state instance of Joe's Markov-category proposal:

- finite state spaces are objects;
- stochastic kernels are morphisms;
- sequential causal mechanisms compose;
- the `C5` distribution is copied into distinct benefit and harm branches;
- intermediate variables not shown in the answer are discarded by
  marginalisation.

The executable is deliberately smaller than a general Markov-category rule
set. It supplies a real client for DiagramProver's registered D3 seam without
claiming that D3 is complete.

Run from the `futon3c` root:

```sh
bb holes/labs/M-diagramprover/check_pbloom_markov_scenarios.clj
```

The pinned receipt reports `:scenario-calculated-not-empirically-estimated`.
It keeps the benefit and harm contrasts separate. A later evidence pass can
replace individual assumed kernels with observed or inferred kernels while
preserving their provenance, so the displayed range can gradually become an
estimate rather than silently changing its meaning.
