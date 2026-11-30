#!/usr/bin/env python3
"""Declaration-grain checker for the R4->R2 Lean join's A term (iteration 6).

The join "Forward model -> Structured observation" (registry row :observe,
:imports [:world :u :A :B], :lean Proof2.ObservationAtMachine.machineObservationLaw)
is classed term-present-not-imported on A and B. This checker measures, at
DECLARATION grain from the build's own .ilean, that the A half is now genuinely
consumed: the new declaration machineObservationLawAtCounts must reference
KernelAtCounts.withKernel, and withKernel_likelihood must reference
TokenObservation.tokenLikelihood (A at token grain is the counted kernel's
likelihood). A module that merely IMPORTS those modules satisfies nothing here:
the check is on per-declaration references, not on the import list, and the
negative control proves it by testing machineObservationLaw -- which reaches
TokenObservation only transitively through ObservationProcess -- and requiring
that it FAILS.

It also records, as a fact and not a pass, that B is unbound: no declaration in
the module references the cascade-grain B kernel
(CoApplicationAtMachine.machineCoApplyKernelAtObservedInterpretation), because
which kernel is the machine's B is an open operator ruling (wm-joins brief-B.md,
half-made-joins.md Group 1 B). So this checker never says the join is closed.

Exit 0 only when the A consumption is real, the negative control behaves, the
B-unbound fact holds, and the .ilean is fresh. Writes a certificate whose id
hashes the stable assertion only (not the checked-at time)."""

import hashlib
import json
import os
import sys

M4 = os.path.expanduser("~/code/mathlib4")
MODULE = "DarkTower.WarMachine.Proof2.ObservationAtMachine"
ILEAN = os.path.join(M4, ".lake/build/lib/lean/DarkTower/WarMachine/Proof2/ObservationAtMachine.ilean")
SOURCE = os.path.join(M4, "DarkTower/WarMachine/Proof2/ObservationAtMachine.lean")
OUT = os.path.expanduser("~/storage/cascade-live/r2-lean-join/certificate.json")

CONSUMER = "DarkTower.WarMachine.Proof2.ObservationAtMachine.machineObservationLawAtCounts"
KERNEL = "DarkTower.WarMachine.Proof2.KernelAtCounts.withKernel"
LIKELIHOOD_DECL = "DarkTower.WarMachine.Proof2.ObservationAtMachine.withKernel_likelihood"
TOKEN_LIKELIHOOD = "DarkTower.WarMachine.TokenObservation.tokenLikelihood"
B_KERNEL = "DarkTower.WarMachine.Proof2.CoApplicationAtMachine.machineCoApplyKernelAtObservedInterpretation"
PLAIN_LAW = "DarkTower.WarMachine.Proof2.ObservationAtMachine.machineObservationLaw"


def fail(msg):
    print("r2-lean-join-check: " + msg, file=sys.stderr)
    sys.exit(1)


def main():
    if not os.path.exists(ILEAN):
        fail("no .ilean for the module: run lake build first")
    if os.path.getmtime(ILEAN) < os.path.getmtime(SOURCE):
        fail(".ilean is older than the source: the build is stale")

    with open(ILEAN) as f:
        j = json.load(f)
    if j.get("module") != MODULE:
        fail(".ilean names module %r" % j.get("module"))

    # references: key is a JSON string encoding {"c": {"m": module, "n": name}},
    # value carries "usages"; each usage's 5th element names the referencing decl.
    refs = {}  # (to-module, to-decl) -> set of from-decls (full names)
    for key, val in (j.get("references") or {}).items():
        c = json.loads(key).get("c") or {}
        dm, dn = c.get("m"), c.get("n")
        if not dm or not dn:
            continue
        for u in val.get("usages") or []:
            if isinstance(u, list) and len(u) > 4 and isinstance(u[4], str):
                refs.setdefault((dm, dn), set()).add(u[4])

    def used_by(to_mod, to_decl):
        return sorted(f for f in refs.get((to_mod, to_decl), ()))

    # 1. A consumed at declaration grain: the new law references withKernel ...
    a1 = used_by("DarkTower.WarMachine.Proof2.KernelAtCounts",
                 "DarkTower.WarMachine.Proof2.KernelAtCounts.withKernel")
    if CONSUMER not in a1:
        fail("machineObservationLawAtCounts does not reference withKernel: A is not consumed at declaration grain")
    # ... and the stated likelihood is the counted kernel's tokenLikelihood.
    a2 = used_by("DarkTower.WarMachine.TokenObservation",
                 "DarkTower.WarMachine.TokenObservation.tokenLikelihood")
    if LIKELIHOOD_DECL not in a2:
        fail("withKernel_likelihood does not reference tokenLikelihood: the counted likelihood is not stated")

    # 2. Negative control (rejects import-only satisfaction): machineObservationLaw
    # transitively imports TokenObservation (via ObservationProcess) but must NOT
    # reference either the kernel or the likelihood -- a bare import is not a use.
    import_only_rejected = PLAIN_LAW not in a1 and PLAIN_LAW not in a2
    if PLAIN_LAW in a1:
        fail("negative control failed: machineObservationLaw references withKernel")
    if PLAIN_LAW in a2:
        fail("negative control failed: machineObservationLaw references tokenLikelihood")

    # 3. B unbound, as a recorded fact: nothing in the module references the
    # cascade-grain B kernel. If this ever fails, the operator ruling has landed
    # and this checker (and the join) must be revisited, not silently passed.
    b_users = used_by("DarkTower.WarMachine.Proof2.CoApplicationAtMachine",
                      "DarkTower.WarMachine.Proof2.CoApplicationAtMachine.machineCoApplyKernelAtObservedInterpretation")
    b_bound = bool(b_users)

    assertion = {
        "consumer": CONSUMER,
        "a_consumes": [KERNEL, TOKEN_LIKELIHOOD],
        "negative-control": PLAIN_LAW,
        "b-bound": b_bound,
        "b-kernel": B_KERNEL,
        "verdict": "a-bound-b-open",
    }
    cert_id = "r2-lean-join-cert-" + hashlib.sha256(
        json.dumps(assertion, sort_keys=True).encode()).hexdigest()[:16]
    cert = {
        "id": cert_id,
        "assertion": assertion,
        "b-users-if-bound": b_users,
        "checked": {
            "ilean-fresh": os.path.getmtime(ILEAN) >= os.path.getmtime(SOURCE),
            "a-declaration-grain": CONSUMER in a1 and LIKELIHOOD_DECL in a2,
            "negative-control-rejected-import-only": import_only_rejected,
            "b-unbound": not b_bound,
        },
        "note": "The R4->R2 join is NOT closed: A is bound at declaration grain "
                "(machineObservationLawAtCounts at withKernel, whose likelihood is "
                "tokenLikelihood at the counted rates); B stays unbound pending the "
                "operator ruling on which kernel is the machine's B "
                "(wm-joins/half-made-joins.md Group 1 B, wm-joins/brief-B.md).",
    }
    os.makedirs(os.path.dirname(OUT), exist_ok=True)
    with open(OUT, "w") as f:
        json.dump(cert, f, indent=2)
    print(json.dumps(cert["assertion"]))
    print("certificate: %s (%s)" % (cert_id, OUT))
    # B bound would mean the ruling landed and this run is stale, not a pass.
    if b_bound:
        fail("B appears bound (%s); the checker predates the ruling -- revisit" % b_users)
    sys.exit(0)


if __name__ == "__main__":
    main()
