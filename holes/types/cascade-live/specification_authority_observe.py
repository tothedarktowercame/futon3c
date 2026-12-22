#!/usr/bin/env python3
"""Project each layer's declared specification authority into Hazel.

This is a harness policy boundary: it refuses conformance verdicts for a
layer whose contract has not been accepted. It does not infer a Triangle
Cubed specification from War Machine or FUTON data.
"""

import argparse
import hashlib
import json
from pathlib import Path
import sys


parser = argparse.ArgumentParser()
parser.add_argument("--manifest", default=str(Path(__file__).with_name("specification-authorities.json")))
args = parser.parse_args()
path = Path(args.manifest)
raw = path.read_bytes()
manifest = json.loads(raw)

if manifest.get("schema") != "hazel/specification-authorities-v1":
    raise SystemExit("refused: wrong authority-manifest schema")
layers = manifest.get("layers")
if not isinstance(layers, list) or {row.get("id") for row in layers} != {
    "war-machine", "futon", "triangle-cubed"
}:
    raise SystemExit("refused: the three specification layers are not declared exactly once")

accepted_contract_states = {"existing", "accepted"}
conformance_verdicts = {"satisfied", "partial", "violated"}
participant_evidence = None
use_case_research = None
dialogue_register = None


def sha256_file(candidate):
    return hashlib.sha256(candidate.read_bytes()).hexdigest()


def validate_case_study_certificate(row):
    raw_cert = row.get("promotion-certificate")
    if not raw_cert:
        raise SystemExit("refused: case-study-certificate-required")
    cert_path = path.with_name(raw_cert)
    try:
        cert = json.loads(cert_path.read_text())
    except (OSError, ValueError):
        raise SystemExit("refused: case-study-certificate-missing-or-malformed")
    if cert.get("schema") != "hazel/case-study-certificate-v1" or not cert.get("promotion/id"):
        raise SystemExit("refused: case-study-certificate-wrong-type")
    resolved = {}
    for witness in ("deployment-deposit", "outcome-seal"):
        ref = cert.get(witness)
        if not isinstance(ref, dict) or not ref.get("path") or not ref.get("sha256"):
            raise SystemExit(f"refused: case-study-{witness}-missing")
        artifact = cert_path.with_name(ref["path"])
        if not artifact.is_file() or sha256_file(artifact) != ref["sha256"]:
            raise SystemExit(f"refused: case-study-{witness}-hash-mismatch")
        resolved[witness] = ref["sha256"]
    review = cert.get("independent-review")
    if not isinstance(review, dict):
        raise SystemExit("refused: case-study-independent-review-missing")
    if not review.get("reviewer") or review.get("reviewer") == review.get("implementer"):
        raise SystemExit("refused: case-study-reviewer-is-implementer")
    if review.get("deposit-sha256") != resolved["deployment-deposit"] \
            or review.get("outcome-sha256") != resolved["outcome-seal"] \
            or not review.get("verdict"):
        raise SystemExit("refused: case-study-review-does-not-bind-evidence")
    consent = cert.get("participant-consent")
    if not isinstance(consent, dict) or not consent.get("participant") \
            or not consent.get("scope") or not consent.get("recorded-at"):
        raise SystemExit("refused: case-study-participant-consent-missing")
    return cert


for row in layers:
    contract_state = row.get("contract-state")
    status = row.get("current-status")
    if status in conformance_verdicts and contract_state not in accepted_contract_states | {"emerging"}:
        raise SystemExit(
            f"refused: {row.get('id')} is {status} without an accepted or emerging contract")
    if row.get("id") == "triangle-cubed":
        role = row.get("layer-role")
        if role not in {"use-case", "case-study"}:
            raise SystemExit("refused: Triangle Cubed role is neither use-case nor case-study")
        if role == "case-study":
            validate_case_study_certificate(row)
        if row.get("specification-authority") != "participant-recognised-contracts":
            raise SystemExit("refused: Triangle Cubed authority was inherited from another layer")
        research_path = path.with_name(row.get("research-model", ""))
        try:
            use_case_research = json.loads(research_path.read_text())
        except (OSError, ValueError):
            raise SystemExit("refused: Triangle Cubed use-case research is missing or malformed")
        if use_case_research.get("schema") != "hazel/use-case-research-v1" \
                or use_case_research.get("model-authority") != "futon-side-research" \
                or use_case_research.get("standing") != "proposal-for-inquiry-not-triangle-cubed-specification":
            raise SystemExit("refused: use-case research claims specification authority")
        allowed_research_states = {"source-stated", "research-hypothesis", "open-question"}
        claims = list(use_case_research.get("hierarchy") or []) \
            + list(use_case_research.get("aif-correspondences") or [])
        if not claims or any(claim.get("status") not in allowed_research_states for claim in claims):
            raise SystemExit("refused: use-case research contains an untyped or authoritative claim")
        dialogue_path = research_path.with_name(use_case_research.get("dialogue-register", ""))
        try:
            dialogue_register = json.loads(dialogue_path.read_text())
        except (OSError, ValueError):
            raise SystemExit("refused: multiparty dialogue register is missing or malformed")
        if dialogue_register.get("schema") != "hazel/multiparty-use-case-dialogue-v1" \
                or dialogue_register.get("standing") != "research-dialogue-not-consensus":
            raise SystemExit("refused: dialogue register claims consensus or has the wrong type")
        projection_policy = dialogue_register.get("projection-policy") or {}
        if projection_policy.get("hazel-exposes") != "aggregate-counts-only" \
                or int(projection_policy.get("minimum-interviews-for-stance-ratio", 0)) < 3:
            raise SystemExit("refused: dialogue projection exposes identities or an unsafe small-cohort ratio")
        for participant in dialogue_register.get("participants") or []:
            if participant.get("record-state") not in {"direct-statement", "reported-participation"} \
                    or not participant.get("evidence"):
                raise SystemExit("refused: dialogue participant lacks an attributable record state")
        for cohort in dialogue_register.get("planned-interview-cohorts") or []:
            if cohort.get("record-state") != "planned":
                raise SystemExit("refused: interview cohort counted as observed without interview records")
        if contract_state == "participant-intent-recorded":
            expected_status = "evidence-certified" if role == "case-study" else "intent-confirmed"
            if status != expected_status:
                raise SystemExit("refused: participant intent given a conformance verdict")
            evidence_path = path.with_name(row.get("evidence", ""))
            try:
                participant_evidence = json.loads(evidence_path.read_text())
            except (OSError, ValueError):
                raise SystemExit("refused: participant-intent evidence is missing or malformed")
            if participant_evidence.get("schema") != "hazel/participant-evidence-v1" \
                    or participant_evidence.get("kind") != "adoption-intent" \
                    or participant_evidence.get("role") != "use-case" \
                    or participant_evidence.get("organisation") != "Triangle Cubed" \
                    or not participant_evidence.get("excerpt"):
                raise SystemExit("refused: participant-intent evidence has the wrong type")
        elif contract_state == "unelicited" and status != "unelicited":
            raise SystemExit("refused: unelicited Triangle Cubed contract given a conformance verdict")

certificate = {
    "certificate/type": "hazel/specification-authority-projection-v1",
    "manifest": str(path),
    "manifest-sha256": hashlib.sha256(raw).hexdigest(),
    "layers": [{key: row.get(key) for key in (
        "id", "layer-role", "specification-authority", "contract-state",
        "current-status", "next-hole") if row.get(key) is not None} for row in layers],
    "negative-control-rule": "no-conformance-verdict-before-contract",
    "case-study-promotion-rule": "hashed-deployment-and-outcome-plus-independent-review-and-consent",
    "participant-evidence-summary": {
        "kind": (participant_evidence or {}).get("kind"),
        "organisation": (participant_evidence or {}).get("organisation"),
        "identity-withheld": True,
        "quotation-withheld": True,
    },
    "use-case-research": use_case_research,
    "dialogue-summary": {
        "participants-recorded": len((dialogue_register or {}).get("participants", [])),
        "direct-statements": sum(1 for row in (dialogue_register or {}).get("participants", [])
                                 if row.get("record-state") == "direct-statement"),
        "reported-participation": sum(1 for row in (dialogue_register or {}).get("participants", [])
                                      if row.get("record-state") == "reported-participation"),
        "completed-interviews": 0,
        "planned-cohorts": len((dialogue_register or {}).get("planned-interview-cohorts", [])),
        "stance-summary": "insufficient-cohort-for-stance-summary",
        "projection": "aggregate-counts-only",
    },
}
print(json.dumps(certificate, ensure_ascii=False, sort_keys=True), file=sys.stderr)


def hs(value):
    return json.dumps(str(value), ensure_ascii=False)


rows = []
for row in layers:
    rows.append("(" + ", ".join([
        hs(row["id"]),
        hs(row.get("layer-role", "specification-layer")),
        hs(row["specification-authority"]),
        hs(row["contract-state"]),
        hs(row["current-status"]),
        hs(row.get("next-hole", "none")),
    ]) + ")")
print("let specification_layers = (" + ", ".join(rows) + ") in")
print("let no_verdict_before_contract = true in")
print("let participant_intent_is_not_a_contract = true in")
research_claims = (use_case_research or {}).get("hierarchy", []) + (use_case_research or {}).get("aif-correspondences", [])
research_open = sum(1 for claim in research_claims if claim.get("status") == "open-question")
research_hypotheses = sum(1 for claim in research_claims if claim.get("status") == "research-hypothesis")
print(f"let use_case_research = (\"futon-side-research\", {research_open}, {research_hypotheses}, \"not-the-triangle-cubed-specification\") in")
dialogue_participants = len((dialogue_register or {}).get("participants", []))
planned_cohorts = len((dialogue_register or {}).get("planned-interview-cohorts", []))
direct_statements = sum(1 for row in (dialogue_register or {}).get("participants", []) if row.get("record-state") == "direct-statement")
reported_participation = dialogue_participants - direct_statements
print(f"let multiparty_dialogue = ({dialogue_participants}, {direct_statements}, {reported_participation}, 0, {planned_cohorts}, \"aggregate-counts-only\", \"insufficient-cohort-for-stance-summary\") in")
print("(specification_layers, no_verdict_before_contract, participant_intent_is_not_a_contract, use_case_research, multiparty_dialogue, \"layer-authority-not-inherited\")")
