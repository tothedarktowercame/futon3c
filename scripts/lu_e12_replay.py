#!/usr/bin/env python3
"""Read-only E12 replay using the existing MiniLM situation sidecar.

Run with futon3a's Python, e.g. ../futon3a/.venv/bin/python scripts/lu_e12_replay.py.
Outputs counts and per-turn scores, not operator text. Never calls the live
store or appends to the index. Keep HF_HUB_OFFLINE=1 for a cached model.
"""

import argparse
from collections import Counter, defaultdict
from datetime import datetime
import hashlib
import json
from pathlib import Path

import numpy as np

import lu_situations as lu

K = 10
MIN_COS = 0.35
# Same calibration as lu-memory/read-defaults for verdicts. E12 specifies the
# sign, not the magnitude, for use evidence: test a symmetric unit contribution.
VERDICT = {"occurrence": 1.0, "partial": 0.5, "void": -0.5}
USE = {"applied": 1.0, "adapted": 1.0, "rejected": -1.0}


def clock(value):
    try:
        return datetime.fromisoformat(value.replace("Z", "+00:00")).timestamp()
    except (AttributeError, ValueError):
        return None


def situation_id(record_id, pattern, at):
    return "e-lu-" + hashlib.sha256(f"{record_id}\n{pattern}\n{at}".encode()).hexdigest()[:20]


def scan(root):
    targets, verdicts = [], {}
    for file in sorted(root.glob("turn-*.json")):
        if file.name.endswith(".analysis.json"):
            continue
        try:
            row = json.loads(file.read_text())
        except (OSError, ValueError):
            continue
        if not isinstance(row, dict) or row.get("origin") != "operator":
            continue
        created = clock(row.get("created_at"))
        if created is None:
            continue
        receipt = row.get("lu_memory") or {}
        decision = row.get("pattern_verdicts") or {}
        receipt_at, decision_at = clock(receipt.get("at")), clock(decision.get("at"))
        # A conservative cutoff: a verdict needs a write receipt, not only a
        # turn timestamp. Match the sidecar's exact content-addressed id.
        if receipt_at is not None and decision_at is not None and created <= decision_at <= receipt_at:
            for v in decision.get("patterns") or []:
                pid, status = v.get("pattern"), v.get("status")
                if pid and status in VERDICT:
                    sid = situation_id(file.stem, pid, row.get("at") or row["created_at"])
                    # Reconstruct situation-evidence's text from the producer
                    # record. The live sidecar may have incomplete metadata.
                    ranked = (row.get("lu_ranked") or {}).get("ranked") or []
                    text = next((str(p.get("quote") or "").strip() for p in ranked
                                 if p.get("id") == pid), str(row.get("source_text") or ""))
                    if text.strip():
                        verdicts[sid] = (file.stem, pid, receipt_at, status, text)
        use = row.get("pattern_use") or {}
        settled = clock(use.get("at"))
        source = row.get("source_text")
        if (use.get("source") == "line" and use.get("outcome") in USE
                and use.get("rejection_kind") != "text" and use.get("pattern")
                and settled is not None and created <= settled
                and isinstance(source, str) and source.strip()):
            targets.append({"id": file.stem, "pattern": use["pattern"],
                            "outcome": use["outcome"], "created": created,
                            "settled": settled, "source": source,
                            "session": row.get("session_id")})
    return targets, verdicts


def score(rows, vectors, query, target):
    # Filter before top-k so excluded rows cannot occupy neighbour slots.
    similarities = vectors @ query
    eligible = [i for i, row in enumerate(rows)
                if row[0] != target["id"] and row[2] < target["created"]
                and similarities[i] >= MIN_COS]
    nearest = sorted(eligible, key=lambda i: -similarities[i])[:K]
    value = sum(round(float(similarities[i]), 4) * rows[i][3]
                for i in nearest if rows[i][1] == target["pattern"])
    return value, len(nearest), sum(rows[i][4] == "use" for i in nearest), sum(
        rows[i][4] == "use" and rows[i][1] == target["pattern"] for i in nearest)


def indexed_verdicts(verdicts, state):
    """Date stored vectors only with receipts that agree on the verdict."""
    entries = state["situations"]
    ids = state["ids"]
    if ids != [row["id"] for row in entries] or len(ids) != len(set(ids)) or len(ids) != len(state["vectors"]):
        raise ValueError("situation sidecar is inconsistent; retry against a stable copy")
    accepted, positions, conflicts = [], [], 0
    for i, row in enumerate(entries):
        if not (isinstance(row.get("record"), str) and lu.TURN_RECORD_ID.fullmatch(row["record"])
                and row.get("pattern") and row.get("status") in VERDICT):
            raise ValueError(f"invalid indexed verdict metadata for {row['id']}")
        archive = verdicts.get(row["id"])
        if archive is None:
            continue
        if (row["record"], row["pattern"]) != archive[:2]:
            raise ValueError(f"indexed verdict identity disagrees with archive for {row['id']}")
        if row["status"] != archive[3]:
            # The receipt cannot certify when the other status was visible.
            conflicts += 1
            continue
        accepted.append(archive)
        positions.append(i)
    return accepted, state["vectors"][positions], conflicts


def replay(targets, verdicts, state, model, *, reconstruct=False):
    if reconstruct:
        # Historical fallback for the corrupt, metadata-less snapshot only.
        archived = [verdicts[sid] for sid in dict.fromkeys(state["ids"]) if sid in verdicts]
        base_vecs, conflicts = None, None
    else:
        archived, base_vecs, conflicts = indexed_verdicts(verdicts, state)
    if not archived:
        raise ValueError("no receipt-backed verdicts joined the situation snapshot")
    base = [(*row[:3], VERDICT[row[3]], "verdict") for row in archived]
    # A use describes the turn where the pattern was shown, not the earlier
    # turn whose quote may have produced the pattern. Obvious is zero/no row.
    feedback = [(t["id"], t["pattern"], t["settled"], USE[t["outcome"]], "use")
                for t in targets]
    texts = ([row[4] for row in archived] if reconstruct else []) + [t["source"] for t in targets]
    unique = {text: i for i, text in enumerate(dict.fromkeys(texts))}
    vectors = model.encode(list(unique))
    encoded = vectors[[unique[text] for text in texts]]
    if reconstruct:
        base_vecs, queries = encoded[:len(base)], encoded[len(base):]
    else:
        queries = encoded
    aug_vecs = np.concatenate([base_vecs, queries])
    augmented = base + feedback
    results = []
    for t, q in zip(targets, queries):
        old, n_old, _, _ = score(base, base_vecs, q, t)
        new, n_new, n_feedback, n_same = score(augmented, aug_vecs, q, t)
        results.append({**{k: t[k] for k in ("id", "pattern", "outcome", "session")},
                        "verdict_score": round(old, 6), "e12_score": round(new, 6),
                        "verdict_near": n_old, "e12_near": n_new,
                        "use_near": n_feedback, "same_pattern_use_near": n_same})
    return results, len(base), conflicts


def summary(results):
    by = defaultdict(Counter)
    for r in results:
        label = "rejected" if r["outcome"] == "rejected" else "used"
        old = r["verdict_near"] >= 3 and r["verdict_score"] < 0
        new = r["e12_near"] >= 3 and r["e12_score"] < 0
        c = by[label]
        for key, yes in {"targets": True, "verdict_only_negative": old,
                         "feedback_negative": new, "newly_negative": new and not old,
                         "no_longer_negative": old and not new,
                         "feedback_in_neighbours": r["use_near"] > 0,
                         "same_pattern_feedback": r["same_pattern_use_near"] > 0,
                         "insufficient_neighbours": r["e12_near"] < 3}.items():
            c[key] += int(yes)
    return by


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--turn-dir", type=Path,
                        default=Path.home() / ".emacs-graph/session-turn-analysis")
    parser.add_argument("--sidecar", default=lu.sidecar_dir(lu.DEFAULT_MODEL))
    parser.add_argument("--pilot-session-prefix", default="b3a54669")
    parser.add_argument("--reconstruct-verdict-vectors", action="store_true",
                        help="repeat the original archive-only diagnostic for a corrupt index")
    args = parser.parse_args()
    targets, verdicts = scan(args.turn_dir)
    meta_path = Path(args.sidecar) / "meta.json"
    metadata = meta_path.read_bytes()
    state = lu.load_sidecar(args.sidecar)
    if not targets or state is None:
        parser.error("need settled targets and the existing situation sidecar")
    if metadata != meta_path.read_bytes() or len(state["ids"]) != json.loads(metadata)["situations"]:
        parser.error("situation sidecar changed during read; retry against a stable copy")
    results, joined, conflicts = replay(targets, verdicts, state, lu.Model(lu.DEFAULT_MODEL),
                                       reconstruct=args.reconstruct_verdict_vectors)
    pilot = [r for r in results if str(r["session"]).startswith(args.pilot_session_prefix)]
    print(json.dumps({"index_rows": len(state["ids"]), "timestamped_verdict_rows": joined,
                      "index_built_at": json.loads(metadata)["built_at"],
                      "verdict_vectors": "reconstructed" if args.reconstruct_verdict_vectors else "indexed",
                      "status_conflicts_excluded": conflicts,
                      "all": summary(results), "pilot_session": summary(pilot), "rows": results},
                     indent=2, ensure_ascii=False))


if __name__ == "__main__":
    main()
