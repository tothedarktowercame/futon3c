#!/usr/bin/env python3
"""M-winged-serpent pilot, job P2: counts, alternatives, the evidence test.

Reads the FROZEN P1 tables (ratings-frozen-2027-01-02.jsonl and
redirect-pairs-frozen-2027-01-02.jsonl) and tests three reductions of the
pattern-library rating structure, following
~/storage/c67/pilot/EVIDENCE-COMPARISON.md exactly:

  (a) a family is uninformative   -- Lean deltaF, formula "deltaF"
  (b) two families received alike -- separate vs shared, closed form
  (c) rejecting p goes with applying q next -- separate vs shared,
      supported when SEPARATE wins (deltaF > +THRESHOLD)

TRAIN rows only (occasion.at < CUT). Held-out rows are never read into any
count; train_rows() is the single gate and has a test. Stdlib only.

Outputs under ~/storage/claude-1/pilot/reduction/:
  results.jsonl, REDUCTIONS.md, settings.json
"""

import json
import math
import os
from collections import Counter, defaultdict

# Settings, provisional, each defined once and printed in the output.
THRESHOLD = 3                 # strict: accept at dF < -3; for (c) at dF > +3
STARTING_COUNTS = [1, 0.25]   # every dF reported at both
MIN_PAIR_SEEN = 3             # (c): test only pairs seen at least this often
MIN_FAMILY = 10               # families below this are not tested at all
CUT = "2026-12-29T00:00:00Z"  # train = occasion.at < CUT

PILOT_DIR = os.path.expanduser("~/storage/claude-1/pilot")
RATINGS = os.path.join(PILOT_DIR, "ratings-frozen-2027-01-02.jsonl")
PAIRS = os.path.join(PILOT_DIR, "redirect-pairs-frozen-2027-01-02.jsonl")
OUT_DIR = os.path.join(PILOT_DIR, "reduction")

AGENT_OUTCOMES = ["applied", "adapted", "rejected", "obvious"]
JOE_CLASSES = ["approve", "problem", "other"]
PROBLEM_INTENTS = {"report-problem", "disagree", "redirect"}


# --- the formula (EVIDENCE-COMPARISON.md section 1) ------------------------

def logBeta(a):
    return sum(math.lgamma(x) for x in a) - math.lgamma(sum(a))


def reduced_posterior(post, reduced, prior):
    return [p + r - q for p, r, q in zip(post, reduced, prior)]


def deltaF(post, reduced, prior):
    """Thesis 7.2 / Lean deltaF. None when the reduced posterior has a
    non-positive entry (the alternative is then not tested)."""
    rp = reduced_posterior(post, reduced, prior)
    if any(x <= 0 for x in rp):
        return None
    return (logBeta(post) + logBeta(reduced) - logBeta(prior)
            - logBeta(rp))


def separate_vs_shared(a, n1, n2):
    """(b) and (c): two columns, separate parameters vs one shared.
    ln E_separate - ln E_shared; below 0 favours the merge (b), above
    +THRESHOLD supports the edge (c). NOT the Lean's deltaF."""
    return ((logBeta([x + y for x, y in zip(a, n1)]) - logBeta(a))
            + (logBeta([x + y for x, y in zip(a, n2)]) - logBeta(a))
            - (logBeta([x + y + z for x, y, z in zip(a, n1, n2)])
               - logBeta(a)))


# --- data ------------------------------------------------------------------

def train_rows(path):
    """The only door to the ratings table. Held-out rows are never read
    into a count: they are dropped here, and the drop is counted."""
    train, dropped = [], 0
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            row = json.loads(line)
            if row["occasion"]["at"] < CUT:
                train.append(row)
            else:
                dropped += 1
    return train, dropped


def agent_line(row):
    for j in row["judged"]:
        if j["channel"] == "agent-line":
            return j
    return None


def joe_class(row):
    """None when the row has no next-turn entry (no reading, not a
    failure); else approve / problem / other from its intents."""
    for j in row["judged"]:
        if j["channel"] == "next-turn":
            intents = set(j.get("intents") or [])
            if intents & PROBLEM_INTENTS:
                return "problem"
            if "approve" in intents:
                return "approve"
            return "other"
    return None


def channel_outcome(row, channel):
    al = agent_line(row)
    if al is None:
        return None
    if channel == "agent":
        return al["outcome"]
    jc = joe_class(row)
    if jc is None:
        return None
    return "%s x %s" % (al["outcome"], jc)


def outcome_space(channel):
    if channel == "agent":
        return list(AGENT_OUTCOMES)
    return ["%s x %s" % (o, j) for o in AGENT_OUTCOMES for j in JOE_CLASSES]


def family_counts(rows, channel):
    """family -> Counter over the channel's outcome space."""
    counts = defaultdict(Counter)
    for row in rows:
        oc = channel_outcome(row, channel)
        if oc is not None:
            counts[row["family"]][oc] += 1
    return counts


def column(counter, space):
    return [counter.get(o, 0) for o in space]


# --- the three alternatives -------------------------------------------------

def test_uninformative(counts, space, channel, starting):
    """(a) each family with >= MIN_FAMILY ratings against a tight prior at
    the average profile of all other families; K = number of ratings
    outside the family."""
    total = sum(sum(c.values()) for c in counts.values())
    pooled = Counter()
    for c in counts.values():
        pooled.update(c)
    rows_out, tested, too_small = [], [], []
    for fam in sorted(counts):
        n = sum(counts[fam].values())
        if n < MIN_FAMILY:
            too_small.append({"family": fam, "ratings": n})
            continue
        K = total - n
        others = column(pooled - counts[fam], space)
        s = sum(others)
        reduced = [K * (x / s if s else 0.0) for x in others]
        prior = [starting] * len(space)
        post = [starting + x for x in column(counts[fam], space)]
        dF = deltaF(post, reduced, prior)
        rows_out.append({
            "alternative": "uninformative",
            "states": fam,
            "channel": channel,
            "starting_count": starting,
            "counts": {"prior": prior, "data": column(counts[fam], space),
                       "reduced": [round(x, 4) for x in reduced], "K": K},
            "formula": "deltaF",
            "deltaF": None if dF is None else round(dF, 4),
            "accepted": None if dF is None else dF < -THRESHOLD,
        })
        tested.append(fam)
    return rows_out, tested, too_small


def test_received_alike(counts, space, channel, starting, big):
    """(b) each pair of families both >= MIN_FAMILY: separate vs shared."""
    rows_out = []
    for i in range(len(big)):
        for j in range(i + 1, len(big)):
            f1, f2 = big[i], big[j]
            a = [starting] * len(space)
            n1 = column(counts[f1], space)
            n2 = column(counts[f2], space)
            dF = separate_vs_shared(a, n1, n2)
            rows_out.append({
                "alternative": "received-alike",
                "states": [f1, f2],
                "channel": channel,
                "starting_count": starting,
                "counts": {f1: n1, f2: n2},
                "formula": "separate-vs-shared",
                "deltaF": round(dF, 4),
                "accepted": dF < -THRESHOLD,
            })
    return rows_out


def redirect_counts(pairs, rows, grain):
    """(c) per pair (p, q) at the given grain: n_pq, Np (rejections of p),
    Mq (applied+adapted of q), T (train ratings)."""
    key = ("p", "q") if grain == "pattern" else ("p_family", "q_family")
    n_pq = Counter((p[key[0]], p[key[1]]) for p in pairs)
    rej = Counter()
    app = Counter()
    for row in rows:
        al = agent_line(row)
        g = row["rated"] if grain == "pattern" else row["family"]
        if al["outcome"] == "rejected":
            rej[g] += 1
        elif al["outcome"] in ("applied", "adapted"):
            app[g] += 1
    return n_pq, rej, app, len(rows)


def test_redirects(pairs, rows, grain, channel, starting):
    """(c) separate vs shared on two 2-outcome columns; supported when
    SEPARATE wins (deltaF > +THRESHOLD). The channel argument is kept for
    a uniform result row; (c) uses the agent-line outcomes only, since a
    redirect is defined on the agent's rejected/applied verdicts."""
    n_pq, rej, app, T = redirect_counts(pairs, rows, grain)
    tested, rare = [], []
    for (p, q), n in sorted(n_pq.items()):
        Np, Mq = rej.get(p, 0), app.get(q, 0)
        col1 = [n, Np - n]
        col2 = [Mq - n, (T - Np) - (Mq - n)]
        dF = None
        if min(col1 + col2) >= 0:
            dF = separate_vs_shared([starting, starting], col1, col2)
        row = {
            "alternative": "redirected-to",
            "grain": grain,
            "states": [p, q],
            "channel": channel,
            "starting_count": starting,
            "seen": n,
            "counts": {"after_p_rejected": col1, "otherwise": col2},
            "formula": "separate-vs-shared",
            "deltaF": None if dF is None else round(dF, 4),
            "accepted": None if dF is None else dF > THRESHOLD,
        }
        (tested if n >= MIN_PAIR_SEEN else rare).append(row)
    return tested, rare


# --- report ------------------------------------------------------------------

def md_table(rows, cols):
    if not rows:
        return "_(none)_\n"
    out = ["| " + " | ".join(cols) + " |",
           "|" + "---|" * len(cols)]
    for r in rows:
        out.append("| " + " | ".join(str(r.get(c, "")) for c in cols) + " |")
    return "\n".join(out) + "\n"


def main(ratings_path=RATINGS, pairs_path=PAIRS, out_dir=OUT_DIR):
    train, dropped = train_rows(ratings_path)
    with open(pairs_path, encoding="utf-8") as fh:
        all_pairs = [json.loads(l) for l in fh if l.strip()]
    # pairs are derived from turns; keep only pairs whose rejecting turn is
    # a train turn. The pairs file has no `at`; re-derive membership from
    # train rows: a pair is train iff its from_turn is a train turn.
    train_turns = {(r["occasion"]["session"], r["occasion"]["turn"])
                   for r in train}
    pairs = [p for p in all_pairs
             if (p["session"], p["from_turn"]) in train_turns]

    settings = {
        "THRESHOLD": THRESHOLD,
        "STARTING_COUNTS": STARTING_COUNTS,
        "MIN_PAIR_SEEN": MIN_PAIR_SEEN,
        "MIN_FAMILY": MIN_FAMILY,
        "CUT": CUT,
        "note": "all provisional; (b) needs about 60 ratings a side to "
                "pass at starting count 1",
        "train_rows": len(train),
        "heldout_rows_never_read": dropped,
        "train_pairs": len(pairs),
    }

    results = []
    sections = []
    headline = []
    for channel in ("agent", "agent+joe"):
        used = sum(1 for r in train if channel_outcome(r, channel) is not None)
        counts = family_counts(train, channel)
        space = outcome_space(channel)
        big = sorted(f for f in counts
                     if sum(counts[f].values()) >= MIN_FAMILY)
        headline.append({
            "channel": channel, "rows_used": used,
            "families_tested": len(big), "families_total": len(counts)})

        for sc in STARTING_COUNTS:
            a_rows, tested, too_small = test_uninformative(
                counts, space, channel, sc)
            b_rows = test_received_alike(counts, space, channel, sc, big)
            results.extend(a_rows)
            results.extend(b_rows)
            sections.append((channel, sc, "a", a_rows, tested, too_small))
            sections.append((channel, sc, "b", b_rows, tested, []))

        for sc in STARTING_COUNTS:
            for grain in ("pattern", "family"):
                t_rows, rare = test_redirects(pairs, train, grain,
                                              channel, sc)
                results.extend(t_rows)
                results.extend(rare)
                sections.append((channel, sc, "c-" + grain, t_rows,
                                 [r["states"] for r in t_rows], rare))

    os.makedirs(out_dir, exist_ok=True)
    with open(os.path.join(out_dir, "results.jsonl"), "w") as fh:
        for r in results:
            fh.write(json.dumps(r, ensure_ascii=False) + "\n")
    with open(os.path.join(out_dir, "settings.json"), "w") as fh:
        json.dump(settings, fh, indent=1)

    # REDUCTIONS.md
    L = []
    L.append("# Pilot reductions (P2) — train rows only, cut %s\n" % CUT)
    L.append("Settings: THRESHOLD=%d (strict), STARTING_COUNTS=%s, "
             "MIN_PAIR_SEEN=%d, MIN_FAMILY=%d, K(a)=ratings outside the "
             "family. All provisional.\n"
             % (THRESHOLD, STARTING_COUNTS, MIN_PAIR_SEEN, MIN_FAMILY))
    for h in headline:
        L.append("- channel `%s`: %d train rows used; %d of %d families "
                 "had >= %d ratings and were tested."
                 % (h["channel"], h["rows_used"], h["families_tested"],
                    h["families_total"], MIN_FAMILY))
    L.append("\n(b) note: a merge needs about 60 ratings a side at starting "
             "count 1 (constructed case: 30 a side gives -2.82, not "
             "accepted).\n")

    def flat(kind=None, tested_only=True):
        return [r for r in results
                if (kind is None or r["alternative"] == kind)
                and (not tested_only
                     or r.get("seen", MIN_PAIR_SEEN) >= MIN_PAIR_SEEN)]

    acc = [r for r in flat() if r["accepted"] is True]
    nott = [r for r in flat() if r["accepted"] is False]
    untested = [r for r in flat() if r["accepted"] is None]
    L.append("\n## Headline\n")
    for kind in ("uninformative", "received-alike", "redirected-to"):
        ks = [r for r in flat(kind) if r.get("seen", MIN_PAIR_SEEN)
              >= MIN_PAIR_SEEN]
        for ch in ("agent", "agent+joe"):
            kc = [r for r in ks if r["channel"] == ch]
            na = sum(1 for r in kc if r["accepted"] is True)
            L.append("- %s / %s: %d tested, %d accepted"
                     % (kind, ch, len(kc), na))
    L.append("\n## Accepted reductions\n")
    L.append(md_table(acc, ["alternative", "states", "channel",
                            "starting_count", "formula", "deltaF"]))
    L.append("\n## Tested, not accepted\n")
    L.append(md_table(nott, ["alternative", "states", "channel",
                             "starting_count", "formula", "deltaF"]))
    if untested:
        L.append("\n## Not tested (reduced posterior not positive)\n")
        L.append(md_table(untested, ["alternative", "states", "channel",
                                     "starting_count", "counts"]))
    L.append("\n## Families too small to test (< %d train ratings)\n"
             % MIN_FAMILY)
    seen_small = set()
    for ch, sc, kind, rows_, tested_, small in sections:
        if kind == "a":
            for s in small:
                key = (ch, s["family"])
                if key not in seen_small:
                    seen_small.add(key)
                    L.append("- %s / %s: %d" % (ch, s["family"], s["ratings"]))
    L.append("\n## (c) redirect pairs, tested (seen >= %d)\n" % MIN_PAIR_SEEN)
    ct = [r for r in flat("redirected-to", tested_only=False)
          if r["seen"] >= MIN_PAIR_SEEN]
    L.append(md_table(ct, ["grain", "states", "channel", "starting_count",
                           "seen", "deltaF", "accepted"]))
    L.append("\n## (c) not accepted (seen fewer than %d times; the ΔF is "
             "shown, the pair is excluded whatever its sign)\n"
             % MIN_PAIR_SEEN)
    cr = [r for r in flat("redirected-to", tested_only=False)
          if r["seen"] < MIN_PAIR_SEEN]
    L.append(md_table(cr, ["grain", "states", "channel", "starting_count",
                           "seen", "deltaF"]))
    with open(os.path.join(out_dir, "REDUCTIONS.md"), "w") as fh:
        fh.write("\n".join(L) + "\n")

    print(json.dumps({"settings": settings, "headline": headline,
                      "accepted": len(acc), "tested_not_accepted": len(nott),
                      "not_tested": len(untested)},
                     indent=1, sort_keys=True))


if __name__ == "__main__":
    main()
