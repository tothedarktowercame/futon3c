#!/usr/bin/env python3
"""M-winged-serpent pilot, job P3: held-out comparison.

Scores three predictors (frozen, reduced, popularity) on the held-out
ratings of the frozen P1 table, per channel (agent; agent+joe) at both
starting counts, and compares them with a paired bootstrap.

Reads (never regenerates):
  ~/storage/claude-1/pilot/ratings-frozen-2027-01-02.jsonl
  ~/storage/claude-1/pilot/reduction/results.jsonl

Held-out window: CUT <= occasion.at < LATE_CUT. Rows dated 2027-01-02 or
later are dropped at the door and counted, never scored (kept for a
second test later). Train is pilot_reduction.train_rows, unchanged.

Writes only under ~/storage/claude-1/pilot/heldout/.
Stdlib only.
"""

import json
import math
import os
import random
import sys
from collections import Counter, defaultdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pilot_reduction as pr

CUT = pr.CUT                          # 2026-12-29T00:00:00Z
LATE_CUT = "2027-01-02T00:00:00Z"     # dropped at the door from here on
BOOTSTRAP_N = 10000
BOOTSTRAP_SEED = 20270102

PILOT_DIR = os.path.expanduser("~/storage/claude-1/pilot")
RATINGS = os.path.join(PILOT_DIR, "ratings-frozen-2027-01-02.jsonl")
RESULTS = os.path.join(PILOT_DIR, "reduction", "results.jsonl")
OUT_DIR = os.path.join(PILOT_DIR, "heldout")


# --- data --------------------------------------------------------------------

def heldout_rows(path):
    """The only door to held-out rows. Rows at or after LATE_CUT are
    dropped here and counted; they reach no number."""
    rows, dropped_late = [], 0
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            row = json.loads(line)
            at = row["occasion"]["at"]
            if at >= LATE_CUT:
                dropped_late += 1
            elif at >= CUT:
                rows.append(row)
    return rows, dropped_late


def accepted_reductions(results_path, channel, starting_count):
    """P2's accepted (a) families and (b) pairs for one channel and
    starting count. (c) is ignored: nothing accepted, and its rows are
    redirect edges, not rating columns."""
    a_fams, b_pairs = set(), []
    with open(results_path, encoding="utf-8") as fh:
        for line in fh:
            r = json.loads(line)
            if r["channel"] != channel or r["accepted"] is not True:
                continue
            if float(r["starting_count"]) != float(starting_count):
                continue
            if r["alternative"] == "uninformative":
                a_fams.add(r["states"])
            elif r["alternative"] == "received-alike":
                b_pairs.append(tuple(r["states"]))
    return {"a": a_fams, "b": b_pairs}


def components(pairs):
    """Connected components of accepted (b) pairs (union-find)."""
    parent = {}

    def find(x):
        parent.setdefault(x, x)
        while parent[x] != x:
            parent[x] = parent[parent[x]]
            x = parent[x]
        return x

    for f1, f2 in pairs:
        parent[find(f1)] = find(f2)
    comps = defaultdict(set)
    for x in parent:
        comps[find(x)].add(x)
    return [sorted(c) for c in comps.values()]


# --- predictors ----------------------------------------------------------------

def train_family_counts(train, channel):
    counts = defaultdict(Counter)
    for row in train:
        oc = pr.channel_outcome(row, channel)
        if oc is not None:
            counts[row["family"]][oc] += 1
    return counts


def posterior_means(counts, space, starting_count, acc):
    """family -> posterior-mean probability list, for the reduced model.

    (b) first: pool each connected component of accepted pairs into one
    shared column (pooled counts + prior). Then (a): a component gets the
    Lean reducedPosterior (post + reduced - prior, reduced = K * average
    profile of everything outside the group, K = ratings outside) only
    when EVERY member family had an accepted uninformative row; a lone
    family with accepted (a) is a size-1 component, so the same rule
    covers it. Families in no accepted reduction keep post / sum.
    """
    n_out = len(space)
    total = sum(sum(c.values()) for c in counts.values())
    pooled_all = Counter()
    for c in counts.values():
        pooled_all.update(c)

    comps = components(acc["b"])
    comp_of = {}
    for comp in comps:
        for f in comp:
            comp_of[f] = comp
    groups = {tuple(comp) for comp in comps}
    for f in counts:
        if f not in comp_of:
            groups.add((f,))

    means = {}
    notes = {"components": sorted((list(g) for g in groups if len(g) > 1),
                                  key=lambda g: (-len(g), g)),
             "a_applied": [], "b_only": []}
    for group in groups:
        members = [f for f in group if f in counts]
        if not members:
            continue
        col = Counter()
        for f in members:
            col.update(counts[f])
        post = [starting_count + col.get(o, 0) for o in space]
        if all(f in acc["a"] for f in group):
            K = total - sum(col.values())
            others = pooled_all - col
            s = sum(others.values())
            reduced = [K * (others.get(o, 0) / s if s else 0.0)
                       for o in space]
            rp = pr.reduced_posterior(post, reduced,
                                      [starting_count] * n_out)
            if all(x > 0 for x in rp):
                post = rp
                notes["a_applied"].append(list(group))
            else:
                notes["b_only"].append(list(group))
        elif len(group) > 1:
            notes["b_only"].append(list(group))
        s = sum(post)
        mean = [x / s for x in post]
        for f in members:
            means[f] = mean
    return means, notes


def popularity_mean(counts, space, starting_count):
    col = Counter()
    for c in counts.values():
        col.update(c)
    post = [starting_count + col.get(o, 0) for o in space]
    s = sum(post)
    return [x / s for x in post]


def frozen_means(counts, space, starting_count):
    """family -> plain per-family Dirichlet posterior mean (no
    reductions)."""
    means = {}
    for f, c in counts.items():
        post = [starting_count + c.get(o, 0) for o in space]
        s = sum(post)
        means[f] = [x / s for x in post]
    return means


def score(rows, channel, fz, means, pop, space, starting_count):
    """Per-row (frozen, reduced, popularity) log probabilities."""
    idx = {o: i for i, o in enumerate(space)}
    prior_mean = [1.0 / len(space)] * len(space)
    scored = []
    for row in rows:
        oc = pr.channel_outcome(row, channel)
        if oc is None:
            continue
        i = idx[oc]
        scored.append({
            "family": row["family"],
            "outcome": oc,
            "frozen": math.log(fz.get(row["family"], prior_mean)[i]),
            "reduced": math.log(means.get(row["family"], prior_mean)[i]),
            "popularity": math.log(pop[i]),
        })
    return scored


def bootstrap(scored, n=BOOTSTRAP_N, seed=BOOTSTRAP_SEED):
    """Paired bootstrap over held-out rows for the three differences.
    Deterministic: seed stated."""
    rng = random.Random(seed)
    diffs = {"reduced-frozen": [r["reduced"] - r["frozen"] for r in scored],
             "reduced-popularity": [r["reduced"] - r["popularity"]
                                    for r in scored],
             "frozen-popularity": [r["frozen"] - r["popularity"]
                                   for r in scored]}
    out = {}
    m = len(scored)
    for name, d in diffs.items():
        means = []
        for _ in range(n):
            s = sum(d[rng.randrange(m)] for _ in range(m))
            means.append(s / m)
        means.sort()
        out[name] = {
            "mean": sum(d) / m,
            "ci95": [means[int(0.025 * n)], means[int(0.975 * n) - 1]],
            "share_gt0": sum(1 for x in means if x > 0) / n,
        }
    return out


# --- main ----------------------------------------------------------------------

def run(ratings_path=RATINGS, results_path=RESULTS, out_dir=OUT_DIR):
    train, _ = pr.train_rows(ratings_path)
    held, dropped_late = heldout_rows(ratings_path)
    joe_counts = Counter()
    for row in held:
        jc = pr.joe_class(row)
        joe_counts[jc if jc else "no reading"] += 1

    settings = {
        "CUT": CUT, "LATE_CUT": LATE_CUT,
        "STARTING_COUNTS": pr.STARTING_COUNTS,
        "BOOTSTRAP_N": BOOTSTRAP_N, "BOOTSTRAP_SEED": BOOTSTRAP_SEED,
        "train_rows": len(train),
        "heldout_rows_total": len(held),
        "late_rows_dropped_at_the_door": dropped_late,
        "rule_(a)_vs_(b)": "(b) pooling first; (a) on the pooled group "
                           "only when accepted for every member",
        "note_(c)": "no redirected-to edge accepted in P2; (c) changes "
                    "no predictor",
    }
    os.makedirs(out_dir, exist_ok=True)

    records = []
    md = ["# Held-out comparison (P3)\n",
          "Held-out window %s <= at < %s; %d late rows dropped at the "
          "door, never scored. Bootstrap: %d resamples, seed %d.\n"
          % (CUT, LATE_CUT, dropped_late, BOOTSTRAP_N, BOOTSTRAP_SEED),
          "## Mean log prob per held-out row\n",
          "| channel | starting count | predictor | rows | sum | mean |",
          "|---|---|---|---|---|---|"]
    boot_lines = ["\n## Paired bootstrap (per-row difference in mean log "
                  "prob; 95% interval; share > 0)\n",
                  "| channel | starting count | comparison | mean | "
                  "ci95 lo | ci95 hi | share > 0 |",
                  "|---|---|---|---|---|---|---|"]
    counts_lines = []

    for channel in ("agent", "agent+joe"):
        space = pr.outcome_space(channel)
        usable = [r for r in held
                  if pr.channel_outcome(r, channel) is not None]
        counts = train_family_counts(train, channel)
        no_train = sorted({r["family"] for r in usable} - set(counts))
        counts_lines.append(
            "- channel `%s`: %d held-out rows scored; families with no "
            "train rows: %s" % (channel, len(usable),
                                ", ".join(no_train) or "none"))
        for sc in pr.STARTING_COUNTS:
            acc = accepted_reductions(results_path, channel, sc)
            means, notes = posterior_means(counts, space, sc, acc)
            fz = frozen_means(counts, space, sc)
            pop = popularity_mean(counts, space, sc)
            scored = score(usable, channel, fz, means, pop, space, sc)
            sums = {k: sum(r[k] for r in scored)
                    for k in ("frozen", "reduced", "popularity")}
            for pred in ("frozen", "reduced", "popularity"):
                md.append("| %s | %s | %s | %d | %.4f | %.6f |"
                          % (channel, sc, pred, len(scored), sums[pred],
                             sums[pred] / len(scored) if scored else 0))
            boot = bootstrap(scored)
            for name, b in boot.items():
                boot_lines.append("| %s | %s | %s | %.6f | %.6f | %.6f "
                                  "| %.4f |"
                                  % (channel, sc, name, b["mean"],
                                     b["ci95"][0], b["ci95"][1],
                                     b["share_gt0"]))
            records.append({
                "channel": channel, "starting_count": sc,
                "rows": len(scored), "sums": sums,
                "bootstrap": boot,
                "accepted_a": sorted(acc["a"]),
                "accepted_b": [list(p) for p in acc["b"]],
                "components": notes["components"],
                "component_sizes": [len(c) for c in notes["components"]],
                "a_applied_to": notes["a_applied"],
                "b_only": notes["b_only"],
                "families_no_train": no_train,
                "scores": scored,
            })

    md += boot_lines
    md.append("\n## Counts\n")
    md.extend(counts_lines)
    md.append("- Joe readings on all %d held-out rows: %s"
              % (len(held), dict(joe_counts)))
    md.append("\n## (a)-vs-(b) rule\n")
    md.append(settings["rule_(a)_vs_(b)"] + ". " + settings["note_(c)"]
              + ".")
    for rec in records:
        md.append("- %s @ %s: %d accepted (b) component(s), sizes %s; "
                  "(a) applied to %s"
                  % (rec["channel"], rec["starting_count"],
                     len(rec["components"]), rec["component_sizes"],
                     rec["a_applied_to"] or "nothing"))

    with open(os.path.join(out_dir, "scores.jsonl"), "w") as fh:
        for rec in records:
            fh.write(json.dumps(rec, ensure_ascii=False) + "\n")
    with open(os.path.join(out_dir, "settings.json"), "w") as fh:
        json.dump(settings, fh, indent=1)
    with open(os.path.join(out_dir, "HELDOUT.md"), "w") as fh:
        fh.write("\n".join(md) + "\n")
    print(json.dumps({"settings": settings,
                      "headline": [{"channel": r["channel"],
                                    "sc": r["starting_count"],
                                    "rows": r["rows"],
                                    "sums": {k: round(v, 4)
                                             for k, v in r["sums"].items()}}
                                   for r in records]}, indent=1))


if __name__ == "__main__":
    run()
