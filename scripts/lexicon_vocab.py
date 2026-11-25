#!/usr/bin/env python3
"""Controlled vocabulary for Emacs session-mode (the lexicon tier), from the lexicon's home.

Replaces ~/notes/cascade-live-outline/lexicon/markup/export_vocab.py (claude-6, 2026-11-09),
which read the 11-08 per-source lexicon files and so missed every entity added or merged
since (claude-5, 2026-11-25, debt item 3 for claude-14). Output schema is unchanged, so
session-mode.el reads it as before:

  {generated, source, levels, stages, entities: {slug: {...}}, forms: [{form, entity, common}]}

Inputs:
- entities, names, aliases, status, what, where: resources/arxana/lexicon/all.json (the lexicon).
- liveness level and live: the 11-08 constellation graph (lexicon-graph.json), by slug. The
  lexicon file carries no level; an entity the graph does not know gets level None (shown as
  "document / concept"), and its stage comes from its status alone.
- pending items: ~/notes/cascade-live-outline/pending/pending-index.json. As before, an item
  whose id phrase is not already a form is added as a "pending:<item id>" entry so session-mode
  can underline it (Joe 2026-11-09). These entries are work items, not lexicon entities.

Form rules are markup.py's (2026-11-08): name, aka and slug (with hyphens as spaces);
parentheticals and a leading "the" dropped; an alias that is one ordinary lowercase word or a
repo name is kept only when it is the slug itself; 3-40 characters, or a single CJK glyph;
generic words removed; plain plurals added. Rows are read in markup.py's source order, and its
four folded slugs (SAME) stay folded until Joe rules on "the fold" and "magnet".

  python3 scripts/lexicon_vocab.py [OUT]    # default ~/storage/lexicon/lexicon-vocab.json
"""
import collections, json, os, re, sys, time

HOME = os.path.expanduser("~")
HERE = os.path.dirname(os.path.abspath(__file__))
LEXICON = os.path.join(HERE, "..", "resources", "arxana", "lexicon", "all.json")
GRAPH = os.path.join(HOME, "notes/cascade-live-outline/lexicon/constellation/lexicon-graph.json")
PENDING = os.path.join(HOME, "notes/cascade-live-outline/pending/pending-index.json")
OUT = os.path.join(HOME, "storage/lexicon/lexicon-vocab.json")

LEVEL = {-1: "broken", 0: "retired", 1: "named idea", 2: "specified", 3: "partly built, not seen running",
         4: "idle", 5: "up on blocks", 6: "on demand", 7: "automatic", 8: "agents' regular use",
         9: "Joe's daily use", 10: "used by others", None: "document / concept"}
COL = {-1: "#c0392b", 0: "#8a8a8a", 1: "#440154", 2: "#472d7b", 3: "#3b528b", 4: "#2c728e", 5: "#21918c",
       6: "#28ae80", 7: "#5ec962", 8: "#addc30", 9: "#d4c400", 10: "#ff7f0e", None: "#a0a0a0"}
COMMON = {"sorry", "park", "bell", "click", "zone", "sidecar", "peripheral", "compass", "portal", "tickle",
          "whistle", "globe", "sigil", "etik", "peradam", "docbook"}
GENERIC = {"scripts", "code", "memory", "store", "animals", "search", "index", "the store", "graph", "data",
           "records", "record", "loop", "tests", "test", "server", "service", "api", "jobs", "job", "reader",
           "notes", "docs", "patterns", "pattern", "missions", "mission", "turns", "turn", "agents", "agent",
           "claims", "paper", "queue", "worker", "backup", "hub", "hubs", "page", "site", "repl", "evidence",
           "runs", "run", "board", "map", "ledger", "cards", "card"}
OVERRIDE = {"repl-circus": "pending"}  # Joe 2026-11-09: the Circus as a whole is pending
STAGES = {"known": {"label": "known: built and in use", "colour": "#2e9d4f", "style": "line"},
          "developing": {"label": "developing: partly built, idle or up on blocks", "colour": "#e09f1f", "style": "line"},
          "pending": {"label": "pending: proposed or named, not built", "colour": "#8e44ad", "style": "wave"},
          "concept": {"label": "document or concept (not run)", "colour": "#a0a0a0", "style": "dots"},
          "retired": {"label": "retired", "colour": "#8a8a8a", "style": "dots"},
          "broken": {"label": "broken: was working, now fails", "colour": "#c0392b", "style": "line"}}
CJK_GLYPH = re.compile(r"^[㐀-鿿]$")
# markup.py folded these lexicon slugs into another entity's forms. Kept as they were: "the fold" and
# "magnet" are open for Joe's ruling (claude-14, 2026-11-25), and regenerating must not settle them.
SAME = {"the-magnet": "magnet", "operator-turns-are-stored": "operator-turn", "sigils": "sigil",
        "fold-engine": "wm-fold"}
# markup.py read the per-source files in this order; the first entity to claim a form keeps it.
SRC_ORDER = ["futon3c", "futon2", "storage", "patterns", "outer"]


def stage(slug, status, level):
    if slug in OVERRIDE:
        return OVERRIDE[slug]
    if status == "retired" or level == 0:
        return "retired"
    if level == -1:
        return "broken"
    if status == "hypothesised" or level == 1:
        return "pending"
    if level is None:
        return "concept"
    if status == "exists" and level >= 6:
        return "known"
    if status == "partly" and level <= 3:
        return "pending"
    return "developing"


def entity_forms(row):
    """Surface forms for one lexicon row, by markup.py's rules."""
    s = row["entity"]
    cands = {s.replace("-", " "), s} if "-" in s else {s}
    for fld in ("name", "aka"):
        for x in re.split(r",|;|/", row.get(fld) or ""):
            x = re.sub(r"\(.*?\)", "", x).strip().strip('`"').strip()
            x = re.sub(r"^the\s+", "", x, flags=re.I)
            if fld == "aka" and (re.fullmatch(r"[a-z]+", x) or re.fullmatch(r"futon\d[a-z]?|p4ng", x.lower())) \
                    and x.lower() != s:
                continue
            if (3 <= len(x) <= 40 and not re.match(r"^[:\d]", x)) or CJK_GLYPH.match(x):
                cands.add(x)
    return cands


def ordered(rows):
    """Rows in markup.py's source order (stable within a source)."""
    rank = {src: i for i, src in enumerate(SRC_ORDER)}
    return sorted(rows, key=lambda r: rank.get(r.get("src"), len(SRC_ORDER)))


def build_forms(rows):
    """{form (lower case): slug}; the first row to claim a form keeps it, as in markup.py."""
    forms = {}
    for row in ordered(rows):
        k = SAME.get(row["entity"], row["entity"])
        for c in entity_forms(row):
            forms.setdefault(c.lower(), k)
    for g in GENERIC:
        forms.pop(g, None)
    for f, k in list(forms.items()):
        if re.match(r"^[a-z][a-z ]+[a-z]$", f) and not f.endswith("s"):
            forms.setdefault(f[:-1] + "ies" if f.endswith("y") and f[-2] not in "aeiou" else f + "s", k)
    return forms


def as_level(v):
    try:
        return int(v)
    except (TypeError, ValueError):
        return None


def ben(r):
    st = r.get("story")
    if st:
        doc_only = ", per the item doc only" if st.get("evidence_kind") == "item doc only" else ""
        return f"{r.get('benefit_line_story') or 'none'} ({st['realised']}{doc_only}): {st['benefit'][:160]}"
    return r["benefit"]


def build(rows, graph_nodes, pending, now):
    by_key = {n["key"]: n for n in graph_nodes}
    forms = build_forms(rows)
    ents = {}
    for row in rows:
        k = row["entity"]
        if k in SAME:  # folded (see SAME): no entry of its own, as before
            continue
        g = by_key.get(k, {})
        lv = as_level(g.get("level"))
        ents[k] = {"name": row["name"], "status": row["status"], "level": lv, "live": g.get("live", "n/a"),
                   "what": (row.get("what") or "")[:300], "path": (row.get("where") or "")[:200],
                   "url": f"https://zone.hyperreal.enterprises/wip/futon-lexicon.html#{k}",
                   "stage": stage(k, row["status"], lv)}
    pend_by_phrase = {}
    for r in pending:
        f = re.sub(r"^[EMT]-", "", r["id"]).replace("-", " ").lower()
        if len(f.split()) >= 2:
            pend_by_phrase.setdefault(f, r)
    for k, e in ents.items():
        r = pend_by_phrase.get(e["name"].lower()) or pend_by_phrase.get(k.replace("-", " "))
        if r:
            e["pending"] = f"{r['id']}: P{r['pending']} {r['pending_label']}; benefit: {ben(r)}"
    form_list = [{"form": f, "entity": k, "common": f in COMMON} for f, k in forms.items()]
    added = 0
    for f, r in pend_by_phrase.items():
        if f in forms:
            continue
        slug = "pending:" + r["id"]
        ents[slug] = {"name": r["id"], "status": "pending", "level": None, "live": "n/a", "stage": "pending",
                      "what": r["one_line"][:300], "path": "",
                      "pending": f"P{r['pending']} {r['pending_label']}; benefit: {ben(r)}",
                      "url": "https://zone.hyperreal.enterprises/wip/futon-pending-demo.html"}
        form_list.append({"form": f, "entity": slug, "common": False})
        added += 1
    form_list.sort(key=lambda x: (-len(x["form"]), x["form"]))
    return {"generated": now,
            "source": "futon3c/resources/arxana/lexicon/all.json (lexicon) + 11-08 constellation graph (levels) "
                      "+ pending-index.json (pending: entries are work items, not lexicon entities); "
                      "futon3c scripts/lexicon_vocab.py",
            "levels": {("none" if l is None else str(l)): {"label": LEVEL[l], "colour": COL[l]} for l in LEVEL},
            "entities": ents, "stages": STAGES, "forms": form_list,
            "counts": {"lexicon-entities": len(rows), "pending-entries": added,
                       "folded": SAME,
                       "no-graph-level": sorted(k for k in ents if k not in by_key and not k.startswith("pending:"))}}


def main(out=OUT):
    rows = json.load(open(LEXICON))
    graph = json.load(open(GRAPH))["nodes"]
    pending = json.load(open(PENDING))
    v = build(rows, graph, pending, time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()))
    tmp = out + ".new"
    with open(tmp, "w") as f:
        json.dump(v, f, ensure_ascii=False, indent=1)
    os.replace(tmp, out)
    c = v["counts"]
    print(f"{out}: {c['lexicon-entities']} lexicon entities + {c['pending-entries']} pending: entries, "
          f"{len(v['forms'])} forms; stages {dict(collections.Counter(e['stage'] for e in v['entities'].values()))}; "
          f"no graph level: {len(c['no-graph-level'])}")
    return 0


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:]))
