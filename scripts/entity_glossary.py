#!/usr/bin/env python3
"""entity_glossary.py — first-cut glossary of named entities known to substrate-2.

Read-only against the store (no writes to :7073 anywhere). For Joe's mojira-mode
groundwork (E-gcc-schema, claude-14 requisition 2026-11-24): one object per
entity slug, a longest-form-first forms index for highlighting, a human-readable
org file, and a store/lexicon consistency report.

Seeds = union of slugs from: the lexicon merge file, the Agency survey, the
backlink rules EDN. Sessionista-introduced slugs CANNOT be enumerated without
scanning evidence texts (the introductions live in [[...]] turns; the code seeds
nothing itself) — a typed absence, reported in the summary, not worked around.

Every live call is a bounded point read:
  - POST /api/alpha/arxana/query :records-by-ids / :attestations (explicit ids)
  - GET /api/alpha/hyperedges?end=<label>/<ns>&limit=1 (grounding probe)
Namespace names are read from the files' (ns ...) forms, never guessed from
prose (grounding-discovery.md review correction 2026-11-24).

  python3 entity_glossary.py            # writes glossary.json + glossary.org
"""
import hashlib, json, os, re, sys, time, urllib.request, urllib.parse

HOME = os.path.expanduser("~")
LEXICON = os.path.join(HOME, "code/futon3c/resources/arxana/lexicon/all.json")
SURVEY = os.path.join(HOME, "code/futon4/holes/labs/M-jvm-arxana/AGENCY-survey.md")
RULES = os.path.join(HOME, "code/futon3c/resources/arxana/workplan/entity-backlink-rules.edn")
ROOTS = os.path.join(HOME, "code/futon3c/src/futon3c/watcher/roots.clj")
VOCAB = os.path.join(HOME, "storage/lexicon/lexicon-vocab.json")
OUT_JSON = os.path.join(HOME, "storage/lexicon/glossary.json")
OUT_ORG = os.path.join(HOME, "storage/lexicon/glossary.org")
CODE = os.path.join(HOME, "code")
STORE = "http://localhost:7073/api/alpha/arxana/query"
HYPEREDGES = "http://localhost:7073/api/alpha/hyperedges"
PRINCIPAL = "arxana-service"
TIMEOUT_S = 5
MAX_FILES_PER_PATH = 6      # grounding probe budget per where-path
MAX_PROBES_TOTAL = 1200
WALL_BUDGET_S = 240

FORM_TEXT = re.compile(r':form/text "((?:[^"\\]|\\.)*)"')


# ---------- canonical ids (mirrors futon3c.arxana.digest/records) ----------

def _edn(v):
    if isinstance(v, dict):
        parts = [str(k) + " " + _edn(v[k]) for k in sorted(v, key=lambda k: k.replace("/", ""))]
        return "{" + " ".join(parts) + "}"
    if isinstance(v, list):
        return "[" + " ".join(_edn(x) for x in v) + "]"
    if isinstance(v, tuple):          # keyword -> bare symbol in canonical form
        return str(v[0])
    if isinstance(v, str):
        return '"' + v.replace("\\", "\\\\").replace('"', '\\"') + '"'
    if isinstance(v, bool):
        return str(v).lower()
    return str(v)


def edn_http(v):
    """Wire EDN: keywords carry their leading colon (unlike the digest form)."""
    if isinstance(v, dict):
        parts = [":" + str(k) + " " + edn_http(v[k]) for k in sorted(v, key=lambda k: k.replace("/", ""))]
        return "{" + " ".join(parts) + "}"
    if isinstance(v, list):
        return "[" + " ".join(edn_http(x) for x in v) + "]"
    if isinstance(v, tuple):
        return ":" + str(v[0])
    if isinstance(v, str):
        return '"' + v.replace("\\", "\\\\").replace('"', '\\"') + '"'
    if isinstance(v, bool):
        return str(v).lower()
    return str(v)


def clusion_id(type_name, version, endpoints, content):
    key = {"type-revision": [(type_name,), version], "endpoints": endpoints,
           "asserted-content": content}
    return "arxana:clusion:sha256:" + hashlib.sha256(_edn(key).encode()).hexdigest()


def entity_id(slug):
    return clusion_id("lexicon/entity", 1, [], {"entity/slug": slug})


def rule_id(slug):
    return clusion_id("workplan/entity-match-rule", 1,
                      [{"role": ("entity",), "kind": ("clusion",),
                        "target": {"clusion/id": entity_id(slug)}}],
                      {"rule/id": "entity-forms/" + slug})


# ---------- store (point reads only) ----------

def store_post(payload):
    req = urllib.request.Request(
        STORE, data=edn_http(payload).encode(),
        headers={"x-arxana-principal": PRINCIPAL, "content-type": "application/edn"},
        method="POST")
    with urllib.request.urlopen(req, timeout=TIMEOUT_S) as r:
        return r.read().decode()


def store_has(ids):
    if not ids:
        return {}
    raw = store_post({"query/type": ("records-by-ids",), "record-ids": list(ids)})
    ok = set()
    for m in re.finditer(r"\{:status :(\w+), :record-id \"([^\"]+)\"", raw):
        if m.group(1) == "ok":
            ok.add(m.group(2))
    return {i: (i in ok) for i in ids}


def attestations(subject_id, limit=50):
    raw = store_post({"query/type": ("attestations",), "subject-id": subject_id,
                      "limit": limit})
    ids = re.findall(r'"(arxana:attestation:[^"]+)"', raw)
    if not ids:
        return []
    raw = store_post({"query/type": ("records-by-ids",), "record-ids": ids})
    # one {:status :ok, :record-id ..., :record {...}} per requested id
    # The last result is followed by "]}" (end of :results and of the response),
    # not by another {:status: without that alternative every entity's LAST
    # attestation was dropped, so 136 single-attestation entities showed none
    # (claude-14 review 2026-11-24).
    return re.findall(r"\{:status :ok, :record-id \"[^\"]+\", :record (\{.*?\})\}(?= \{:status |\]\}\s*\Z|\Z)",
                      raw, re.S)


def attestation_fields(rec):
    """Pull producer + the :content map's flat fields from one record's EDN text."""
    prod = re.search(r':producer "([^"]+)"', rec)
    m = re.search(r":content (\{.*)", rec, re.S)
    fields = {}
    body = m.group(1) if m else rec
    # The lexicon loader writes :name :what :status (no entity/ prefix).
    for k in ("entity/name", "entity/status", "entity/what", "name", "status", "what", "where", "since", "aka"):
        km = re.search(':' + re.escape(k) + ' "((?:[^"\\\\]|\\\\.)*)"', body)
        if km:
            fields[k] = km.group(1).replace('\\"', '"')
    forms = FORM_TEXT.findall(body)
    if forms:
        fields["forms"] = forms
    return {"producer": prod.group(1) if prod else "?", "fields": fields}


# ---------- seeds ----------

def lexicon_rows(path=LEXICON):
    return json.load(open(path))


def survey_slugs(path=SURVEY):
    try:
        text = open(path).read()
    except OSError:
        return []
    return sorted(set(re.findall(r"`([a-z][a-z0-9-]+)` \*\*\(new", text)))


def rules_slugs_forms(path=RULES):
    try:
        text = open(path).read()
    except OSError:
        return {}
    # One chunk per rule entry (entries may span lines); only ENABLED forms count,
    # so a glyph-slug rule switched off on 2026-11-24 claims no form here.
    out = {}
    for chunk in re.split(r'(?=\{:entity/slug ")', text)[1:]:
        slug = re.match(r'\{:entity/slug "([^"]+)"', chunk).group(1)
        out[slug] = re.findall(r'\{:form/text "([^"]+)" :enabled\? true\}', chunk)
    return out


def watch_labels(path=ROOTS):
    """{:path ... :label ...} table; repo dir -> watcher label. Read, not guessed."""
    try:
        text = open(path).read()
    except OSError:
        return []
    return [(m.group(1), m.group(2)) for m in
            re.finditer(r'\{:path "([^"]+)"\s+:label "([^"]+)"', text)]


# ---------- grounding ----------

NS_RE = re.compile(r"\(\s*ns\s+([\w.-]+)")
WHERE_TOKEN = re.compile(r"(?:~/[\w./-]+|[\w.-]+/[\w./-]+)")


def resolve_disk(token):
    t = token.strip("`.,;:()")
    if t.startswith("~/"):
        p = os.path.expanduser(t)
    else:
        p = os.path.join(CODE, t)
    if t.endswith("*"):
        p = p.rstrip("*")
    return p if os.path.exists(p) else None


def ns_of_file(path):
    try:
        with open(path, errors="replace") as f:
            for line in f:
                m = NS_RE.search(line)
                if m:
                    return m.group(1)
                if not line.startswith((";", "(", "^", "(")):
                    break
    except OSError:
        return None
    return None


def endpoint_for(path, labels):
    repo = None
    for rpath, label in labels:
        if path.startswith(rpath + "/") and (repo is None or len(rpath) > len(repo[0])):
            repo = (rpath, label)
    if repo is None:
        return None
    if path.endswith(".el"):
        return repo[1] + "/" + os.path.splitext(os.path.basename(path))[0]
    ns = ns_of_file(path)
    return repo[1] + "/" + ns if ns else None


def probe(endpoint):
    url = HYPEREDGES + "?end=" + urllib.parse.quote(endpoint, safe="") + "&limit=1"
    try:
        with urllib.request.urlopen(url, timeout=TIMEOUT_S) as r:
            return ":hx/type" in r.read().decode()
    except Exception:
        return False


def grounding(where_text, labels, budget):
    """grounded / partial / coverage-gap / unprobed / notional / no-where. Probes only namespaces
    read from files' (ns ...) forms; disk-present misses are coverage gaps,
    disk-absent where-paths are notional."""
    if not where_text:
        return "no-where", []
    tokens = [t for t in WHERE_TOKEN.findall(where_text)
              if not t.startswith("http") and "/" in t]
    if not tokens:
        return "no-where", []
    disk, nodisk = [], []
    for t in tokens:
        p = resolve_disk(t)
        (disk if p else nodisk).append((t, p))
    probes = []
    for t, p in disk:
        files = []
        if os.path.isfile(p):
            files = [p]
        elif os.path.isdir(p):
            files = sorted(x for x in
                           (os.path.join(dp, fn) for dp, _, fns in os.walk(p) for fn in fns)
                           if x.endswith((".clj", ".el")))[:MAX_FILES_PER_PATH]
        for f in files:
            if budget["n"] >= MAX_PROBES_TOTAL or time.time() > budget["t0"] + WALL_BUDGET_S:
                break
            ep = endpoint_for(f, labels)
            if ep:
                budget["n"] += 1
                probes.append((ep, probe(ep)))
    hits = sum(1 for _, ok in probes if ok)
    if nodisk and not disk:
        return "notional", probes
    if not probes:
        # Code paths exist but nothing was probed: either no .clj/.el under them
        # or the probe budget ran out. Absence of a probe is not a coverage gap
        # (claude-14 review 2026-11-24: 154 zero-probe entities were reported as gaps).
        return "unprobed", probes
    if hits == len(probes):
        return "grounded", probes
    if hits:
        return "partial", probes
    return "coverage-gap", probes


# ---------- glossary build ----------

def build(lex_path=LEXICON, survey_path=SURVEY, rules_path=RULES):
    rows = lexicon_rows(lex_path)
    byslug = {r["entity"]: r for r in rows}
    survey = survey_slugs(survey_path)
    rules = rules_slugs_forms(rules_path)
    labels = watch_labels()
    seeds = sorted(set(byslug) | set(survey) | set(rules))
    budget = {"n": 0, "t0": time.time()}

    present = store_has([entity_id(s) for s in seeds])
    rule_present = store_has([rule_id(s) for s in rules])

    entities, form_index, conflicts = [], {}, []
    for slug in seeds:
        row = byslug.get(slug, {})
        e = {"slug": slug,
             "name": row.get("name") or slug,
             "stored": present.get(entity_id(slug), False),
             "producers": [],
             "forms": [],
             "grounded": "no-where", "grounding-probes": [],
             "relations": row.get("relations", ""),
             "what": row.get("what", ""),
             "where": row.get("where", ""),
             "status": row.get("status", "")}
        if slug in survey:
            e["producers"].append("agency-survey")
        if slug in rules:
            e["producers"].append("backlink-rules")
            e["rule-stored"] = rule_present.get(rule_id(slug), False)
            e["forms"] += rules[slug]
        # Provenance (claude-14 review 2026-11-24): what/where/name are prefilled from
        # the lexicon FILE; "store-attested" says whether any stored attestation was
        # found for the entity, so file-only content is not read as substrate-2's.
        e["store-attested"] = False
        from_store = set()
        if e["stored"]:
            for rec in attestations(entity_id(slug)):
                a = attestation_fields(rec)
                e["store-attested"] = True
                e["producers"].append(a["producer"])
                f = a["fields"]
                # Stored attestation content wins over the file's prefill, so the
                # glossary shows what substrate-2 holds (claude-14 review 2026-11-24).
                for k in ("entity/name", "entity/what", "where", "entity/status",
                          "name", "what", "status"):
                    key = k.replace("entity/", "")
                    # Attestations arrive newest first (dated by revision since
                    # 2026-11-24): the first stored value wins, older ones don't
                    # overwrite it.
                    if k in f and f[k] and key not in from_store:
                        e[key] = f[k]
                        from_store.add(key)
                e["forms"] += f.get("forms", [])
        if slug in byslug:
            e["forms"] += [slug, row.get("name") or slug]
            e["forms"] += [a.strip() for a in (row.get("aka") or "").split(",") if a.strip()]
        e["producers"] = sorted(set(e["producers"]))
        seen, uniq = set(), []
        for f in e["forms"]:
            if f and f.lower() not in seen:
                seen.add(f.lower())
                uniq.append(f)
        e["forms"] = sorted(uniq, key=len, reverse=True)
        e["grounded"], e["grounding-probes"] = grounding(e.get("where", ""), labels, budget)
        entities.append(e)
        for f in e["forms"]:
            form_index.setdefault(f.lower(), set()).add(slug)
    for f, slugs in form_index.items():
        if len(slugs) > 1:
            conflicts.append({"form": f, "slugs": sorted(slugs)})
    # Possible duplicates also compare forms with a trailing gloss removed, so the
    # rule slug 象 meets the lexicon's "象 (elephant)" (claude-14 review 2026-11-24).
    norm_index = {}
    for e in entities:
        for f in e["forms"]:
            n = re.sub(r"\s*\([^)]*\)\s*$", "", f).strip().lower()
            if n:
                norm_index.setdefault(n, set()).add(e["slug"])
    seen_pairs = {tuple(c["slugs"]) for c in conflicts}
    dups = list(conflicts)
    for n, slugs in norm_index.items():
        key = tuple(sorted(slugs))
        if len(slugs) > 1 and key not in seen_pairs:
            seen_pairs.add(key)
            dups.append({"form": n, "slugs": list(key), "by": "normalised form"})
    form_index = {f: (sorted(s)[0] if len(s) == 1 else None) for f, s in form_index.items()}
    return {"entities": entities, "forms": form_index,
            "form-conflicts": conflicts, "possible-duplicates": dups,
            "vocab-comparison": vocab_compare(entities),
            "sessionista-introductions":
                "not enumerable without an evidence scan (typed absence)"}


def vocab_compare(entities):
    try:
        vocab = json.load(open(VOCAB))
    except OSError:
        return {"error": VOCAB + " unreadable"}
    vs = set(vocab.get("entities") if isinstance(vocab, dict) else vocab)
    ours = {e["slug"] for e in entities if e["stored"]}
    return {"vocab-entities": len(vs), "store-confirmed": len(ours),
            "only-in-vocab": sorted(vs - ours), "only-in-store": sorted(ours - vs)}


def write_outputs(g):
    os.makedirs(os.path.dirname(OUT_JSON), exist_ok=True)
    json.dump(g, open(OUT_JSON, "w"), indent=1, ensure_ascii=False)
    ents = g["entities"]
    by_prod = {}
    for e in ents:
        for p in e["producers"]:
            by_prod[p] = by_prod.get(p, 0) + 1
    stored = sum(1 for e in ents if e["stored"])
    gr = {}
    for e in ents:
        gr[e["grounded"]] = gr.get(e["grounded"], 0) + 1
    vc = g["vocab-comparison"]
    L = ["# Entity glossary (substrate-2 first cut)", "",
         f"- seeds: {len(ents)} slugs (lexicon file + Agency survey + backlink rules)",
         f"- stored in substrate-2: {stored}; not in store: {len(ents) - stored}",
         "- producers: " + ", ".join(f"{v} {k}" for k, v in sorted(by_prod.items())),
         f"- store-attested (a stored attestation found): {sum(1 for e in g['entities'] if e.get('store-attested'))} of {len(g['entities'])}; the rest show lexicon-file content only",
         "- grounding: " + ", ".join(f"{v} {k}" for k, v in sorted(gr.items())),
         f"- possible duplicate slugs (shared form): {len(g['possible-duplicates'])}",
         f"- form-index conflicts (one form, several slugs): {len(g['form-conflicts'])}",
         f"- sessionista introductions: {g['sessionista-introductions']}",
         f"- lexicon-vocab.json vs store: {vc.get('vocab-entities')} vocab entities vs "
         f"{vc.get('store-confirmed')} store-confirmed; "
         f"{len(vc.get('only-in-vocab', []))} only-in-vocab, "
         f"{len(vc.get('only-in-store', []))} only-in-store (lists in glossary.json)",
         ""]
    for e in sorted(ents, key=lambda e: (e["name"].lower(), e["slug"])):
        L.append(f"* {e['name']} ({e['slug']})")
        L.append(f"  :PROPERTIES: stored={e['stored']} grounded={e['grounded']} "
                 f"producers={','.join(e['producers']) or '-'}")
        if e.get("what"):
            L.append(f"  {e['what'].strip()}")
        if e.get("where"):
            L.append(f"  - where: {e['where']}")
        if e["forms"]:
            L.append(f"  - forms: {' | '.join(e['forms'][:8])}")
        L.append("")
    if g["possible-duplicates"]:
        L.append("* Possible duplicates (for Joe)")
        for d in g["possible-duplicates"]:
            L.append(f"  - form '{d['form']}': {', '.join(d['slugs'])}")
        L.append("")
    open(OUT_ORG, "w").write("\n".join(L) + "\n")
    return L[:12]


def main():
    g = build()
    head = write_outputs(g)
    print("\n".join(head))


if __name__ == "__main__":
    main()
