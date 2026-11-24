#!/usr/bin/env python3
"""What substrate-2 actually stores: a bounded census, for the header of Cascade Live.

Way of working "substrate-2-reflects-the-work" (holes/excursions/ways-of-working.json):
the page says what is stored, with live counts. This script is its reader, and is run
on read (M-x cascade-live, or by hand), never on a timer. One bounded query:

  POST :7073 /api/alpha/arxana/query  {:query/type :type-census :limit 300}
  (EDN body, x-arxana-principal arxana-service; about 0.1 s, about 3 KB)

and one read of the type declarations (src/futon3c/arxana/type_registry.clj), so that
declared-but-empty types can be listed (the census omits zero-count clusion types).

Output: ~/storage/cascade-live/substrate2-census.json (atomic). The publisher copies it
into the page's bundle as a static section; it never queries futon1b itself.
Typed absence: if futon1b is unreachable or the census comes back truncated, the file
says so ("status") and keeps the previous good census under "previous".
"""
import datetime, json, os, re, subprocess, sys, urllib.request

HOME = os.path.expanduser("~")
OUT = os.path.join(HOME, "storage/cascade-live/substrate2-census.json")
REGISTRY = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..",
                        "src/futon3c/arxana/type_registry.clj")
BASE = "http://127.0.0.1:7073"
QUERY = "{:query/type :type-census :limit 300}"

# The files R1 is still generated from (the pointers into ~/storage that substrate-2 should
# replace; see ~/notes/claude-5/cascade-live/DRAFT-evidence-in-substrate2.md).
R1_INPUT_FILES = [
    "~/storage/cascade-live/benefits-v1/seed.edn",
    "~/storage/cascade-live/benefits-v1/evidence.json",
    "~/storage/cascade-live/licensing-results.json",
    "~/storage/cascade-live/contests.json",
    "~/storage/cascade-live/ways-institutions.edn",
    "~/storage/cascade-live/wow-ig-core.csv",
]

# What R1 needs stored, and the declared type that stores it (None: no type yet).
# Hand-kept mapping (claude-5 2026-11-24, from zai-14's inventory section 5).
R1_NEEDS = [
    ("benefit lines", "benefit-line 1"),
    ("item serves benefit links", "workplan/serves 2"),
    ("typed evidence about a record", "attestation"),
    ("licensing verdicts", "assessment"),
    ("benefit and capability readings (axis:state, evidence, pin, reader, date)", None),
    ("ways of working", None),
    ("pinned documents as artifact revisions with content", None),
]


def edn_to_json(edn_text):
    out = subprocess.run(["bb", "-e", "(require '[cheshire.core :as j]) "
                          "(println (j/generate-string (clojure.edn/read-string (slurp *in*))))"],
                         input=edn_text, capture_output=True, text=True, check=True, timeout=30)
    return json.loads(out.stdout)


def fetch_census(base=BASE, timeout=10):
    req = urllib.request.Request(base + "/api/alpha/arxana/query", data=QUERY.encode(),
                                 headers={"Content-Type": "application/edn",
                                          "x-arxana-principal": "arxana-service"})
    with urllib.request.urlopen(req, timeout=timeout) as r:
        return edn_to_json(r.read().decode())


def declared_types(registry_text):
    """[(type, revision)] for every clusion-type declaration."""
    return sorted({(m.group(1), int(m.group(2)))
                   for m in re.finditer(r"\(clusion-type\s+:([^\s\[\]()]+)\s+(\d+)", registry_text)})


def key(type_revision):
    t, n = type_revision
    return f"{t.lstrip(':')} {n}"


def summarise(raw, declared, read_at, input_files=R1_INPUT_FILES, exists=os.path.exists):
    """Pure: census response (as JSON) + declarations -> the header's data."""
    clusions, kinds = {}, {}
    for c in raw.get("counts", []):
        kind = str(c.get("record-kind", "")).lstrip(":")
        if kind == "clusion":
            clusions[key(c["type-revision"])] = c["count"]
        else:
            kinds[kind] = c["count"]
    decl = [f"{t} {n}" for t, n in declared]
    status = "ok" if raw.get("status") in ("ok", ":ok") and not raw.get("truncated?") else \
        ("truncated" if raw.get("truncated?") else f"census status {raw.get('status')}")
    g = lambda k: clusions.get(k, 0)
    mentions = g("workplan/mention 1") + g("workplan/mention 2")
    conversation = sum(g(k) for k in ("ma/strand 1", "ma/quote 1", "pattern/proposal 1", "pattern/occurrence 1",
                                       "interpretation 1", "memory/recall 1", "memory/use 1", "memory/burial 1",
                                       "memory/repetition 1", "hou/focus 1", "hou/focus-relation 1"))
    stored = [
        {"what": "work items", "count": g("workplan/item 1"),
         "text": "work items (missions, excursions, tickets), each identified by its item id"},
        {"what": "benefit lines", "count": g("benefit-line 1"),
         "text": "benefit lines, the statements of what the work is for"},
        {"what": "item serves benefit links", "count": g("workplan/serves 2"),
         "text": "links saying which item serves which benefit line (version 2; version 1 holds "
                 f"{g('workplan/serves 1')} more of the same)"},
        {"what": "operator-turn mentions", "count": mentions,
         "text": "places where an operator turn mentions a work item"},
        {"what": "conversation memory", "count": conversation,
         "text": "the working conversation's memory: strands and quotes between turns, patterns proposed "
                 "and seen, readings of operator intent, memory recalls and uses, focus marks"},
        {"what": "attestations", "count": kinds.get("attestation", 0),
         "text": "attestations: who said what about a record, on what basis, and its standing"},
        {"what": "assessments", "count": kinds.get("assessment", 0),
         "text": "assessments: an actor's accept or reject of a record"},
        {"what": "external references", "count": kinds.get("external-reference", 0),
         "text": "external references: pointers to records held in another store (turns, patterns, memories)"},
    ]
    empty = [d for d in decl if d not in clusions]
    undeclared = sorted(k for k in clusions if k not in decl)
    pointers = [
        {"what": "external references", "count": kinds.get("external-reference", 0),
         "text": "the whole record is a pointer into another store"},
        {"what": "Giraffe legacy readings and closure claims",
         "count": g("giraffe/legacy-reading 1") + g("workplan/closure-claim 1"),
         "text": "identified by a Giraffe record id under ~/storage"},
        {"what": "code hyperedges with absolute paths", "count": None,
         "text": "the watcher's mission, excursion, namespace and var edges carry /home/... paths; "
                 "no bounded query gives an exact total, so this is unknown, not zero"},
        {"what": "R1 inputs still read from files", "count": len(input_files),
         "text": "R1 is still generated from files under ~/storage",
         "files": [{"path": p, "exists": exists(os.path.expanduser(p))} for p in input_files]},
    ]
    have = set(decl) | {"attestation", "assessment"}
    needs = [{"need": n, "type": t, "stored": (t in have) if t else False,
              "count": (clusions.get(t) if t in clusions else kinds.get(t)) if t else None}
             for n, t in R1_NEEDS]
    return {"schema": "substrate2-census-v1", "status": status, "read-at": read_at,
            "watermark": raw.get("watermark"), "system-time": raw.get("system-time"),
            "limit": raw.get("limit"), "truncated": bool(raw.get("truncated?")),
            "query": "POST :7073 /api/alpha/arxana/query " + QUERY + " (EDN, principal arxana-service)",
            "refresh": "on read (M-x cascade-live, g, or scripts/substrate2_census.py); never on a timer",
            "stored": stored, "declared-empty": empty, "undeclared-in-census": undeclared,
            "not-yet-closed": pointers, "r1-needs": needs,
            "clusions": clusions, "kinds": kinds, "declared-count": len(decl)}


def write_atomic(path, obj):
    tmp = path + ".tmp"
    with open(tmp, "w") as f:
        json.dump(obj, f, indent=1, ensure_ascii=False)
        f.write("\n")
    os.replace(tmp, path)


def main(out=OUT):
    now = datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds")
    with open(REGISTRY) as f:
        declared = declared_types(f.read())
    try:
        result = summarise(fetch_census(), declared, now)
    except Exception as e:
        prev = None
        if os.path.exists(out):
            with open(out) as f:
                prev = json.load(f)
            prev = prev.get("previous", prev) if prev.get("status") != "ok" else prev
        result = {"schema": "substrate2-census-v1", "status": "unreachable", "read-at": now,
                  "error": str(e), "previous": prev}
    write_atomic(out, result)
    print(f"substrate2 census {result['status']} at {now}: "
          + ", ".join(f"{s['what']} {s['count']}" for s in result.get("stored", [])))
    return 0 if result["status"] == "ok" else 1


if __name__ == "__main__":
    sys.exit(main())
