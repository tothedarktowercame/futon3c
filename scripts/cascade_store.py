#!/usr/bin/env python3
"""Read the cascade records (populations, capabilities, and the links of, enlarges, builds)
from the store, for the Cascade Live page generator.

The store is futon1b's Arxana query route. These records were first written on 2026-11-30 by
futon3c.arxana.cascade-loader; from then on the store is where they are read from, and no
.json or .edn file stands in for it.

What is cached, and when it is read again (Joe, 2026-11-30: "caching what we get back in a
sensible way b/c the capabilities aren't likely to change all that rapidly"): one file,
~/storage/cascade-live/cache/cascade-store.json. It is reused while the store's count of each of
the five record types is unchanged AND it is younger than MAX_AGE seconds. The counts are one
cheap query. The age limit is there because a correction arrives as a new attestation on an
existing record, which changes no count. The answer says which happened: "read" or "reused",
with the time of the read and the store's change counter at that time.

Used by cascade_live_page.py. The outside checker (cascade_live_verify.py) must not import
this file: it reads the store with its own code.

  cascade_store.py            print a summary of what the store holds
  cascade_store.py --fresh    ignore the cache
"""
import json, os, re, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor

URL = "http://localhost:7073/api/alpha/arxana/query"
CACHE = os.path.expanduser("~/storage/cascade-live/cache/cascade-store.json")
MAX_AGE = 1800
TYPES = ["cascade/population", "cascade/capability", "cascade/of", "cascade/enlarges", "cascade/builds"]
POINTED = ["lexicon/entity", "workplan/item"]          # what links point at, read for their names


class StoreError(Exception):
    pass


# ---- a small EDN reader: enough for the store's answers; anything else is an error -------------

_TOK = re.compile(r'''\s*(?:(;[^\n]*)|(#\{|#[A-Za-z][\w./-]*|[\[\]{}()])|("(?:[^"\\]|\\.)*")|([^\s\[\]{}()",;]+))''')


def edn(text):
    toks = [m for m in _TOK.finditer(text) if not m.group(1)]
    pos = 0

    def atom(t):
        if t in ("nil",): return None
        if t == "true": return True
        if t == "false": return False
        if t.startswith(":"): return t                 # keywords stay as ":ns/name" strings
        try: return int(t)
        except ValueError: pass
        try: return float(t)
        except ValueError: return t

    def read():
        nonlocal pos
        if pos >= len(toks): raise StoreError("edn: unexpected end")
        m = toks[pos]; pos += 1
        if m.group(3) is not None: return json.loads(m.group(3).replace("\n", "\\n"))
        if m.group(4) is not None: return atom(m.group(4))
        t = m.group(2)
        if t in ("[", "("): return seq("]" if t == "[" else ")")
        if t == "#{": return seq("}")
        if t == "{":
            items = seq("}")
            if len(items) % 2: raise StoreError("edn: odd map")
            return {items[i]: items[i + 1] for i in range(0, len(items), 2)}
        if t.startswith("#"):                          # a tagged value: #inst "..." reads as its value
            return read()
        raise StoreError(f"edn: unexpected {t}")

    def seq(close):
        nonlocal pos
        out = []
        while True:
            if pos >= len(toks): raise StoreError("edn: unclosed")
            if toks[pos].group(2) == close: pos += 1; return out
            out.append(read())

    v = read()
    return v


def kw_map(d, ns):
    """{":capability/id" "B01"} or the store's namespaced-map form -> plain keys."""
    return {str(k).lstrip(":").split("/")[-1]: v for k, v in (d or {}).items()}


def ask(body, tries=4):
    for i in range(tries):
        r = subprocess.run(["curl", "-s", "-m", "60", "-X", "POST", URL, "-H", "x-arxana-principal: arxana-service",
                            "-H", "Content-Type: application/edn", "-d", body], capture_output=True, text=True)
        out = r.stdout
        if out.startswith("{") and ":status :ok" in out[:200]:
            # the store prints namespaced maps as #:ns{...}; rewrite to plain maps with full keys
            out = re.sub(r"#:([\w./-]+)\{", lambda m: "{", out) if "#:" in out else out
            return edn(out), r.stdout
        if ":stale-index" in out:
            time.sleep(0.5); continue
        time.sleep(0.3 * (i + 1))
    raise StoreError(f"the store did not answer: {body[:80]} -> {(r.stdout or r.stderr)[:120]}")


def census():
    d, raw = ask("{:query/type :type-census}")
    counts = {}
    for row in d.get(":types") or d.get(":census") or []:
        tr = row.get(":type-revision")
        if tr: counts[str(tr[0]).lstrip(":")] = row.get(":count")
    if not counts:                                      # shape not as expected: read it from the text
        for m in re.finditer(r":type-revision \[:([\w./-]+) \d+\], :count (\d+)", raw):
            counts[m.group(1)] = int(m.group(2))
    wm = d.get(":watermark")
    return counts, wm


def records(type_id, rev=1):
    """Every record of a type. Pages with :after; if the store does not page yet (it returns
    the same first page again), stops and reports the read as incomplete."""
    out, seen, after, complete = [], set(), None, True
    while True:
        body = "{:query/type :records-by-type :type-revision [:%s %d] :limit 200%s}" % (
            type_id, rev, f' :after "{after}"' if after else "")
        d, raw = ask(body)
        recs = d.get(":records") or []
        # namespaced maps lost their namespace in ask(); recover ids and content from the raw text
        new = [r for r in recs if r.get(":id") not in seen]
        for r in new: seen.add(r.get(":id"))
        out.extend(new)
        if not d.get(":truncated?"): break
        if not new: complete = False; break             # same page again: no paging in this store yet
        after = d.get(":next-after") or recs[-1].get(":id")
    return out, complete


def by_ids(ids):
    """{id: record} for the ids the store holds."""
    got = {}
    for i in range(0, len(ids), 40):
        chunk = ids[i:i + 40]
        d, _ = ask("{:query/type :records-by-ids :record-ids [%s]}" % " ".join(json.dumps(x) for x in chunk))
        for r in d.get(":results") or []:
            if r.get(":record"): got[r.get(":record-id")] = r[":record"]
    return got


def attestations_of(subject_ids):
    """{subject id: [attestation record, ...]}, newest last."""
    def one(sid):
        d, _ = ask('{:query/type :attestations :subject-id "%s"}' % sid)
        return sid, d.get(":attestation-ids") or []
    with ThreadPoolExecutor(8) as ex:
        ids = dict(ex.map(one, subject_ids))
    got = by_ids(sorted({a for v in ids.values() for a in v}))
    out = {}
    for sid, aids in ids.items():
        rs = [got[a] for a in aids if a in got]
        rs.sort(key=lambda r: str(r.get(":event-time") or ""))
        out[sid] = rs
    return out


def _content(rec):
    return kw_map(rec.get(":asserted-content"), None)


def _ends(rec):
    return {str(e.get(":role")).lstrip(":"): (e.get(":target") or {}).get(":id") or
            next(iter((e.get(":target") or {}).values()), None) for e in rec.get(":endpoints") or []}


def read_store():
    counts, wm = census()
    key = {t: counts.get(t) for t in TYPES}
    raw, complete = {}, {}
    for t in TYPES:
        raw[t], complete[t] = records(t)
    subjects = [r.get(":id") for t in TYPES for r in raw[t]]
    att = attestations_of(subjects)

    def card(sid, method):
        """The newest attestation of that method on the record, as plain keys."""
        rs = [a for a in att.get(sid, []) if (a.get(":method") or {}).get(":id") == method]
        return kw_map(rs[-1].get(":content"), None) if rs else {}

    pops, caps, id_of = {}, {}, {}
    for r in raw["cascade/population"]:
        pid = _content(r).get("id"); id_of[r[":id"]] = ("population", pid)
        pops[pid] = dict(card(r[":id"], "cascade/population-card"), id=pid)
        loop = card(r[":id"], "cascade/tc-loop")           # an organisation's own loop, in its words
        if loop:
            pops[pid]["loop"] = loop
    for r in raw["cascade/capability"]:
        cid = _content(r).get("id"); id_of[r[":id"]] = ("capability", cid)
        ws = [kw_map(a.get(":content"), None) for a in att.get(r[":id"], [])
              if (a.get(":method") or {}).get(":id") == "cascade/witness"]
        caps[cid] = dict(card(r[":id"], "cascade/capability-card"), id=cid, witnesses=ws)
        placement = card(r[":id"], "cascade/tc-placement")  # where it sits in that loop, with the line it rests on
        if placement:
            caps[cid]["placement"] = placement
    # the names of the lexicon entries and work items that links point at
    targets = sorted({tid for t in ("cascade/of", "cascade/builds") for r in raw[t]
                      for tid in _ends(r).values() if tid and tid not in id_of})
    named = {}
    for tid, r in by_ids(targets).items():
        c = _content(r)
        named[tid] = (str(r.get(":type-revision", [""])[0]).lstrip(":"), c.get("slug") or c.get("id"))
    links = {"of": [], "enlarges": [], "builds": []}
    unresolved = 0
    for t in ("cascade/of", "cascade/enlarges", "cascade/builds"):
        for r in raw[t]:
            e = _ends(r); src = card(r[":id"], "cascade/link-source")
            row = {"source": src}
            for role, target in e.items():
                kind, name = id_of.get(target) or named.get(target) or (None, None)
                if name is None: unresolved += 1
                row[role] = name; row[role + "-kind"] = kind
            if t == "cascade/enlarges": row["sign"] = str(_content(r).get("sign")).lstrip(":")
            links[t.split("/")[1]].append(row)
    return {"read-at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()), "watermark": wm, "counts": key,
            "complete": complete, "unresolved-endpoints": unresolved,
            "populations": pops, "capabilities": caps, "links": links}


def cascade(fresh=False):
    """The cascade records, from the cache when it is still good. Adds "how": read | reused."""
    try:
        counts, _ = census()
    except StoreError:
        raise
    key = {t: counts.get(t) for t in TYPES}
    if not fresh and os.path.exists(CACHE):
        try:
            c = json.load(open(CACHE))
            if c.get("counts") == key and time.time() - os.path.getmtime(CACHE) < MAX_AGE and all(c["complete"].values()):
                c["how"] = "reused"; return c
        except (ValueError, KeyError):
            pass
    d = read_store()
    os.makedirs(os.path.dirname(CACHE), exist_ok=True)
    tmp = f"{CACHE}.{os.getpid()}"
    json.dump(d, open(tmp, "w"), ensure_ascii=False)
    os.replace(tmp, CACHE)
    d["how"] = "read"
    return d


if __name__ == "__main__":
    t0 = time.time()
    d = cascade(fresh="--fresh" in sys.argv)
    print(d["how"], "at", d["read-at"], "watermark", d["watermark"], f"({time.time() - t0:.1f}s)")
    print("counts", d["counts"], "complete", d["complete"], "unresolved endpoints", d["unresolved-endpoints"])
    print("populations", len(d["populations"]), "capabilities", len(d["capabilities"]),
          {k: len(v) for k, v in d["links"].items()})
    c = d["capabilities"].get("R-K4") or {}
    print("R-K4:", c.get("title"), "| witnesses:", len(c.get("witnesses") or []))
    print("first enlarges:", d["links"]["enlarges"][:1])
    print("first builds:", d["links"]["builds"][:1])
