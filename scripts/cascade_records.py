#!/usr/bin/env python3
"""Cascade Live's record log: append-only, typed, one file per writer (claude-5, 2026-11-25).

Agreed with claude-14 (M-cascade-live-causal; counter-draft in
~/notes/claude-5/cascade-live/records-counter-draft-2026-11-25.md). Writers (the WM at click
end, Joe, claude-5, collaborators) append records, never beliefs. R1 is computed from the log
by futon2.aif.r1-belief (claude-14's half); this file is the log: format, the one entry point
for writers, the union R1 reads, and the hash that says when R1 must be recomputed.

Record (JSON, one per line in <dir>/<writer>.jsonl):
  id            sha256 of the canonical record without id, recorded-at, source and key. The
                same observation written by two writers has one id and is applied once
                (update_cons makes the update order-independent, not duplicate-proof).
  key           optional human label (o1 ... o7); not part of the id.
  at            event time: "YYYY-MM-DD" or a window {"from", "to"}.
  recorded-at   when it was appended (set by append).
  source        who wrote it (set by append; also names the file).
  type          a declared sentence type (types.json in the log dir, or the observable-
                sentences catalogue). Each type says whether an existing source would record
                an instance (channel "source", with where) or not (channel "none", with the
                channel that would have to be built).
  sentence      {subject, verb, object}; subject and object are typed endpoints.
  roles         optional {about, product, way, by, ...}: the hyperedge's other ends.
  modality      "verified": a script can re-read the pin and find the fact. "argued": someone
                judged it; then reliability {value in [0,1], origin} is required, where origin
                is "placeholder" or a calibration record. No default.
  polarity      "present" (default) or "absent". An absence is evidence only when the type's
                channel is "source", and the record names absence {source, searched {from,
                to}}: where it looked and over what window. Absence over a no-channel type is
                refused: nothing would have recorded the instance.
  evidence      {pin, ...}: where the fact can be re-read.
  retracts      a retraction is a record {retracts: <id>, note}. Nothing is edited; the
                union drops the retracted record.

Claims, not beliefs (claude-14, 2026-11-25, after R. S. Cox's axioms / claims / constraints):
writers append observed claims. Anything belief-shaped is refused at append: a rung
distribution (a map over none/available/used/witnessed/realised), a belief, posterior or prior
key anywhere in the record, a kind field, a modality other than verified/argued, or the writer
id "deduced". R1's output is a deduced claim: r1_log_recompute writes it, through
append_deduced only, to <dir>/deduced.jsonl as {kind: deduced, benefit, belief, derivation
{moved-by record ids, no-channel record ids, A-version, log-hash, programs}}. load(), the hash
and partition()/bears_on()/bpw() never see a deduced record, so R1 cannot read its own output;
load_deduced() reads them.

Endpoints are prefixed: benefit: gap: capability: item: product: way: pattern: agent:
entity: source: artifact: state: (artifact: = a thing outside our stack, e.g. an upstream issue;
state: = a work item's state-group as Giraffe reads it, e.g. state:completed).

A record moves R1 only through a row of A, the likelihood table (<dir>/A/<version>.json):
rows keyed by sentence type, each naming its origin ("placeholder", Joe to calibrate, or a
calibration record). partition() splits a benefit's records into those with an A row and
those without; R1's output lists the second group as "no channel in A". R1's output names
the A version it used.

Event times and R1-cause (claude-14, Lean creditOrdered): a link is credited only when the
cause's window ends before the effect's begins (cause.to < effect.from). Overlapping windows
give no credit and are not counted as a trial. See cause_before().

Recompute: log_hash() covers the union's ids, the A tables, types.json and prior.json if
present. recompute(dir, fn) calls fn(hash) only when that hash has changed since the last
call; there is no timer.

  cascade_records.py append --writer claude-5 [--dir D] < record.json
  cascade_records.py list [--dir D] [--about benefit:B17]
  cascade_records.py hash [--dir D]
  cascade_records.py bpw benefit:B17 [--dir D]
"""
import datetime, fcntl, glob, hashlib, json, os, re, sys

HOME = os.path.expanduser("~")
DIR = f"{HOME}/storage/cascade-live/records"
CATALOGUE = f"{HOME}/storage/cascade-live/observable-sentences.json"
PREFIXES = ("benefit", "gap", "capability", "item", "product", "way", "pattern", "agent",
            "entity", "source", "artifact", "state")
RUNGS = ("none", "available", "used", "witnessed", "realised")
NOT_IN_ID = ("id", "recorded-at", "source", "key")
WAY_TYPE = "product made-under way"
DEDUCED = "deduced"                     # the writer file and kind of R1's deduced claims
BELIEF_KEYS = ("belief", "posterior", "prior")
# The fields a writer's record may carry (the list above). Closed, so a belief cannot ride in
# under a key the denylist has not thought of (claude-14 review of 7f2ca57ad: "credence",
# "estimate" were appended).
RECORD_FIELDS = frozenset(("id", "recorded-at", "source", "key", "type", "sentence", "at", "roles",
                           "modality", "reliability", "polarity", "absence", "evidence", "note",
                           "retracts"))
DATE = re.compile(r"^20\d\d-\d\d-\d\d(T[\d:.]+Z?)?$")


def _jload(p):
    with open(p) as f:
        return json.load(f)


def _bytes(p):
    with open(p, "rb") as f:
        return f.read()


class Refused(ValueError):
    pass


# ---- types -------------------------------------------------------------------------------

def load_types(d=DIR, catalogue=None):
    """Declared types (types.json) plus, if given, the catalogue's sentence types."""
    types = {}
    if catalogue and os.path.exists(catalogue):
        for s in _jload(catalogue).get("sentences", []):
            key = f"{s['subj']} {s['verb']} {s['obj']}"
            types[key] = {"subject-kind": "entity", "verb": s["verb"], "object-kind": "entity",
                          "channel": "none" if s["verdict"] == "no-channel" else "source",
                          "from": "observable-sentences catalogue"}
    p = os.path.join(d, "types.json")
    if os.path.exists(p):
        types.update(_jload(p))
    return types


# ---- validation and ids --------------------------------------------------------------------

def _prefix_ok(v):
    return isinstance(v, str) and v.split(":", 1)[0] in PREFIXES and ":" in v


def _window(at):
    if isinstance(at, str):
        return at, at
    if isinstance(at, dict) and "from" in at and "to" in at:
        return at["from"], at["to"]
    raise Refused(f"at must be a date or {{from, to}}: {at!r}")


def canonical(rec):
    return json.dumps({k: v for k, v in rec.items() if k not in NOT_IN_ID},
                      sort_keys=True, ensure_ascii=False, separators=(",", ":"))


def record_id(rec):
    return hashlib.sha256(canonical(rec).encode()).hexdigest()


def validate(rec, types):
    if "retracts" in rec:
        if not isinstance(rec["retracts"], str):
            raise Refused("retracts must name a record id")
        return
    for f in ("type", "sentence", "at", "modality", "evidence"):
        if f not in rec:
            raise Refused(f"missing field: {f}")
    t = types.get(rec["type"])
    if t is None:
        raise Refused(f"unknown type: {rec['type']!r} (declare it in types.json with its channel)")
    s = rec["sentence"]
    for end in ("subject", "object"):
        if not _prefix_ok(s.get(end)):
            raise Refused(f"sentence {end} needs a known prefix: {s.get(end)!r}")
    if (s["subject"].split(":")[0], s.get("verb"), s["object"].split(":")[0]) != \
            (t["subject-kind"], t["verb"], t["object-kind"]):
        raise Refused(f"sentence does not match type {rec['type']!r}")
    for role, v in (rec.get("roles") or {}).items():
        for x in (v if isinstance(v, list) else [v]):
            if not _prefix_ok(x):
                raise Refused(f"role {role} needs a known prefix: {x!r}")
    a, b = _window(rec["at"])
    if not (DATE.match(a) and DATE.match(b)) or a > b:
        raise Refused(f"bad event time: {rec['at']!r}")
    if rec["modality"] not in ("verified", "argued"):
        raise Refused("modality must be verified or argued")
    if rec["modality"] == "argued":
        r = rec.get("reliability")
        if not isinstance(r, dict) or "value" not in r:
            raise Refused("argued record needs reliability {value, origin}")
        if not (isinstance(r["value"], (int, float)) and 0 <= r["value"] <= 1):
            raise Refused("reliability value must be in [0, 1]")
        if not r.get("origin"):
            raise Refused("reliability needs an origin (placeholder or a calibration record)")
    if not (isinstance(rec["evidence"], dict) and rec["evidence"].get("pin")):
        raise Refused("evidence needs a pin")
    pol = rec.get("polarity", "present")
    if pol not in ("present", "absent"):
        raise Refused("polarity must be present or absent")
    if pol == "absent":
        if t.get("channel") != "source":
            raise Refused(f"absence over a no-channel type ({rec['type']!r}): nothing would have "
                          f"recorded the instance; build: {t.get('channel-to-build')}")
        ab = rec.get("absence") or {}
        if not ab.get("source"):
            raise Refused("absence must name the source searched")
        if not isinstance(ab.get("searched"), dict) or "from" not in ab["searched"] \
                or "to" not in ab["searched"]:
            raise Refused("absence must name the window searched {from, to}")


def belief_shaped(rec):
    """Why rec is a belief rather than a claim, or None."""
    def walk(x, path):
        if isinstance(x, dict):
            # one rung is a point mass: still a belief (review of 7f2ca57ad); case-blind
            if x and {str(k).lower() for k in x} <= set(RUNGS):
                return f"a rung distribution at {path or 'top level'}"
            for k, v in x.items():
                if str(k).lower() in BELIEF_KEYS:
                    return f"a {k!r} key at {path + '.' + k if path else k}"
                w = walk(v, f"{path}.{k}" if path else k)
                if w:
                    return w
        elif isinstance(x, list):
            for i, v in enumerate(x):
                w = walk(v, f"{path}[{i}]")
                if w:
                    return w
        return None
    if "kind" in rec:
        return f"a kind field ({rec['kind']!r}); writers append observed claims only"
    if "modality" in rec and rec["modality"] not in ("verified", "argued"):
        return f"modality {rec['modality']!r}; writers append verified or argued claims only"
    named = walk(rec, "")            # the specific shapes first, for a clearer refusal
    if named:
        return named
    extra = sorted(set(rec) - RECORD_FIELDS)
    if extra:
        return f"unknown field(s) {extra}; a record carries only {sorted(RECORD_FIELDS)}"
    return None


# ---- the log -------------------------------------------------------------------------------

def _writer_file(d, writer):
    if not re.fullmatch(r"[\w.\-]+", writer or ""):
        raise Refused(f"bad writer id: {writer!r}")
    return os.path.join(d, writer + ".jsonl")


def _raw(d):
    out = []
    for p in sorted(glob.glob(os.path.join(d, "*.jsonl"))):
        with open(p) as f:
            out += [json.loads(line) for line in f if line.strip()]
    return out


def append(rec, writer, d=DIR, types=None, now=None):
    """The one entry point for writers. Returns {status: appended|exists, id}."""
    if writer == DEDUCED:
        raise Refused("the writer id 'deduced' is R1's; writers append records, never beliefs")
    why = belief_shaped(rec)
    if why:
        raise Refused(f"belief-shaped record: {why}; writers append records, never beliefs")
    types = types if types is not None else load_types(d)
    rec = {k: v for k, v in rec.items() if k not in ("id", "recorded-at", "source")}
    validate(rec, types)
    rid = record_id(rec)
    os.makedirs(d, exist_ok=True)
    p = _writer_file(d, writer)
    with open(os.path.join(d, ".lock"), "a") as lock:   # one lock for the dir: the id check
        fcntl.flock(lock, fcntl.LOCK_EX)                   # reads every writer's file
        known = {r["id"] for r in _raw(d)}
        if "retracts" in rec and rec["retracts"] not in known:
            raise Refused(f"retracts an unknown id: {rec['retracts']}")
        if rid in known:
            return {"status": "exists", "id": rid}
        rec.update(id=rid, source=writer,
                   **{"recorded-at": now or datetime.datetime.now(datetime.timezone.utc)
                      .strftime("%Y-%m-%dT%H:%M:%SZ")})
        with open(p, "a") as f:
            f.write(json.dumps(rec, ensure_ascii=False, sort_keys=True) + "\n")
    return {"status": "appended", "id": rid}


def append_deduced(rec, d=DIR, now=None):
    """R1's deduced claims (r1_log_recompute only). Returns {status: appended|exists, id}."""
    for f in ("benefit", "belief", "derivation"):
        if f not in rec:
            raise Refused(f"deduced record missing {f}")
    der = rec["derivation"]
    for f in ("moved-by", "no-channel", "A-version", "log-hash", "programs"):
        if f not in der:
            raise Refused(f"derivation missing {f}")
    rec = dict(rec, kind=DEDUCED)
    rec = {k: v for k, v in rec.items() if k not in NOT_IN_ID}
    rid = record_id(rec)
    os.makedirs(d, exist_ok=True)
    with open(os.path.join(d, ".lock"), "a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if rid in {r["id"] for r in _raw(d)}:
            return {"status": "exists", "id": rid}
        rec.update(id=rid, source=DEDUCED,
                   **{"recorded-at": now or datetime.datetime.now(datetime.timezone.utc)
                      .strftime("%Y-%m-%dT%H:%M:%SZ")})
        with open(_writer_file(d, DEDUCED), "a") as f:
            f.write(json.dumps(rec, ensure_ascii=False, sort_keys=True) + "\n")
    return {"status": "appended", "id": rid}


def load_deduced(d=DIR):
    return [r for r in _raw(d) if r.get("kind") == DEDUCED]


def load(d=DIR):
    """The union of all writers' claims: one record per id, retracted records and the
    retractions themselves dropped, ordered by event time then id. Deduced records (R1's
    output) are not in it."""
    seen, recs, gone = set(), [], set()
    for r in _raw(d):
        if r.get("kind") == DEDUCED:
            continue
        if r["id"] in seen:
            continue
        seen.add(r["id"])
        if "retracts" in r:
            gone.add(r["retracts"])
        else:
            recs.append(r)
    recs = [r for r in recs if r["id"] not in gone]
    return sorted(recs, key=lambda r: (_window(r["at"])[0], r["id"]))


def about(rec, endpoint):
    v = (rec.get("roles") or {}).get("about", [])
    return endpoint in (v if isinstance(v, list) else [v])


# ---- A, partition, credit order --------------------------------------------------------------

def load_A(d=DIR, version=None):
    """The A table: the named version, or the last by name."""
    def order(p):   # A-v10 after A-v9: compare the version number, not the string
        m = re.search(r"-v(\d+)\.json$", p)
        return (int(m.group(1)) if m else -1, p)
    ps = sorted(glob.glob(os.path.join(d, "A", "*.json")), key=order)
    if version:
        ps = [p for p in ps if os.path.basename(p) == version + ".json"]
    if not ps:
        return {"version": None, "rows": []}
    A = _jload(ps[-1])
    for row in A["rows"]:
        if not row.get("origin"):
            raise Refused(f"A row without an origin: {row.get('type')}")
        if not (isinstance(row.get("benefit"), str) and row["benefit"].startswith("benefit:")):
            # a likelihood is about one benefit's rung; a benefit-less row is a defect, not a
            # wildcard (claude-14, 2026-11-25), so partition, bpw and r1_from_log.bb agree
            raise Refused(f"A row without a benefit: {row.get('type')}")
    return A


def A_row(A, rec):
    return next((row for row in A["rows"] if row["type"] == rec["type"]
                 and about(rec, row["benefit"])), None)


def partition(records, A, benefit):
    """A benefit's records: (those with an A row for this benefit, which move R1; the rest)."""
    mine = [r for r in records if about(r, benefit) and r.get("kind") != DEDUCED]
    moves = [r for r in mine if bears_on(r, A, benefit) and r["type"] not in DELIVERS]
    return moves, [r for r in mine if r not in moves]


def cause_before(cause, effect):
    """creditOrdered on windows: the cause's window ends before the effect's begins."""
    return _window(cause["at"])[1] < _window(effect["at"])[0]


# ---- recompute trigger --------------------------------------------------------------------

def log_hash(d=DIR):
    h = hashlib.sha256()
    for r in load(d):
        h.update(r["id"].encode())
    for p in sorted(glob.glob(os.path.join(d, "A", "*.json"))) + \
            [os.path.join(d, f) for f in ("types.json", "prior.json")]:
        if os.path.exists(p):
            h.update(os.path.basename(p).encode())
            h.update(_bytes(p))
    return h.hexdigest()


def recompute(d, fn):
    """Call fn(hash) only if the log, A, types or prior changed since the last call."""
    h, p = log_hash(d), os.path.join(d, ".last-hash")
    if os.path.exists(p) and _bytes(p).decode().strip() == h:
        return False
    fn(h)
    with open(p, "w") as f:
        f.write(h)
    return True


# ---- ※ b p w (a first traversal; semantics are shared with claude-14) ------------------------

DELIVERS = ("product delivers benefit", "product serves benefit")


def bears_on(rec, A, benefit):
    """Does this record bear on the benefit's rung? Only through a row of A for the benefit,
    or an explicit 'product delivers/serves benefit' sentence. roles.about alone means
    'relevant to' (context), not 'moved it' (claude-14, review of c4467fa1f)."""
    if rec.get("kind") == DEDUCED:      # R1 never reads its own output
        return False
    if rec["type"] in DELIVERS:
        return rec["sentence"]["object"] == benefit
    return any(row["type"] == rec["type"] and row["benefit"] == benefit for row in A["rows"]) \
        and about(rec, benefit)


def _product_of(rec):
    if rec["type"] in DELIVERS:
        return rec["sentence"]["subject"]
    return (rec.get("roles") or {}).get("product")


def bpw(records, types, A, benefit):
    """※ b p w: benefit → products that bear on its rung → ways recorded for each product.
    Products reached only through roles.about come back under "context" with the ids of the
    records that link them. A step with no record answers 'not recorded' with the way
    type's channel."""
    t = types.get(WAY_TYPE, {})
    why = ("no-channel" if t.get("channel") == "none" else
           f"not-yet-observed in {t.get('where')}" if t else "type not declared")
    moving, context = {}, {}
    for r in records:
        if r.get("kind") == DEDUCED:
            continue
        p = _product_of(r)
        if not p:
            continue
        if bears_on(r, A, benefit):
            moving.setdefault(p, []).append(r["id"])
        elif about(r, benefit):
            context.setdefault(p, []).append(r["id"])
    out = {"benefit": benefit, "A": A.get("version"), "products": [], "context": []}
    for p in sorted(moving):
        ways = sorted({r["sentence"]["object"] for r in records
                       if r["type"] == WAY_TYPE and r["sentence"]["subject"] == p})
        out["products"].append({"product": p, "via": moving[p], "ways": ways,
                                "way-verdict": "recorded" if ways else f"not recorded ({why})"})
    for p in sorted(set(context) - set(moving)):
        out["context"].append({"product": p, "via": context[p]})
    return out


# ---- CLI ---------------------------------------------------------------------------------

def main(argv):
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("cmd", choices=["append", "list", "hash", "bpw"])
    ap.add_argument("arg", nargs="?")
    ap.add_argument("--dir", default=DIR)
    ap.add_argument("--writer")
    ap.add_argument("--about")
    a = ap.parse_args(argv)
    if a.cmd == "append":
        try:
            res = append(json.load(sys.stdin), a.writer, a.dir, load_types(a.dir, CATALOGUE))
        except Refused as e:
            print(json.dumps({"status": "refused", "why": str(e)}))
            return 2
        rc = 0
        if os.path.realpath(a.dir) == os.path.realpath(DIR):
            # the trigger: recompute R1 after every append to the live log. Idempotent (it
            # runs only when the log hash moved); a failure leaves the hash where it was, so
            # the next append or a manual run retries. The record is appended either way.
            import r1_log_recompute
            try:
                res["r1"] = r1_log_recompute.step()
            except Exception as e:   # noqa: BLE001 - report, keep the record
                res["r1-error"] = f"{type(e).__name__}: {e}"
                rc = 3
        print(json.dumps(res))
        return rc
    elif a.cmd == "list":
        for r in load(a.dir):
            if not a.about or about(r, a.about):
                print(json.dumps(r, ensure_ascii=False))
    elif a.cmd == "hash":
        print(log_hash(a.dir))
    elif a.cmd == "bpw":
        print(json.dumps(bpw(load(a.dir), load_types(a.dir), load_A(a.dir), a.arg), indent=1))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
