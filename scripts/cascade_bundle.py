#!/usr/bin/env python3
"""Assemble the cascade-live snapshot as a cached bundle, then inline it into the HTML page.

Why: the publisher used to build the full snapshot dict only to inline it into the HTML and
throw it away. Now the same sections are written to a bundle directory (one JSON file per
snapshot key plus manifest.json) that both the HTML page and the Emacs Org view
(M-x cascade-live) read. Derived sections record an inputs-sha256 over exactly the bytes they
were computed from; when the inputs are unchanged the previous file is reused instead of
recomputed. Fetched endpoints are always fetched - they are the change detector.

Reads configuration from the environment (all set by publish-cascade-snapshot.sh):
  CASCADE_WORK          dir holding the freshly fetched summary.json / graph.json / forward.json
  CASCADE_BUNDLE_DIR    bundle directory (default ~/storage/cascade-live/bundle)
  CASCADE_BASE          base URL the fetch came from (becomes the snapshot URL keys)
  CASCADE_SRC           source HTML page
  CASCADE_WIP           wip-cards.json source
  CASCADE_THESIS        apex-thesis.json source
  CASCADE_GIRAFFE       giraffe-partition-2026-11-02.json source
  CASCADE_LAYERS        layers.json source
  CASCADE_INTERMEDIATE  intermediate-theses.json source
  CASCADE_ARGUMENT_DIR  dir with apex.edn, report.bb, report.json
  CASCADE_WOW           ways-of-working declaration
  CASCADE_WOW_PROBE     ways-of-working-probe.py path
  CASCADE_WOW_RESULTS_DIR  optional probe results dir override (testing)
  CASCADE_SCRIPTS_DIR   dir holding partition-tree.py
  CASCADE_OUT           HTML output path
"""
import datetime
import hashlib
import json
import os
import pathlib
import shutil
import subprocess
import sys
import tempfile

HOME = pathlib.Path.home()
E = os.environ

WORK = pathlib.Path(E["CASCADE_WORK"])
BUNDLE = pathlib.Path(E.get("CASCADE_BUNDLE_DIR") or HOME / "storage" / "cascade-live" / "bundle")
BASE = E["CASCADE_BASE"]
SRC = E["CASCADE_SRC"]
WIP = E["CASCADE_WIP"]
THESIS = E["CASCADE_THESIS"]
GIRAFFE = E.get("CASCADE_GIRAFFE") or "/home/joe/code/futon3c/holes/excursions/giraffe-partition-2026-11-02.json"
LAYERS = E.get("CASCADE_LAYERS") or "/home/joe/code/futon3c/holes/excursions/layers.json"
INTERMEDIATE = E.get("CASCADE_INTERMEDIATE") or "/home/joe/code/futon3c/holes/excursions/intermediate-theses.json"
ARGUMENT_DIR = pathlib.Path(E["CASCADE_ARGUMENT_DIR"])
WOW_DECL = E["CASCADE_WOW"]
WOW_PROBE = E["CASCADE_WOW_PROBE"]
WOW_RESULTS = pathlib.Path(E["CASCADE_WOW_RESULTS_DIR"]) if E.get("CASCADE_WOW_RESULTS_DIR") \
    else HOME / ".cache" / "futon3c" / "ways-of-working" / "results"
SCRIPTS_DIR = E["CASCADE_SCRIPTS_DIR"]
OUT = E["CASCADE_OUT"]

NOW = datetime.datetime.now().astimezone().isoformat(timespec="seconds")
PID = str(os.getpid())


def html_escape(t: str) -> str:
    import html as _h
    return _h.escape(t, quote=True)


def sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


# Volatile fields that change on every fetch without the data changing. Hashing them made
# every derived section "changed" every minute, so nothing was ever reused (claude-5 review).
VOLATILE = {"summary": [("as-of-ms",), ("standards", "s4-evidence", "as-of")],
            "graph": [("as-of-ms",), ("cache",)]}


def stable(name: str, data: bytes) -> bytes:
    """The bytes of a fetched endpoint with its volatile timestamps removed, for input hashing."""
    paths = VOLATILE.get(name)
    if not paths:
        return data
    try:
        doc = json.loads(data)
    except ValueError:
        return data
    for path in paths:
        node = doc
        for k in path[:-1]:
            node = node.get(k) if isinstance(node, dict) else None
        if isinstance(node, dict):
            node.pop(path[-1], None)
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()


# A probe result is rewritten on every probe run with a new observation time even when its
# verdict and violations are unchanged; hash it without those stamps, so the ways-of-working
# document is rebuilt only when some way's result actually changes.  (--assemble itself reads
# the clock only to stamp ways that have no probe; the freshness checks live in the probes.)
PROBE_STAMPS = [("observed-at",), ("live", "observed-at"), ("live", "last-observation")]


def stable_probe(data: bytes) -> bytes:
    try:
        doc = json.loads(data)
    except ValueError:
        return data
    for path in PROBE_STAMPS:
        node = doc
        for k in path[:-1]:
            node = node.get(k) if isinstance(node, dict) else None
        if isinstance(node, dict):
            node.pop(path[-1], None)
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()


def inputs_sha(named_bytes) -> str:
    h = hashlib.sha256()
    for name, data in named_bytes:
        h.update(name.encode())
        h.update(b"\0")
        h.update(data)
        h.update(b"\0")
    return h.hexdigest()


def log(msg):
    print(msg, file=sys.stderr)


def write_atomic(path: pathlib.Path, data: bytes):
    tmp = path.with_name(path.name + ".tmp." + PID)
    tmp.write_bytes(data)
    os.replace(tmp, path)


def have_bb() -> bool:
    return shutil.which("bb") is not None


# ---- bundle state -----------------------------------------------------------

BUNDLE.mkdir(parents=True, exist_ok=True)
try:
    prev_manifest = json.loads((BUNDLE / "manifest.json").read_text())
except (OSError, ValueError):
    prev_manifest = {}
prev_sections = prev_manifest.get("sections") or {}

manifest_sections = {}
snapshot = {}


def bundle_bytes(filename):
    return (BUNDLE / filename).read_bytes()


def record(key, filename, data, isha, live, reused, computed_at, stale=False, error=None):
    entry = {
        "file": filename,
        "sha256": sha(data),
        "inputs-sha256": isha,
        "computed-at": computed_at,
        "reused": reused,
        "live": live,
    }
    if stale:
        entry["stale"] = True
        entry["error"] = error
    manifest_sections[key] = entry
    snapshot[key] = json.loads(data)


def prev_reusable(key, filename, isha):
    p = prev_sections.get(key) or {}
    path = BUNDLE / filename
    if p.get("inputs-sha256") != isha or not p.get("sha256") or not path.exists():
        return None
    data = path.read_bytes()
    if sha(data) != p["sha256"]:
        return None
    return p, data


def keep_previous_stale(key, filename, isha, live, err):
    p = prev_sections.get(key) or {}
    path = BUNDLE / filename
    if p.get("sha256") and path.exists():
        log(f"  {filename}: compute failed ({err}); keeping previous file, marked stale")
        record(key, filename, path.read_bytes(), isha, p.get("live"), False,
               p.get("computed-at") or NOW, stale=True, error=str(err))
        return True
    return False


def fetched_section(key, filename, src_name):
    data = (WORK / src_name).read_bytes()
    write_atomic(BUNDLE / filename, data)
    record(key, filename, data, sha(data), True, False, NOW)


def static_section(key, filename, src_path):
    data = pathlib.Path(src_path).read_bytes()
    isha = sha(data)
    reused = prev_reusable(key, filename, isha)
    if reused:
        p, data = reused
        record(key, filename, data, isha, None, True, p.get("computed-at") or NOW)
    else:
        write_atomic(BUNDLE / filename, data)
        record(key, filename, data, isha, None, False, NOW)


def derived_section(key, filename, named_inputs, compute, fatal=False):
    """compute() -> (bytes, live). Reuses the previous file when inputs are unchanged;
    on failure keeps the previous file marked stale (unless fatal or no previous file)."""
    isha = inputs_sha(named_inputs)
    reused = prev_reusable(key, filename, isha)
    if reused:
        p, data = reused
        log(f"  {filename}: inputs unchanged, reusing previous {p.get('computed-at')}")
        record(key, filename, data, isha, p.get("live"), True, p.get("computed-at") or NOW)
        return data
    try:
        data, live = compute()
    except Exception as err:
        if fatal or not keep_previous_stale(key, filename, isha, None, err):
            raise
        return bundle_bytes(filename)
    write_atomic(BUNDLE / filename, data)
    record(key, filename, data, isha, live, False, NOW)
    return data


# ---- fetched sections (always fetched: they are the change detector) --------

fetched_section(f"{BASE}/api/alpha/cascade-real", "summary.json", "summary.json")
fetched_section(f"{BASE}/api/alpha/cascade-real/graph", "graph.json", "graph.json")
fetched_section(f"{BASE}/api/alpha/forward-model", "forward.json", "forward.json")

graph = snapshot[f"{BASE}/api/alpha/cascade-real/graph"]
section_status = graph.get("section-status")
if not isinstance(section_status, dict):
    sys.exit("FATAL: graph snapshot has no section-status; refusing an ambiguous page.")
failed = sorted(k for k, v in section_status.items() if v.get("status") != "ok")
log("graph section status: " + ("all reads OK" if not failed else "FAILED " + ", ".join(failed)))

# ---- static passthrough sections -------------------------------------------

static_section("wip-cards.json", "wip-cards.json", WIP)
static_section("apex-thesis.json", "apex-thesis.json", THESIS)
static_section("giraffe-partition-2026-11-02.json", "giraffe-partition-2026-11-02.json", GIRAFFE)
static_section("layers.json", "layers.json", LAYERS)
static_section("intermediate-theses.json", "intermediate-theses.json", INTERMEDIATE)
# Substrate-2 census (way substrate-2-reflects-the-work): written on read by
# scripts/substrate2_census.py; the publisher only copies the last file, never queries futon1b.
CENSUS = E.get("CASCADE_S2_CENSUS") or str(HOME / "storage" / "cascade-live" / "substrate2-census.json")
if pathlib.Path(CENSUS).exists():
    static_section("substrate2-census.json", "substrate2-census.json", CENSUS)
else:
    snapshot["substrate2-census.json"] = None

# ---- ways-of-working (derived) ----------------------------------------------
# Only cascade-standards and draw-pile read the summary/graph fetched above; the other probes
# are refreshed on their own cadence by ways-of-working-probes.timer. The assembled document
# reads the declaration plus every declared probe's result file, so those are the inputs.

def wow_inputs():
    named = [("decl", pathlib.Path(WOW_DECL).read_bytes()),
             ("summary", stable("summary", (WORK / "summary.json").read_bytes())),
             ("graph", stable("graph", (WORK / "graph.json").read_bytes()))]
    try:
        decl = json.loads(named[0][1])
        probes = sorted({w.get("probe", "none") for w in decl.get("ways", [])})
    except ValueError:
        probes = []
    # cascade-standards and draw-pile are recomputed here from summary+graph, so their result
    # files are a function of inputs already hashed; including them would make the section
    # hash its own output. The other probes' result files are genuine external inputs.
    for p in probes:
        if p in ("cascade-standards", "draw-pile", "none"):
            continue
        path = WOW_RESULTS / (p + ".json")
        named.append(("probe:" + p, stable_probe(path.read_bytes()) if path.exists() else b""))
    return named


def wow_compute():
    rdir = ["--results-dir", str(WOW_RESULTS)] if E.get("CASCADE_WOW_RESULTS_DIR") else []
    ok = True
    for p in ("cascade-standards", "draw-pile"):
        r = subprocess.run(["python3", WOW_PROBE, WOW_DECL, "--run", p,
                            "--summary", str(WORK / "summary.json"),
                            "--graph", str(WORK / "graph.json")] + rdir)
        if r.returncode != 0:
            ok = False
    out = WORK / "wow.json"
    if ok:
        r = subprocess.run(["python3", WOW_PROBE, WOW_DECL, str(out), "--assemble"] + rdir)
        if r.returncode != 0:
            ok = False
    if not ok:
        log("  ways-of-working probe failed; the panel will say so")
        return b"null", None
    return out.read_bytes(), None


wow_bytes = derived_section("ways-of-working-live.json", "ways-of-working-live.json",
                            wow_inputs(), wow_compute)

# ---- argument group (derived): report, source, meta -------------------------
# The argument labelling is live when Babashka is available to recompute it; otherwise the
# committed report.json is a typed, visibly marked snapshot fallback. Recompute happens on a
# copy in WORK so futon7 is not left dirty. All three files share one inputs sha.

argument_inputs = [
    ("apex.edn", (ARGUMENT_DIR / "apex.edn").read_bytes()),
    ("report.bb", (ARGUMENT_DIR / "report.bb").read_bytes()),
    ("report.json", (ARGUMENT_DIR / "report.json").read_bytes()),
    ("wow", wow_bytes),
]
argument_isha = inputs_sha(argument_inputs)
argument_live = None


def argument_compute():
    global argument_live
    arg_work = WORK / "argument"
    arg_work.mkdir(exist_ok=True)
    shutil.copy(ARGUMENT_DIR / "apex.edn", arg_work)
    shutil.copy(ARGUMENT_DIR / "report.bb", arg_work)
    (arg_work / "wow.json").write_bytes(wow_bytes)
    live = False
    if have_bb():
        r = subprocess.run(["bb", "report.bb", "apex.edn", "wow.json"],
                           cwd=arg_work, capture_output=True)
        if r.returncode == 0 and (arg_work / "report.json").exists():
            live = True
    if live:
        report = (arg_work / "report.json").read_bytes()
    else:
        log("  argument report could not be regenerated; using committed report.json as a snapshot")
        report = (ARGUMENT_DIR / "report.json").read_bytes()
    if have_bb():
        src = subprocess.run(
            ["bb", "-e",
             "(require (quote [cheshire.core :as json]) (quote [clojure.edn :as edn]))"
             "(let [g (edn/read-string (slurp (first *command-line-args*)))]"
             " (print (json/generate-string (select-keys g [:nodes :edges]))))",
             str(ARGUMENT_DIR / "apex.edn")],
            capture_output=True)
        source = src.stdout if src.returncode == 0 and src.stdout else b"null"
    else:
        source = b"null"
    argument_live = live
    meta = json.dumps({"live": live}).encode() + b"\n"
    return {"argument-report.json": (report, live),
            "argument-source.json": (source, None),
            "argument-meta.json": (meta, None)}


reusable_argument = all(prev_reusable(k, f, argument_isha) for k, f in
                        (("argument-report.json", "argument-report.json"),
                         ("argument-source.json", "argument-source.json"),
                         ("argument-meta.json", "argument-meta.json")))
if reusable_argument:
    for key in ("argument-report.json", "argument-source.json", "argument-meta.json"):
        p, data = prev_reusable(key, key, argument_isha)
        log(f"  {key}: inputs unchanged, reusing previous {p.get('computed-at')}")
        record(key, key, data, argument_isha, p.get("live"), True, p.get("computed-at") or NOW)
else:
    try:
        results = argument_compute()
    except Exception as err:
        results = None
        for key in ("argument-report.json", "argument-source.json", "argument-meta.json"):
            if not keep_previous_stale(key, key, argument_isha, None, err):
                raise
    if results:
        for key, (data, live) in results.items():
            write_atomic(BUNDLE / key, data)
            record(key, key, data, argument_isha, live, False, NOW)

# ---- partition-tree (derived; fatal on failure, as before) ------------------
# claude-16's tickets tree, regrown from the graph just fetched.

def partition_compute():
    out = WORK / "partition-tree.json"
    r = subprocess.run(["python3", str(pathlib.Path(SCRIPTS_DIR) / "partition-tree.py"),
                        str(WORK / "graph.json"), str(out)])
    if r.returncode != 0:
        raise RuntimeError("partition-tree.py failed")
    return out.read_bytes(), None


derived_section("partition-tree.json", "partition-tree.json",
                [("graph", stable("graph", (WORK / "graph.json").read_bytes()))],
                partition_compute, fatal=True)

# ---- manifest (written last, atomically) -------------------------------------

manifest = {"generated-at": NOW, "sections": manifest_sections}
write_atomic(BUNDLE / "manifest.json", json.dumps(manifest, indent=1, sort_keys=True).encode() + b"\n")
n_reused = sum(1 for s in manifest_sections.values() if s["reused"])
log(f"bundle {BUNDLE}: {len(manifest_sections)} sections, {n_reused} reused")

# ---- inline the same bundle files into the HTML page -------------------------
# The renderer is untouched: every panel still reads exactly the JSON the live endpoints
# returned, and page and bundle cannot disagree because both read these bytes.

html = pathlib.Path(SRC).read_text()
stamp = NOW

anchor = 'var BASE="http://localhost:7070";'
if anchor not in html:
    sys.exit("FATAL: BASE anchor not found - the source page changed shape.")

html = html.replace(anchor, anchor + "\n  var CASCADE_SNAPSHOT=" + json.dumps(snapshot)
                    + ";\n  var SNAPSHOT_AT=" + json.dumps(stamp) + ";", 1)

hook = "  function requestJSON(name,url,optional){"
if hook not in html:
    sys.exit("FATAL: requestJSON hook not found - the source page changed shape.")
html = html.replace(hook, hook + """
    if(typeof CASCADE_SNAPSHOT!=="undefined" && Object.prototype.hasOwnProperty.call(CASCADE_SNAPSHOT,url)){
      var snap=CASCADE_SNAPSHOT[url];
      if(snap===null && !optional) return Promise.reject(new Error(name+" absent from snapshot"));
      return Promise.resolve(snap);
    }""", 1)

html = html.replace("<title>Pipeline Pattern Cascade — LIVE (regenerated)</title>",
                    "<title>Pipeline Pattern Cascade — snapshot</title>", 1)
html = html.replace("</header>",
                    '<div class="sub">Static snapshot of the live cascade, generated '
                    + stamp + ' from <code>' + BASE + '</code>. '
                    + 'Regenerate: <code>futon3c/scripts/publish-cascade-snapshot.sh</code></div></header>', 1)

# ---- Cascade Live drawn on the harness, thick edges (claude-14, 2026-11-29) --------------
# Joe: rebuild the about page's harness figure "with thick edges as Cascade Live" on this page.
# The figure is drawn at publish time by cascade_harness_figure.py; if it cannot be drawn the
# page says so in its place (an honest hole), and the rest of the page is published as before.
harness_svg = BUNDLE / "harness-thick.svg"
hr = subprocess.run(["python3", str(pathlib.Path(SCRIPTS_DIR) / "cascade_harness_figure.py"), str(harness_svg)],
                    capture_output=True, text=True, timeout=180)
if hr.returncode == 0 and harness_svg.exists():
    harness_body = harness_svg.read_text()
    side = harness_svg.with_suffix(".json")
    if side.exists():  # the click-through data (box -> this page's sections); read by the clickpath script
        harness_body += '\n<script>window.HARNESS = ' + side.read_text().replace("</", "<\\/") + ';</script>'
    log("harness figure: " + hr.stdout.strip())
else:
    harness_body = ('<p><b>Harness figure not drawn:</b> ' + html_escape((hr.stderr or hr.stdout)[-400:])
                    + '</p>')
    log("harness figure FAILED: " + (hr.stderr or hr.stdout)[-400:])
harness_section = (
    '<section class="panel" id="harness-thick" style="margin:18px auto;max-width:2100px;padding:12px;overflow-x:auto">'
    '<h2>Cascade Live on the harness</h2>'
    '<p class="sub">The War Machine harness of <a href="https://hyperreal.enterprises/about.html">the about page</a> '
    '(the same boxes and wires, from p4ng/empirics-futon), redrawn as our process: each box and wire says what '
    'realises it when Joe and the agents work on FUTON items toward benefits. The stages wear the xiaoxiang colours (perceive blue, '
    'believe orange, evaluate green, select yellow, act pink), and a wire takes the colour of the stage it leaves. '
    'Its width says how far our process realises it: thick, realised; thinner, partly (by hand, or for some items); '
    'thin dotted, no concrete realisation yet. Box edges say the same: solid green, dashed amber, dotted grey. Labels on a wire: the terms it '
    'carries, and any way of working that watches it (&#10003; holding, &#10007;n violations). Hover a box or a wire '
    'for the detail. Underneath, the capabilities placed in each stage and how many items build each. The mapping is a '
    'draft (work-grammar/harness-map.json, stage-placement.json) for Joe to correct.</p>'
    + harness_body + '</section>')
# ---- FUTON as one pattern: the harness as a cascade of squares (claude-14, 2026-11-29) ----------
sq = subprocess.run(["python3", str(pathlib.Path(SCRIPTS_DIR) / "cascade_pattern_squares.py"), str(BUNDLE / "futon-one-pattern.html")],
                    capture_output=True, text=True, timeout=180)
if sq.returncode == 0:
    squares_section = (BUNDLE / "futon-one-pattern.html").read_text()
    log("pattern squares: " + sq.stdout.strip())
else:
    squares_section = '<p><b>Pattern squares not drawn:</b> ' + html_escape((sq.stderr or sq.stdout)[-400:]) + '</p>'
    log("pattern squares FAILED: " + (sq.stderr or sq.stdout)[-400:])
html = html.replace("</header>", "</header>\n" + harness_section + "\n" + squares_section, 1)

# atomic publish: never let a reader see a half-written page
out_path = pathlib.Path(OUT)
tmp_out = out_path.with_name(out_path.name + ".tmp." + PID)
tmp_out.write_text(html)
os.replace(tmp_out, out_path)
print(f"wrote {OUT} ({len(html)} bytes), snapshot at {stamp}")
