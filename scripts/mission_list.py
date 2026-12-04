#!/usr/bin/env python3
"""mission_list.py R1.json OUT_DIR OUT.html — one list of every mission document, with its
status and the benefit it is tied to. Joe, 2026-12-04: "We want one clearly articulated list
of missions, where we know what the status is (open, done) and each should be linked to a
benefit. If they cannot be linked to any benefit whatsoever they should be reviewed."

R1.json is the answer of futon3c.cascade.live-r1/item-r1 for each mission id (what selection
reads), produced in a scratch JVM; this script does not compute links. Other inputs: the
mission documents' own Status lines; ~/storage/cascade-live/link-decisions.json and
link-reasons.json (accepted readings); a batch of proposals with its second reader's
verdicts (BATCH_DIR, default ~/notes/claude-27/batch-concern); the card names in
futon2/resources/wm/concern/pack-v2.json. Reads only."""
import collections, csv, glob, html, json, os, re, sys, time
r1_path, out_dir, out_html = sys.argv[1:4]
H = os.path.expanduser("~")
BATCH = os.environ.get("BATCH_DIR", H + "/notes/claude-27/batch-concern")
e = html.escape
files = sorted(set(glob.glob(H + "/code/futon*/holes/missions/M-*.md") + glob.glob(H + "/code/futon*/holes/M-*.md")))
DONE = {"CLOSED", "DONE", "COMPLETE", "COMPLETED", "SUPERSEDED", "ABANDONED", "ARCHIVED"}
def status_of(path):
    """One status per document from its own status line: done, open, or none-stated.
    Accepts '**Status:** X', 'Status: X' and '**STATUS: X**'; a lifecycle phase word
    (IDENTIFY, MAP, DERIVE, ...) is open."""
    t = open(path, errors="replace").read(4000)
    m = re.search(r"(?im)^[\s>*_#-]*status[*_]*\s*:[*_\s]*([^\n]*)", t)
    if not m: return "none stated", ""
    raw = m.group(1).strip()
    word = (re.search(r"[A-Za-z]+", raw) or [""])[0].upper() if re.search(r"[A-Za-z]+", raw) else ""
    return ("done" if word in DONE else "open"), raw[:80]
def kind_of(name):
    """A file named M-x.y is a companion document of mission M-x (a report, a runbook,
    a design note), not a mission of its own."""
    return "companion document" if "." in name else "mission"
pack = json.load(open(H + "/code/futon2/resources/wm/concern/pack-v2.json"))
NAME = {t["id"].split(":")[1]: t["name"] for t in pack["tokens"] if t["kind"] in ("benefit", "capability", "gap")}
def card(c):
    c = c.split(":")[-1]; k = c[2:] if c.startswith("R-") else c
    return "%s (%s)" % (c, NAME.get(k, "")) if NAME.get(k) else c
r1 = {r["item"]: r for r in json.load(open(r1_path))}
dec = json.load(open(H + "/storage/cascade-live/link-decisions.json"))["links"]
rea = json.load(open(H + "/storage/cascade-live/link-reasons.json"))["reasons"]
prop, verdict = {}, {}
if os.path.exists(BATCH + "/batch-14.proposals.tsv"):
    for r in list(csv.reader(open(BATCH + "/batch-14.proposals.tsv"), delimiter="\t"))[1:]: prop[r[0]] = r
    f = open(BATCH + "/batch-14.falsification.md").read() if os.path.exists(BATCH + "/batch-14.falsification.md") else ""
    for m in re.finditer(r"\| *\d+ \| `([^`]+)` .*?\*\*(HOLDS[^*]*|FAILS[^*]*)\*\*", f): verdict[m.group(1)] = m.group(2).strip(". ")
# One reader's concern reading per mission (2026-12-04 runs): mission -> primary card.
concern = {}
for f in sorted(glob.glob(H + "/storage/cascade-live/mission-list/concern-summary-*.json")):
    for m in json.load(open(f))["per"]:
        concern[m["target"]] = m
def concern_card(m):
    c = (concern.get(m) or {}).get("primary") or ""
    return c if c.split(":")[0] in ("benefit", "capability") else None
# Each benefit reading is stored with the sha256 of the mission text it read. If the
# document's text has changed since, the reading is out of date for that mission. This is
# the only case in which a reader has to be called again.
import hashlib
reading_sha = {}
for f in glob.glob(H + "/storage/cascade-live/concern-graphs/general-run-concern/concern-*.edn"):
    t = open(f, errors="replace").read()
    m1 = re.search(r':target "([^"]+)"', t); m2 = re.search(r':mission-sha256 "([0-9a-f]+)"', t); m3 = re.search(r':as-of "([^"]+)"', t)
    if m1 and m2:
        prev = reading_sha.get(m1.group(1))
        if not prev or (m3 and m3.group(1) > prev[1]): reading_sha[m1.group(1)] = (m2.group(1), m3.group(1) if m3 else "")
def reading_state(m, path):
    r = reading_sha.get(m)
    if not r: return "none"
    return "current" if hashlib.sha256(open(path, "rb").read()).hexdigest() == r[0] else "text changed since"
# Second reading of missions whose first reading named no card, against the cards, the FUTON
# rooms of the Cascade Live page and the twenty patterns (verdict: card / room-only /
# no obvious benefit).
second = {}
sp = H + "/storage/cascade-live/mission-list/second-pass.json"
if os.path.exists(sp):
    second = {r["mission"]: r for r in json.load(open(sp))}
# Ties from a mission to code (survey ML-S1, 2026-12-04): files the mission names (in the
# store as file->mission edges), commits whose message names the mission, and source files
# that name it (the last two computed from git and the checkouts, not stored).
cov = {}
cp = H + "/storage/cascade-live/mission-list/ML-S1-coverage.json"
if os.path.exists(cp): cov = json.load(open(cp))
def code_of(m):
    c = cov.get(m)
    if c is None: return None, ""
    f, g, t = c.get("store-file-edge", 0), c.get("git-commit-message", 0), c.get("source-text-mention", 0)
    return (f, g, t), ("%d files named · %d commits · %d source files" % (f, g, t) if (f or g or t) else "none found")
# Joe's own rulings on missions no card fits (a new benefit, an existing card, or discard).
rulings = {}
rp = H + "/storage/cascade-live/mission-list/joe-rulings.json"
if os.path.exists(rp):
    rulings = {r["mission"]: r for r in json.load(open(rp))["rulings"]}
ORDER = ["linked", "accepted, not loaded", "ruled by Joe", "proposed", "for Joe's review", "no card named", "no reading", "link could not be read"]
rows = []
for path in files:
    m = os.path.basename(path)[:-3]; st, raw = status_of(path); r = r1.get(m, {})
    if r.get("status") in ("refused", "error"):
        # the link could not be read just now; say so, do not file the mission elsewhere
        state, what = "link could not be read", "selection's reader answered %s: %s" % (r.get("status"), r.get("why") or "no reason given")
    elif r.get("status") == "linked":
        state, what = "linked", "; ".join(card(b) for b in (r.get("benefits") or []))
    elif m in dec:
        state, what = "accepted, not loaded", card(dec[m]["target"])
    elif m in prop:
        v = verdict.get(m); state = "proposed"
        what = card(prop[m][1]) + (" — second reader: " + v if v else "")
    elif concern_card(m):
        state = "proposed"
        what = card(concern_card(m)) + (" — earlier reason recorded: " + rea[m]["reason"] if m in rea else "")
    elif m in rulings:
        x = rulings[m]; c = x.get("proposed-card") or {}
        state = "ruled by Joe"
        if c:
            what = "%s (%s): %s — %s. Gain: %s. Not yet in the cards or the store." % (
                x["ruling"], x["date"], c.get("title", ""), c.get("id", ""), c.get("gain", ""))
        else:
            what = "%s (%s): %s. %s Not yet written to the store." % (
                x["ruling"], x["date"], card(x.get("card", "")), x.get("specific", ""))
    elif m in second and second[m]["verdict"] == "card":
        state = "proposed"
        what = card(second[m]["card"]) + " — second reading; room: %s; pattern: %s" % (second[m]["room"], second[m]["pattern"])
    elif m in second:
        x = second[m]; state = "for Joe's review"
        what = "%s. No card fits. Room: %s; pattern: %s. It would be this benefit if listed: %s" % (
            x["verdict"], x["room"], x["pattern"], x.get("would-be-benefit") or x.get("note") or "")
    elif m in concern:
        c = concern[m]; sec = ", ".join(card(x) for x in (c.get("secondary") or []))
        state = "no card named"
        what = ("reader named " + c["primary"] + "; " if c.get("primary") else "reader's main statement did not pass the quote check; ") + \
               ("secondary: " + sec if sec else "no secondary") + ("; earlier reason recorded: " + rea[m]["reason"] if m in rea else "")
    else:
        state, what = "no reading", ("earlier reason recorded: %s" % rea[m]["reason"] if m in rea else "")
    rows.append({"mission": m, "kind": kind_of(m), "repo": path.split("/code/")[1].split("/")[0], "status": st, "status-line": raw,
                 "link": state, "benefit": what, "path": path,
                 "code": code_of(m)[0], "code-text": code_of(m)[1], "reading": reading_state(m, path)})
os.makedirs(out_dir, exist_ok=True)
json.dump({"generated": time.strftime("%Y-%m-%dT%H:%MZ", time.gmtime()), "rows": rows}, open(out_dir + "/missions.json", "w"), indent=1)
with open(out_dir + "/missions.tsv", "w") as f:
    w = csv.writer(f, delimiter="\t"); w.writerow(["mission", "repo", "status", "link", "benefit", "status-line"])
    for r in rows: w.writerow([r[k] for k in ("mission", "repo", "status", "link", "benefit", "status-line")])
cnt = collections.Counter((r["link"], r["status"]) for r in rows)
def tbl(head, body):
    return "<table><tr>%s</tr>%s</table>" % ("".join("<th>%s</th>" % h for h in head), "".join("<tr>%s</tr>" % "".join("<td>%s</td>" % c for c in r) for r in body))
summary = tbl(["benefit link", "open", "done", "no status stated", "all"],
              [[e(k)] + [cnt.get((k, s), 0) for s in ("open", "done", "none stated")] + [sum(v for (a, _), v in cnt.items() if a == k)] for k in ORDER]
              + [["<b>all</b>"] + [sum(v for (_, s2), v in cnt.items() if s2 == s) for s in ("open", "done", "none stated")] + [len(rows)]])
ms = [r for r in rows if r["kind"] == "mission"]
def tied(st, i): return sum(1 for r in ms if r["status"] == st and r["code"] and r["code"][i])
def anyt(st): return sum(1 for r in ms if r["status"] == st and r["code"] and any(r["code"]))
codesum = "<h2>Tied to code</h2><p>For each mission (companion documents left out): the files it names, which substrate-2 holds as edges from file to mission; the commits whose message names it; and the source files that name it. The last two are computed from git and the checkouts and are not stored. A tie says the mission and the code refer to each other. It does not show that the code was written for the mission or that it shipped.</p>" + tbl(
    ["", "open", "done"],
    [["missions", sum(1 for r in ms if r["status"] == "open"), sum(1 for r in ms if r["status"] == "done")],
     ["names files that are in the store", tied("open", 0), tied("done", 0)],
     ["named in a commit message", tied("open", 1), tied("done", 1)],
     ["named in source text", tied("open", 2), tied("done", 2)],
     ["any of the three", anyt("open"), anyt("done")],
     ["none of the three", sum(1 for r in ms if r["status"] == "open") - anyt("open"), sum(1 for r in ms if r["status"] == "done") - anyt("done")]])
nstale = [r["mission"] for r in rows if r["reading"] == "text changed since"]
stale_note = "<h2>Readings out of date</h2><p>%d of %d documents have text that changed after their benefit was read%s. Only these need a reader again; everything else on this page is taken from the documents and the store when the page is made.</p>" % (
    len(nstale), len(rows), (": " + ", ".join(e(x) for x in nstale[:40]) + (" …" if len(nstale) > 40 else "")) if nstale else "")
sections = ""
EXPL = {"linked": "Tied to a named benefit in the store. This is what the machine's selection reads.",
        "accepted, not loaded": "A link Joe accepted is in the decision file but has not reached the store.",
        "proposed": "One reader on 2026-12-04 named the card this mission serves. Not accepted. Where a second reader tried to show the row wrong, the verdict is given. An earlier recorded reason, such as 'stale', is shown beside it.",
        "for Joe's review": "Two readings found no card on the list that fits. The second reader placed the mission in a room of the Cascade Live page and under one of the twenty patterns, and says what benefit it would be if it were listed. Joe decides: add a benefit, or discard the mission.",
        "ruled by Joe": "Joe has said what benefit this mission serves. Where that is a new benefit, its card is drafted and is not yet in the cards the machine reads, so the mission is not yet selectable.",
        "link could not be read": "When this page was made, the function selection uses refused or failed for this mission. The row is not filed under any other heading. The next rebuild asks again.",
        "no card named": "A reader read the mission and its main statement names no benefit or capability card. These go to a second reading against the FUTON rooms of the Cascade Live page and the twenty patterns; only what still has no benefit after that goes to Joe.",
        "no reading": "Nobody has recorded what this document is for."}
for k in ORDER:
    sub = sorted([r for r in rows if r["link"] == k], key=lambda r: (r["status"] != "open", r["mission"]))
    if not sub: continue
    sections += "<h2 id='%s'>%s (%d)</h2><p>%s</p>" % (re.sub(r"[^a-z]+", "-", k.split(",")[0]), e(k[0].upper() + k[1:]), len(sub), EXPL[k])
    sections += tbl(["mission", "status", "benefit or reason", "tied to code", "where"], [["<b>%s</b>%s" % (e(r["mission"]), " <i>(companion document)</i>" if r["kind"] != "mission" else ""), "<span class='%s'>%s</span>" % (r["status"].split()[0], r["status"]), e(r["benefit"]) + (" <span class='none'>[text changed since the reading]</span>" if r["reading"] == "text changed since" else ""), e(r["code-text"]), e(r["repo"])] for r in sub])
page = """<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>Missions: status and benefit</title>
<style>body{font:16px/1.5 Georgia,serif;max-width:62rem;margin:2rem auto;padding:0 1rem;color:#222}
h1{font-size:1.6rem}h2{font-size:1.2rem;margin-top:2rem;border-bottom:1px solid #ccc}
table{border-collapse:collapse;margin:.8rem 0;font-size:.86rem}td,th{border:1px solid #bbb;padding:.25rem .5rem;vertical-align:top;text-align:left}
th{background:#f0f0f0}.open{color:#0a5}.done{color:#888}.none{color:#b60}</style>
<h1>Missions: status and benefit</h1>
<p>One list of every mission document in FUTON, with whether it is open or done and which benefit it is tied to.
A mission that cannot be tied to any benefit is to be reviewed. Whether a proposed benefit is wanted in the work queue is a
separate decision: this page is for seeing what each mission is said to be for.</p>
<p>Generated %s from %d mission documents. Status is the mission's own status line. The link is what the machine's
selection reads, then accepted and proposed readings in that order.</p>
%s
%s
%s
<p>Jump to: %s</p>
%s
<p style="font-size:.8rem;color:#666">Generator: <code>futon3c/scripts/mission_list.py</code>. Data:
<code>storage/cascade-live/mission-list/missions.tsv</code>.</p></html>""" % (
    time.strftime("%Y-%m-%d %H:%MZ", time.gmtime()), len(rows), summary, codesum, stale_note,
    " · ".join("<a href='#%s'>%s</a>" % (re.sub(r"[^a-z]+", "-", k.split(",")[0]), e(k)) for k in ORDER if any(r["link"] == k for r in rows)), sections)
open(out_html, "w").write(page)
print(len(rows), dict(collections.Counter(r["link"] for r in rows)), dict(collections.Counter(r["status"] for r in rows)))
