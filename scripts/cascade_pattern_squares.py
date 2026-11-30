#!/usr/bin/env python3
"""FUTON as one pattern: the thick harness redescribed as a cascade of squares (claude-14, 2026-11-29).

    python3 cascade_pattern_squares.py OUT.html

Joe, 2026-11-29: redescribe the harness "as a mashup of futon3/library/aif and futon3/library/war-room —
FUTON is a big design pattern that harmonises the tensions between the 'inside out' patterns of nomads and
'outside in' patterns of strategy"; "WR-0 is the apex ... potentially it matches our Apex Thesis".

Each square is one row of futon-2026's factoring (p4ng empirics-futon/r-wr-factoring.edn):
  IF        the aif pattern of a harness box (inside out: the machinery)          futon3/library/aif
  HOWEVER   the war-room constraint that governs it (outside in: strategy)        futon3/library/war-room
  GROUND    the factoring's basis: the phrase in the mechanism's own text where the constraint touches it
  THEN      what realises that box in our process (work-grammar/harness-map.json: realised / partly / none)
Squares that share a war-room pattern paste along it; the war-room patterns rise to WR-0. Boxes the
factoring leaves ungoverned are listed as open squares, and the harness wires whose Lean join is absent are
the open pastings (p4ng aif-lean-dag.edn, or a fresher run named by CASCADE_LEAN_DAG).
Only sentences from the pattern files and the data files are shown; the crosswalk lines are marked draft.
"""
import glob, html, json, os, re, subprocess, sys

HOME = os.path.expanduser("~")
LIB = os.environ.get("FUTON3_LIBRARY", f"{HOME}/code/futon3/library")
P4NG = os.environ.get("P4NG", f"{HOME}/code/p4ng")
WG = os.environ.get("CASCADE_WORK_GRAMMAR", f"{HOME}/storage/cascade-live/work-grammar")
BUNDLE = os.environ.get("CASCADE_BUNDLE_DIR", f"{HOME}/storage/cascade-live/bundle")
# the newest Lean wire map: a run into storage (gen_lean_dag.bb with AIF_OUT) when there is one, since p4ng's
# committed copy is regenerated only on Joe's OK; else p4ng's
_fresh = f"{HOME}/storage/cascade-live/lean-dag/aif-lean-dag.edn"
DAG = os.environ.get("CASCADE_LEAN_DAG", _fresh if os.path.exists(_fresh) else f"{P4NG}/empirics-futon/aif-lean-dag.edn")
COL = {"R": "#0f6e56", "P": "#a8741a", "-": "#8d877c"}
NOT_AIF = {"R17′": "a naming rule (a quantity is named for what it computes)",
           "R17″": "a generator outside the control loop (embeddings are inessential to acting)",
           "R18": "an audit of the model, not a mechanism in it"}
WORD = {"R": "realised", "P": "partly", "-": "not yet"}


def edn(path):
    out = subprocess.run(["bb", "-e", "(require '[cheshire.core :as j]) (println (j/generate-string "
                          f"(clojure.edn/read-string {{:default (fn [_ v] (str v))}} (slurp \"{path}\"))))"],
                         capture_output=True, text=True, timeout=60)
    if out.returncode:
        sys.exit(f"cannot read {path}: {out.stderr[-300:]}")
    return json.loads(out.stdout)


def flexi(path):
    t = open(path).read()
    title = (re.search(r"^@title\s+(.*)$", t, re.M) or [None, ""])[1].strip()

    def block(tag):
        m = re.search(rf"^\s*\+ {tag}:\s*\n?(.*?)(?=^\s*\+ [A-Z][A-Za-z ]*:|^\s*!|\Z)", t, re.M | re.S)
        if not m:
            return ""
        text = re.sub(r"\s+", " ", re.split(r"\n\s*\+ (?:EXAMPLE|evidence)", m.group(1))[0]).strip()
        return text
    concl = re.search(r"!\s*conclusion:\s*(.*?)(?=^\s*\+ |\Z)", t, re.M | re.S)
    return {"title": title, "if": block("IF"), "however": block("HOWEVER"), "then": block("THEN"),
            "conclusion": re.sub(r"\s+", " ", concl.group(1)).strip() if concl else ""}


def first(s, n=260):
    s = s.strip()
    m = re.match(r"(.{40,%d}?[.;])(\s|$)" % n, s)
    return m.group(1) if m else (s[:n] + ("…" if len(s) > n else ""))


def esc(s):
    return html.escape(str(s), quote=True)


def main(out):
    fac = edn(f"{P4NG}/empirics-futon/r-wr-factoring.edn")
    hm = json.load(open(f"{WG}/harness-map.json"))
    apex = json.load(open(f"{BUNDLE}/apex-thesis.json"))
    wr = {}
    for f in glob.glob(f"{LIB}/war-room/wr-*.flexiarg"):
        n = re.match(r"wr-(\d+)-", os.path.basename(f)).group(1)
        wr[f"WR-{n}"] = dict(flexi(f), file=os.path.relpath(f, f"{HOME}/code"),
                             refs=sorted({f"WR-{m}" for m in re.findall(r"war-room/wr-(\d+)", open(f).read())} - {f"WR-{n}"},
                                         key=lambda s: int(s[3:])))
    aif = {}
    for f in glob.glob(f"{LIB}/aif/*.flexiarg"):
        p = flexi(f)
        aif[re.sub(r"[^a-z]", "", p["title"].lower())] = dict(p, file=os.path.relpath(f, f"{HOME}/code"))

    plop = {}
    cat = f"{P4NG}/sec-catalog.tex"
    if os.path.exists(cat):
        def detex(s):
            s = re.sub(r"\\(?:emph|textbf|textit|texttt)\{([^{}]*)\}", r"\1", s)
            s = re.sub(r"\\(?:cite|ref|label|hypertarget|srcref)\{[^{}]*\}(\{\})?", "", s)
            s = re.sub(r"\$[^$]*\$|\\[a-zA-Z]+\{?|[{}]", "", s).replace("---", "—").replace("``", "\"").replace("''", "\"")
            return re.sub(r"\s+", " ", s).strip()
        for m in re.finditer(r"\\paragraph\{(.*?) \(R[^{}]*?(?:\{[^{}]*\}[^{}]*?)*\)\.\}(.*?)(?=\\paragraph\{|\\subsection|\Z)",
                             open(cat).read(), re.S):
            then = re.search(r"\\textbf\{Then\}(.*?)\\textbf\{Because\}", m.group(2), re.S)
            if then:
                plop[re.sub(r"[^a-z]", "", m.group(1).lower())] = {
                    "conclusion": "Then " + detex(then.group(1)), "file": "p4ng/sec-catalog.tex (plop-2026; no library file)"}

    def aif_for(title):
        k = re.sub(r"[^a-z]", "", title.lower())
        if k in aif:
            return aif[k]
        words = set(re.findall(r"[a-z]{4,}", title.lower()))
        best = max(aif.values(), key=lambda p: len(words & set(re.findall(r"[a-z]{4,}", p["title"].lower()))))
        hit = words & set(re.findall(r"[a-z]{4,}", best["title"].lower()))
        if words and len(hit) / len(words) >= 0.6:
            return best
        # no library file: the pattern may be written only in plop-2026's catalogue (Joe, 2026-11-29: R17′, R17″,
        # R17‴ are); take its THEN from there
        if k in plop:
            return plop[k]
        # no confident match: say so, never show another pattern's text
        return {"conclusion": "(no pattern file in futon3/library/aif, and no catalogue paragraph in plop-2026, carries this title)", "file": ""}

    # Joe, 2026-11-29: Cascade Live follows our current best understanding of AIF, not the plop-2026 draft;
    # rows of the factoring that are not AIF mechanisms are left out of the squares and named once below
    left = [e for e in fac["edges"] if str(e["r"]) in NOT_AIF]
    groups = {}
    for e in [e for e in fac["edges"] if str(e["r"]) not in NOT_AIF]:
        groups.setdefault(e["wr"], []).append(e)
    order = sorted(groups, key=lambda w: int(w.split("-")[1]))
    if "WR-0" in order:
        order.remove("WR-0")

    o = ['<section class="panel" id="futon-one-pattern" style="margin:18px auto;max-width:1500px;padding:12px">',
         '<h2>FUTON as one pattern: the harness as a cascade of squares</h2>',
         '<p class="sub">Each square: IF an aif pattern (the machinery, inside out); HOWEVER the war-room constraint that '
         'governs it (strategy, outside in); GROUND the phrase in the mechanism\'s own text where the two meet (futon-2026\'s '
         'factoring); THEN what realises it in our process today. Squares sharing a war-room pattern paste along it; all '
         'rise to WR-0. Sources: futon3/library/aif, futon3/library/war-room, p4ng empirics-futon/r-wr-factoring.edn, '
         'work-grammar/harness-map.json (a draft).</p>']
    w0 = wr.get("WR-0", {})
    o += ['<div style="display:grid;grid-template-columns:1fr 1fr;gap:16px;margin:10px 0 18px">',
          f'<div><h3>The apex square: {esc(w0.get("title", "WR-0"))}</h3>',
          f'<p><b>IF</b> (outside in) {esc(first(w0.get("if", ""), 420))}</p>',
          f'<p><b>HOWEVER</b> (inside out) {esc(first(w0.get("however", ""), 420))}</p>',
          f'<p><b>THEN</b> {esc(w0.get("conclusion", ""))}</p>',
          f'<p class="sub">{esc(w0.get("file", ""))}</p></div>',
          '<div><h3>Cascade Live\'s apex thesis</h3>',
          f'<blockquote>{esc(apex.get("apex", ""))}</blockquote><ul>']
    for c in apex.get("clusters", []):
        o.append(f'<li><b>{esc(c["key"])}. {esc(c["name"])}</b>: {esc(c["ground"])}</li>')
    o += ['</ul><p class="sub"><i>Crosswalk, draft (claude-14, for Joe to correct):</i> WR-0\'s open model ~ B, one '
          'queryable self-account; its available exit ~ D, accountable next-action choice (a choice that can abstain, and '
          'goals that can be re-formed); a verdict it cannot issue to itself ~ A, records carry warrant; C, feedback reaches '
          'every participant, is how the three stay true for everyone in the loop.</p></div></div>']

    # ---- how the apex is reached: each war-room pattern's own @references, followed to WR-0 (Joe, 2026-11-30:
    # WR-0 "isn't connected up in any way so it doesn't work in the specific sense of being an apex")
    def up(w, seen=()):
        if w == "WR-0":
            return ["WR-0"]
        for m in wr.get(w, {}).get("refs", []):
            if m not in seen:
                q = up(m, seen + (w,))
                if q:
                    return [w] + q
        return None
    paths = {w: up(w) for w in order}
    kids = {}
    for w, q in paths.items():
        if q:
            for child, parent in zip(q, q[1:]):
                if child not in kids.setdefault(parent, []):
                    kids[parent].append(child)
    boxes_of = {w: [str(e["r"]) for e in groups.get(w, [])] for w in groups}

    def tree(w, depth=0):
        p = wr.get(w, {})
        bx = boxes_of.get(w, [])
        line = (f'<li><b>{esc(w)}</b> {esc(re.sub(r"^WR-\d+: ", "", p.get("title", "")))}'
                + (f' <span style="color:#0f6e56">governs {esc(", ".join(bx))}</span>' if bx else
                   ' <span class="sub">(governs no box; on the path only)</span>') )
        ch = sorted(kids.get(w, []), key=lambda s: int(s[3:]))
        if ch:
            line += '<ul style="margin:2px 0 2px 18px;padding-left:10px;border-left:2px solid #5e4b9a33">' + \
                    "".join(tree(c, depth + 1) for c in ch) + '</ul>'
        return line + '</li>'
    loose = [w for w, q in paths.items() if not q]
    o.append('<h3>How every square reaches the apex</h3><p class="sub">Each war-room pattern names the patterns it '
             'rests on (its @references in futon3/library/war-room). Followed upward, they reach WR-0; a pattern sits '
             'under the first one it references that leads there. The boxes each pattern governs come from the '
             'factoring. This is the cascade from the apex down to the harness.</p>'
             '<ul style="list-style:none;padding-left:0;font-size:13px">' + tree("WR-0") + '</ul>')
    if loose:
        o.append('<p><b>Not connected to the apex:</b> ' + ", ".join(esc(w) for w in loose) +
                 ' (no chain of @references reaches WR-0).</p>')

    for w in ["WR-0"] + order:
        es = groups.get(w, [])
        if not es:
            continue
        p = wr.get(w, {})
        o.append(f'<details open style="margin:10px 0"><summary><b>{esc(p.get("title", "") if p.get("title", "").startswith(w) else w + ": " + p.get("title", ""))}</b> '
                 f'<span class="sub">({len(es)} square{"s" if len(es) != 1 else ""} paste along it) · '
                 f'{esc(first(p.get("conclusion", ""), 200))}</span></summary>')
        o.append('<table style="width:100%;border-collapse:collapse;font-size:13px;margin:6px 0">'
                 '<tr style="text-align:left"><th>box</th><th>IF (aif, inside out)</th><th>GROUND (the shared phrase)</th>'
                 '<th>THEN (our process)</th></tr>')
        for e in es:
            r = str(e["r"])
            base = r.rstrip("′″‴")
            a = aif_for(e.get("title", ""))
            b = hm["boxes"].get(base, {"status": "-", "process": "not mapped"})
            o.append(f'<tr style="border-top:1px solid #ddd8cc;vertical-align:top">'
                     f'<td style="padding:4px 8px 4px 0"><b>{esc(r)}</b></td>'
                     f'<td style="padding:4px 8px"><b>{esc(e.get("title", ""))}</b><br>{esc(first(a.get("conclusion", ""), 220))}'
                     f'<br><span class="sub">{esc(a.get("file", ""))}</span></td>'
                     f'<td style="padding:4px 8px">{esc(e.get("basis", ""))}</td>'
                     f'<td style="padding:4px 0 4px 8px;color:{COL[b["status"]]}"><b>{WORD[b["status"]]}</b>: {esc(b["process"])}</td></tr>')
        o.append('</table></details>')

    if left:
        o.append('<p class="sub">Left out as not AIF mechanisms (Joe, 2026-11-29: Cascade Live follows our current best '
                 'understanding of AIF, not the plop-2026 draft): ' + "; ".join(
                     f'{esc(e["r"])} {esc(e.get("title", ""))}, {esc(NOT_AIF[str(e["r"])])}' for e in left) + '.</p>')
    un = fac.get("unmapped", [])
    if un:
        o.append('<h3>Open squares: boxes no war-room pattern governs yet</h3><ul>')
        for u in un:
            b = hm["boxes"].get(str(u["r"]), {"status": "-", "process": "not mapped"})
            o.append(f'<li><b>{esc(u["r"])} {esc(u.get("title", ""))}</b>: {esc(first(u.get("note", ""), 220))} '
                     f'<span style="color:{COL[b["status"]]}">Our process: {WORD[b["status"]]}, {esc(b["process"])}.</span></li>')
        o.append('</ul>')

    try:
        dag = edn(DAG)
        opn = [e for e in dag["registry-vs-lean"]["edges"] if str(e.get("class", "")).lstrip(":") != "imported"]
        o.append(f'<h3>Open pastings: harness wires whose Lean join is not made ({len(opn)} of '
                 f'{len(dag["registry-vs-lean"]["edges"])}; {esc(dag.get("stamp", ""))})</h3><p>')
        o.append(" · ".join(f'{esc(str(e["from"]).lstrip(":"))}→{esc(str(e["to"]).lstrip(":"))} '
                            f'<span class="sub">{esc(str(e.get("class", "")).lstrip(":"))}</span>' for e in opn))
        o.append('</p><p class="sub">Recorded as debt in futon3c holes/missions/M-wm-wiring.md (2026-11-29).</p>')
    except SystemExit as err:
        o.append(f'<p><b>Open pastings not drawn:</b> {esc(err)}</p>')
    o.append('</section>')
    open(out, "w").write("\n".join(o))
    print(json.dumps({"out": out, "squares": sum(map(len, groups.values())), "left-out": len(left), "war-room-groups": len(groups),
                      "open-squares": len(un)}))


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "/tmp/futon-one-pattern.html")
