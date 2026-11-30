#!/usr/bin/env python3
"""Cascade Live drawn on the harness, with thick labelled edges (claude-14, 2026-11-29).

    python3 cascade_harness_figure.py OUT.svg

Joe, 2026-11-29: leave the about page's harness figure as it is (the reference for the War
Machine) and rebuild it "with thick edges as Cascade Live" on /wip/pipeline-pattern-cascade.html.

Boxes and stages: p4ng/empirics-futon/control-stages.edn (the about figure's own source).
Wires and the terms they carry: p4ng/empirics-futon/aif-lean-dag.edn :registry-vs-lean :edges.
What each box and wire is in our process (R realised / P partly / - none) and which way of
working sits on it: ~/storage/cascade-live/work-grammar/harness-map.json (a draft for Joe).
Way results: the cascade bundle's ways-of-working-live.json. Capabilities per stage and their
item counts: work-grammar/stage-placement.json and relation.json.

Every edge is drawn thick and carries its label on the line: the terms, and any way of working
on it with its violation count. Hovering a box or an edge shows the rest. Nothing is typed in
here by hand except layout; a missing input is a visible failure, never an empty figure.
"""
import html, json, os, subprocess, sys

HOME = os.path.expanduser("~")
P4NG = os.environ.get("P4NG", f"{HOME}/code/p4ng")
WG = os.environ.get("CASCADE_WORK_GRAMMAR", f"{HOME}/storage/cascade-live/work-grammar")
BUNDLE = os.environ.get("CASCADE_BUNDLE_DIR", f"{HOME}/storage/cascade-live/bundle")
GREEK = {"mu": "μ", "pi": "π", "eps": "ε", "Pi": "Π", "tau": "τ", "zeta": "ζ"}
COL = {"R": "#0f6e56", "P": "#a8741a", "-": "#b3ada2"}
FILL = {"R": "#e3f1ec", "P": "#f7ecd8", "-": "#f1efea"}
# the stage ranks in the xiaoxiang colours (futon3c packages/xiang-client/chat/style.css), Joe 2026-11-29;
# a wire takes the colour of the stage it leaves, and its status is drawn by width and dash
STAGE_COL = {"PERCEIVE": "#2a78d6", "BELIEVE": "#eb6834", "EVALUATE": "#1baf7a", "SELECT": "#eda100", "ACT": "#e87ba4"}
WIDTH = {"R": 11, "P": 6, "-": 2.5}
BOX_DASH = {"R": "", "P": ' stroke-dasharray="7 4"', "-": ' stroke-dasharray="2 4"'}


def edn(path):
    out = subprocess.run(["bb", "-e", "(require '[cheshire.core :as j]) (println (j/generate-string "
                          f"(clojure.edn/read-string {{:default (fn [_ v] (str v))}} (slurp \"{path}\"))))"],
                         capture_output=True, text=True, timeout=60)
    if out.returncode:
        sys.exit(f"cannot read {path}: {out.stderr[-300:]}")
    return json.loads(out.stdout)


def term(t):
    t = t.lstrip(":")
    return "-".join(GREEK.get(p, p) for p in t.split("-"))


def esc(s):
    return html.escape(str(s), quote=True)


def main(out_path):
    cs = edn(f"{P4NG}/empirics-futon/control-stages.edn")
    dag = edn(f"{P4NG}/empirics-futon/aif-lean-dag.edn")
    hm = json.load(open(f"{WG}/harness-map.json"))
    rel = json.load(open(f"{WG}/relation.json"))
    sp = json.load(open(f"{WG}/stage-placement.json"))
    wow = json.load(open(f"{BUNDLE}/ways-of-working-live.json"))
    # the war-room constraint that governs each mechanism (futon-2026's factoring, WR-8: generated data)
    fac = edn(f"{P4NG}/empirics-futon/r-wr-factoring.edn")
    governs = {}
    for e in fac.get("edges", []):
        r = str(e.get("r", "")).lstrip(":").rstrip("′″‴")
        w = str(e.get("wr", "")).lstrip(":")
        if w and w not in governs.setdefault(r, []):
            governs[r].append(w)
    ways = {w["id"]: w for w in wow["ways"]}

    stages = cs["stages"]
    nodes = {n["node"]: n for n in cs["nodes"]}
    if "SCAN" not in nodes:
        nodes["SCAN"] = {"node": "SCAN", "stage": stages[-1], "band": "assurance",
                         "label": "Scan observation model (learned)"}
    edges = []
    for e in dag["registry-vs-lean"]["edges"]:
        f, t = e["from"].lstrip(":"), e["to"].lstrip(":")
        terms = []
        for x in e.get("terms", []):
            if term(x["term"]) not in terms:
                terms.append(term(x["term"]))
        edges.append({"from": f, "to": t, "terms": terms, "lean": str(e.get("class", "")).lstrip(":")})

    # ways placed on boxes and wires
    on = {}
    for wid, w in hm["ways"].items():
        for target in w["on"]:
            on.setdefault(target, []).append(wid)

    def way_tag(wid):
        w = ways.get(wid, {})
        live = w.get("live") or {}
        inv, n = live.get("invariant"), live.get("violation-count") or 0
        mark = "✓" if inv == "holding" else ("✗" if inv == "failing" else "?")
        return f"{wid} {mark}{n if mark == '✗' else ''}", w

    # ---- layout: one column per stage; loop band above, assurance band below
    M, BW, BH, GAP, RP, TOP = 30, 210, 54, 170, 104, 84
    pitch = BW + GAP
    col = {}
    for band in ("loop", "assurance"):
        for s in stages:
            col[(band, s)] = [n for n in nodes.values()
                              if n["stage"] == s and str(n.get("band", "loop")).lstrip(":") == band]
    loop_rows = max(len(col[("loop", s)]) for s in stages)
    ass_top = TOP + loop_rows * RP + 40
    ass_rows = max(len(col[("assurance", s)]) for s in stages)
    cap_top = ass_top + ass_rows * RP + 36
    pos = {}
    for band, top in (("loop", TOP), ("assurance", ass_top)):
        for c, s in enumerate(stages):
            for r, n in enumerate(col[(band, s)]):
                pos[n["node"]] = (M + c * pitch, top + r * RP)
    W = M * 2 + len(stages) * BW + (len(stages) - 1) * GAP + 50  # room for the last column's capability lines

    # ---- Cascade Live overlay: capabilities per stage, with item counts
    nd, ed = rel["nodes"], rel["edges"]
    builds = {}
    for s, r_, o, _ in ed:
        if r_ == "builds":
            builds[o] = builds.get(o, 0) + 1
    caps = {}
    for k, st in sp["capabilities"].items():
        caps.setdefault(st, []).append(k)
    nben = sum(1 for k in nd if k.startswith("benefit:"))
    cap_lines = {s: [] for s in stages + ["assurance"]}
    for st, ks in caps.items():
        for k in sorted(ks, key=lambda x: (len(x), x)):
            t = nd.get(f"capability:{k}", {}).get("title", "")
            cap_lines[st].append(f"{k} ({builds.get(f'capability:{k}', 0)} items) {t}")
    cap_lines["EVALUATE"].insert(0, f"{nben} benefits (the preferences)")
    cap_rows = max(len(v) for v in cap_lines.values()) + 1
    H = cap_top + 24 + cap_rows * 16 + 40 + 16 * (len(cap_lines["assurance"]) and 2)

    o = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="100%" style="min-width:1700px" '
         f'font-family="ui-sans-serif,system-ui,sans-serif" font-size="12">',
         '<style>.e{fill:none;stroke-linecap:round;opacity:.5}.e:hover{opacity:.95}'
         '.lab{font-size:10px;paint-order:stroke;stroke:#fffdf7;stroke-width:3px}'
         '.b{cursor:pointer}.b:hover rect{stroke-width:3}.b.on rect{stroke-width:4;filter:drop-shadow(0 0 5px #5e4b9a)}'
         '.rv{cursor:pointer}.rv:hover circle{stroke-width:3}</style>',
         f'<rect x="0" y="0" width="{W}" height="{H}" fill="#fffdf7"/>',
         f'<text x="{M}" y="18" font-size="11" fill="#5f5b52">A wire takes the colour of the stage it leaves. '
         'Width and dash give our process: thick = realised, thinner = partly, dotted = not yet; '
         'boxes: solid green edge = realised, dashed amber = partly, dotted grey = not yet. Hover for terms, Lean status and process.</text>']
    for c, s in enumerate(stages):
        x = M + c * pitch
        sc = STAGE_COL.get(s, "#5f5b52")
        o.append(f'<rect x="{x - 14}" y="{TOP - 50}" width="{BW + 28}" height="{cap_top - TOP + 30}" rx="10" '
                 f'fill="{sc}" fill-opacity=".07"/>')
        o.append(f'<rect x="{x}" y="{TOP - 44}" width="{BW}" height="24" rx="5" fill="{sc}"/>'
                 f'<text x="{x + BW / 2}" y="{TOP - 27}" text-anchor="middle" font-weight="700" fill="#fff" '
                 f'letter-spacing="1">{esc(s)}</text>')
    o.append(f'<line x1="{M}" x2="{W - M}" y1="{ass_top - 20}" y2="{ass_top - 20}" stroke="#d8d3c8" '
             f'stroke-dasharray="4 4"/><text x="{M}" y="{ass_top - 26}" fill="#5f5b52" font-size="11">'
             'assurance and learning</text>')

    # ---- edges first (under the boxes)
    def anchor(n, side):
        x, y = pos[n]
        return (x + BW, y + BH / 2) if side == "R" else (x, y + BH / 2) if side == "L" else \
               (x + BW / 2, y + BH) if side == "B" else (x + BW / 2, y)

    def cubic(p0, p1, p2, p3, t=0.5):
        return tuple((1 - t) ** 3 * a + 3 * (1 - t) ** 2 * t * b + 3 * (1 - t) * t * t * c + t ** 3 * d
                     for a, b, c, d in zip(p0, p1, p2, p3))

    seen_pair = {}
    labels = []
    for e in edges:
        f, t = e["from"], e["to"]
        if f not in pos or t not in pos:
            continue
        key = f"{f}->{t}"
        m = hm["wires"].get(key, {"status": "-", "process": "no concrete realisation"})
        st = m["status"]
        k = seen_pair.get((f, t), 0)
        seen_pair[(f, t)] = k + 1
        (fx, fy), (tx, ty) = pos[f], pos[t]
        if tx > fx:
            p0, p3 = anchor(f, "R"), anchor(t, "L")
            dx = (p3[0] - p0[0]) / 2
            p1, p2 = (p0[0] + dx, p0[1]), (p3[0] - dx, p3[1])
        elif tx < fx:
            p0, p3 = anchor(f, "B"), anchor(t, "B")
            dip = 40 + abs(fx - tx) * 0.08
            p1, p2 = (p0[0], p0[1] + dip), (p3[0], p3[1] + dip)
        else:
            p0, p3 = anchor(f, "R"), anchor(t, "R")
            bulge = 36 + abs(fy - ty) * 0.25
            p1, p2 = (p0[0] + bulge, p0[1]), (p3[0] + bulge, p3[1])
        d = f"M{p0[0]:.0f},{p0[1]:.0f} C{p1[0]:.0f},{p1[1]:.0f} {p2[0]:.0f},{p2[1]:.0f} {p3[0]:.0f},{p3[1]:.0f}"
        wtags = [way_tag(w)[0] for w in on.get(key, [])]
        tip = (f"{key}: carries {', '.join(e['terms'])} · Lean: {e['lean']} · our process ({st}): "
               f"{m['process']}" + (f" · ways: {'; '.join(wtags)}" if wtags else ""))
        dash = ' stroke-dasharray="1 7"' if st == "-" else ""
        wc = STAGE_COL.get(nodes[f]["stage"], "#7a756c")
        o.append(f'<path class="e" d="{d}" stroke="{wc}" stroke-width="{WIDTH[st]}"{dash}>'
                 f'<title>{esc(tip)}</title></path>')
        mx, my = cubic(p0, p1, p2, p3)
        if st == "-" and not wtags:
            continue  # absent wires: drawn thin and dotted, their terms on hover only
        labels.append((mx, my, " ".join(e["terms"]) + ("  " + " · ".join(wtags) if wtags else ""), wc, tip))
    for mx, my, text, wc, tip in labels:
        o.append(f'<text class="lab" x="{mx:.0f}" y="{my + 3:.0f}" text-anchor="middle" fill="{wc}" font-weight="600">'
                 f'<title>{esc(tip)}</title>{esc(text)}</text>')

    # ---- boxes
    for n, (x, y) in pos.items():
        b = hm["boxes"].get(n, {"status": "-", "process": "not mapped"})
        st = b["status"]
        lab = (nodes[n].get("label") or "").split(" (")[0]
        wtags = [way_tag(w)[0] for w in on.get(n, [])]
        tip = f"{n} {nodes[n].get('label', '')} · our process ({st}): {b['process']}" + \
              (f" · governed by {', '.join(governs[n])}" if governs.get(n) else "") + \
              (f" · ways: {'; '.join(wtags)}" if wtags else "")
        nmod = len(b.get("modules", []))
        tip += f" · click: show the {nmod} section(s) of this page it stands on" if nmod else " · click: no section of this page shows it yet"
        o.append(f'<g class="b" data-box="{esc(n)}" onclick="location.hash=\'box={esc(n)}\'"><title>{esc(tip)}</title>'
                 f'<rect x="{x}" y="{y}" width="{BW}" height="{BH}" rx="6" fill="{FILL[st]}" stroke="{COL[st]}" stroke-width="2"{BOX_DASH[st]}/>'
                 f'<text x="{x + 8}" y="{y + 18}" font-weight="600">{esc(n)} <tspan font-weight="400">{esc(lab[:28])}</tspan></text>'
                 f'<text x="{x + 8}" y="{y + 36}" font-size="10" fill="#5f5b52">{esc(b["process"][:37] + ("…" if len(b["process"]) > 37 else ""))}</text>')
        if wtags:
            o.append(f'<text x="{x + BW - 6}" y="{y - 4}" text-anchor="end" font-size="10" fill="#9a382f">{esc(" · ".join(wtags))}</text>')
        if governs.get(n):
            o.append(f'<text x="{x + 4}" y="{y - 4}" font-size="10" font-weight="700" fill="#5e4b9a">'
                     f'<title>{esc("governed by " + ", ".join(governs[n]) + " (futon-2026 factoring, p4ng empirics-futon/r-wr-factoring.edn)")}</title>'
                     f'{esc(" ".join(governs[n]))}</text>')
        o.append('</g>')

    # ---- the Cascade Live overlay
    o.append(f'<text x="{M}" y="{cap_top}" font-weight="700">Cascade Live in each stage: capabilities '
             f'(from stage-placement.json, a draft) and how many items build each</text>')
    for c, s in enumerate(stages):
        x = M + c * pitch
        for i, line in enumerate(cap_lines[s]):
            o.append(f'<text x="{x}" y="{cap_top + 22 + i * 16}" font-size="11">{esc(line[:48])}</text>')
    y = cap_top + 22 + cap_rows * 16 + 8
    if cap_lines["assurance"]:
        o.append(f'<text x="{M}" y="{y}" font-size="11"><tspan font-weight="600">assurance: </tspan>'
                 f'{esc("   ".join(cap_lines["assurance"]))}</text>')
    # ---- the renga (verses 2-7), folded in: a numbered badge on the box each verse stands on, joined in order
    rv = [v for v in hm.get("renga", {}).get("verses", []) if v["box"] in pos]
    pts = [(pos[v["box"]][0] + BW - 4, pos[v["box"]][1] + BH - 2) for v in rv]
    if len(pts) > 1:
        o.append('<path d="M' + " L".join(f"{x:.0f},{y:.0f}" for x, y in pts) + '" fill="none" stroke="#5e4b9a" '
                 'stroke-width="2" stroke-dasharray="6 5" opacity=".55"/>')
    RC = {"holding": "#0f6e56", "failing": "#a8741a", "hole": "#b3423a"}
    for v, (x, y) in zip(rv, pts):
        tipv = f"Renga verse {v['n']}: {v['title']} · way: {v['way']} · THEN: {v['then']}" + (f" · {v['break']}" if v.get("break") else "")
        o.append(f'<g class="rv" onclick="location.hash=\'box={esc(v["box"])}\'"><title>{esc(tipv)}</title>'
                 f'<circle cx="{x}" cy="{y}" r="11" fill="#fff" stroke="{RC.get(v["state"], "#5e4b9a")}" stroke-width="2"'
                 f'{" stroke-dasharray=\"3 2\"" if v["state"] == "hole" else ""}/>'
                 f'<text x="{x}" y="{y + 4}" text-anchor="middle" font-size="11" font-weight="700" fill="#5e4b9a">{esc(v["n"])}</text></g>')
    o.append('</svg>')
    open(out_path, "w").write("\n".join(o))
    # the data the page's click-through reads (box -> sections, the verse on it)
    side = {"boxes": {n: {"title": f"{n} {nodes[n].get('label', '')}", "status": hm["boxes"].get(n, {}).get("status", "-"),
                          "process": hm["boxes"].get(n, {}).get("process", "not mapped"),
                          "modules": hm["boxes"].get(n, {}).get("modules", []),
                          "governed": governs.get(n, []), "ways": [way_tag(w)[0] for w in on.get(n, [])]} for n in pos},
            "verses": {v["box"]: v for v in rv}}
    json.dump(side, open(os.path.splitext(out_path)[0] + ".json", "w"), ensure_ascii=False)
    counts = {}
    for e in edges:
        st = hm["wires"].get(f"{e['from']}->{e['to']}", {"status": "-"})["status"]
        counts[st] = counts.get(st, 0) + 1
    print(json.dumps({"out": out_path, "boxes": len(pos), "wires": len(edges), "wires-by-status": counts}))


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "/tmp/harness-thick.svg")
