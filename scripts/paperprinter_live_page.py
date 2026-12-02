#!/usr/bin/env python3
"""Generate the canonical PaperPrinter reconstruction tracker.

The rigor axis is read from the latest accepted APM grammar ledger.  Hazel
reconstruction state is a separate overlay read from retained pilot manifests.
No state is inferred from rendered proof prose.
"""
from __future__ import annotations

import csv
import datetime as dt
import html
import json
import os
from pathlib import Path
import tempfile


HOME = Path.home()
ENDGAME = HOME / "storage" / "apm-endgame"
HARNESS = HOME / "storage" / "cascade-live" / "hazel-harness" / "paperprinter"
INTAKE = HARNESS / "intake.json"
OUT = Path(os.environ.get(
    "PAPERPRINTER_LIVE_OUT",
    "/var/www/zone.hyperreal.enterprises/wip/paperprinter-live.html",
))

LEVEL_CLASS = {0: "l0", 1: "l1", 2: "l2", 3: "l3", 4: "l4"}
FAMILY_NAMES = {
    "binding": "Binding",
    "reference": "Reference and reasons",
    "discourse": "Discourse",
    "locality": "Locality",
    "vocabulary": "Vocabulary",
    "truth": "Truth",
}


def read_tsv(path: Path) -> list[dict[str, str]]:
    with path.open(encoding="utf-8", newline="") as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def latest_head() -> Path:
    candidates = [p.parent for p in ENDGAME.glob("head-*/grammar-ledger.tsv")
                  if (p.parent / "subrule-ledger.tsv").is_file()]
    if not candidates:
        raise RuntimeError("no accepted head with grammar and subrule ledgers")
    return max(candidates, key=lambda p: (p / "grammar-ledger.tsv").stat().st_mtime)


def level_number(text: str) -> int:
    try:
        value = int((text or "0").split()[0])
    except (ValueError, IndexError):
        value = 0
    return min(4, max(0, value))


def load_json(path: Path) -> dict:
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return {}


def reconstruction() -> dict[str, dict]:
    pilot = HARNESS / "r1-r11-pilot"
    manifest = load_json(pilot / "manifest.json")
    composition = load_json(pilot / "r11-r12-composition.json")
    tree_comparison = load_json(pilot / "tree-comparison.json")
    boundary_agrees = (tree_comparison.get("verdict") or {}).get(
        "one_positive_one_negative_succeeded", False)
    return {
        "R1.1": {
            "state": "boundary-agreement" if boundary_agrees else "replayed",
            "label": ("boundary projection agrees; Python output tree absent"
                      if boundary_agrees else "one production replayed"),
            "detail": ((tree_comparison.get("verdict") or {}).get(
                "output_tree_materialisation", manifest.get("state", "manifest unavailable"))),
            "path": str(pilot / "manifest.json"),
        },
        "R1.2": {
            "state": "conformance-open",
            "label": "composition specified; conformance open",
            "detail": (composition.get("current_implementation") or {}).get(
                "verdict", "composition record unavailable"),
            "path": str(pilot / "r11-r12-composition.json"),
        },
    }


def reconstructed_children() -> dict[str, list[dict[str, str]]]:
    pilot = HARNESS / "r1-r11-pilot"
    manifest = load_json(pilot / "manifest.json")
    composition = load_json(pilot / "r11-r12-composition.json")
    return {
        "R1.1": [{
            "id": "production-r11-root-calculation",
            "title": "Root calculation local premises",
            "kind": "production",
            "state": "replayed",
            "description": "A displayed root calculation cites the numbered local facts used by its typed closer.",
            "detail": manifest.get("state", "manifest unavailable"),
        }],
        "R1.2": [{
            "id": "composition-r11-r12-root-calculation",
            "title": "Root calculation citation bundle",
            "kind": "composition",
            "state": "conformance-open",
            "description": "Local facts and module lemmas are collected independently, then joined once in the calculation's citation zone.",
            "detail": (composition.get("current_implementation") or {}).get(
                "verdict", "composition record unavailable"),
        }],
    }


def esc(value) -> str:
    return html.escape(str("" if value is None else value), quote=True)


def detected_now(sub: dict[str, str], children: list[dict[str, str]]) -> str:
    """Do not present an absent direct measurement as an observed zero."""
    if sub.get("status") == "unchecked":
        return "not measured (unchecked)"
    if children and int(sub.get("V") or 0) == 0 and int(sub.get("G") or 0) == 0:
        child_v = sum(int(child.get("V") or 0) for child in children)
        child_g = sum(int(child.get("G") or 0) for child in children)
        return "not directly measured; %d child rules report %d violations · %d gaps" % (
            len(children), child_v, child_g)
    return "%s violations · %s gaps" % (esc(sub.get("V")), esc(sub.get("G")))


def page() -> str:
    head_dir = latest_head()
    rules = read_tsv(head_dir / "grammar-ledger.tsv")
    subs = read_tsv(head_dir / "subrule-ledger.tsv")
    recon = reconstruction()
    productions = reconstructed_children()
    intake_doc = load_json(INTAKE)
    intake = {item["id"]: item for item in intake_doc.get("items", [])}
    intake_counts = intake_doc.get("counts", {})
    current_wave = intake_doc.get("current_wave", {})
    wave_counts = current_wave.get("counts", {})
    by_parent: dict[str, list[dict[str, str]]] = {}
    for row in subs:
        by_parent.setdefault(row["parent"], []).append(row)

    def measurement_children(sid: str) -> list[dict[str, str]]:
        return [row for row in subs
                if row["id"].startswith(sid)
                and len(row["id"]) > len(sid)
                and row["id"][len(sid)].isdigit()]
    total_v = sum(int(row.get("V") or 0) for row in subs)
    total_g = sum(int(row.get("G") or 0) for row in subs)
    level_counts = {n: 0 for n in range(5)}
    for row in rules:
        level_counts[level_number(row.get("level", ""))] += 1
    head = rules[0].get("head", head_dir.name.removeprefix("head-")) if rules else head_dir.name
    built = dt.datetime.now(dt.timezone.utc).isoformat(timespec="seconds")

    rule_cards: list[str] = []
    sub_cards: list[str] = []
    production_cards: list[str] = []
    map_rules: dict[str, list[str]] = {}

    def render_subtree(sub: dict[str, str], owner: str, level: int) -> str:
        sid = sub["id"]
        overlay = recon.get(sid)
        intake_item = intake.get(sid, {"state": "unmapped", "evidence": []})
        intake_state = intake_item.get("state", "unmapped")
        wave_packets = intake_item.get("wave_packets", [])
        wave_stages = {packet.get("stage") for packet in wave_packets}
        overlay_class = (
            " wave-room" if "room-replayed" in wave_stages else
            " fixtures-reproduced" if "fixtures-retained" in wave_stages else
            " surveyed" if "production-proposed" in wave_stages else
            " " + overlay["state"] if overlay else
            " replayed" if intake_state == "room-replayed" else
            " fixtures-reproduced" if intake_state == "fixtures-reproduced" else
            " blocked" if intake_state == "named-blocker" else
            " surveyed" if intake_state == "surveyed" else
            " candidate" if intake_state == "packet-evidence-candidate" else
            " absent"
        )
        wave_html = "".join(
            '<p class="wave"><b>Current %s:</b> %s — %s%s</p>'
            % (esc(packet.get("wave")), esc(packet.get("production_id")),
               esc(packet.get("stage")),
               " at " + esc(packet.get("source_revision")) if packet.get("source_revision") else "")
            for packet in wave_packets
        )
        overlay_html = (
            '<p class="recon"><b>Reconstruction:</b> %s</p><p class="small">%s</p>'
            % (esc(overlay["label"]), esc(overlay["detail"]))
            if overlay else
            ('<p class="recon"><b>Reconstruction:</b> Hazel room replayed on retained positive and refusal fixtures.</p>'
             if intake_state == "room-replayed" else
             '<p class="recon"><b>Reconstruction:</b> positive and refusal fixtures reproduced; Hazel replay remains unchecked.</p>'
             if intake_state == "fixtures-reproduced" else
             '<p class="recon"><b>Named blocker:</b> %s</p>' % esc(intake_item.get("claim_boundary", ""))
             if intake_state == "named-blocker" else
             '<p class="recon"><b>Reconstruction:</b> typed production boundary surveyed; fixtures and Hazel replay remain unchecked.</p>'
             if intake_state == "surveyed" else
             '<p class="recon"><b>Reconstruction intake:</b> %d retained packet report%s name this sub-rule; production boundary and replay remain unchecked.</p>'
             % (len(intake_item.get("evidence", [])), "s" if len(intake_item.get("evidence", [])) != 1 else "")
             if intake_state == "packet-evidence-candidate" else
             '<p class="recon"><b>Reconstruction:</b> no retained packet lead is indexed yet.</p>')
        )
        nested = by_parent.get(sid, [])
        nested_map = "".join(render_subtree(child, sid, level) for child in nested)
        child_nodes = productions.get(sid, [])
        inside = "".join(
            '<a href="#sub-%s">%s</a>' % (esc(child["id"]), esc(child["id"]))
            for child in nested
        ) + "".join(
            '<a href="#%s">%s</a>' % (esc(child["id"]), esc(child["title"]))
            for child in child_nodes
        )
        sub_cards.append(
            '<article class="card" id="sub-%s"><p class="crumb"><a href="#%s">↑ %s</a></p>'
            '<h2>%s</h2><p class="levelchip %s">inherits level %d</p>'
            '<p>%s</p><dl><dt>Detected now</dt><dd>%s</dd>'
            '<dt>Registry status</dt><dd>%s</dd></dl>%s%s</article>'
            % (esc(sid), esc("rule-" + owner if owner in {r["rule"] for r in rules} else "sub-" + owner),
               esc(owner), esc(sid), LEVEL_CLASS[level], level, esc(sub.get("statement")),
               detected_now(sub, measurement_children(sid)), esc(sub.get("status")), overlay_html + wave_html,
               '<div class="inside"><b>Inside</b>%s</div>' % inside if inside else "")
        )
        for child in child_nodes:
            production_cards.append(
                '<article class="card" id="%s"><p class="crumb"><a href="#sub-%s">↑ %s</a></p>'
                '<p class="kind">%s</p><h2>%s</h2><p>%s</p>'
                '<dl><dt>Reconstruction state</dt><dd>%s</dd><dt>Current finding</dt><dd>%s</dd></dl>'
                '<p><a href="#sub-%s">Return to the owning sub-rule</a></p></article>'
                % (esc(child["id"]), esc(sid), esc(sid), esc(child["kind"]), esc(child["title"]),
                   esc(child["description"]), esc(child["state"]), esc(child["detail"]), esc(sid))
            )
        descendants = ""
        if nested_map:
            descendants += '<div class="mnested">%s</div>' % nested_map
        return (
            '<div class="mnode"><a class="mc %s%s" href="#sub-%s" title="%s: %s" '
            'aria-label="%s"><span>%s</span></a>%s</div>'
            % (LEVEL_CLASS[level], overlay_class, esc(sid), esc(sid), esc(sub.get("statement")),
               esc(sid), esc(sid), descendants)
        )

    for rule in rules:
        rid = rule["rule"]
        level = level_number(rule.get("level", ""))
        sub_links = []
        map_nodes = []
        for sub in by_parent.get(rid, []):
            sid = sub["id"]
            map_nodes.append(render_subtree(sub, rid, level))
            sub_links.append('<a href="#sub-%s">%s</a>' % (esc(sid), esc(sid)))
        family = rule.get("family", "other")
        map_rules.setdefault(family, []).append(
            '<div class="mroom"><a class="mr %s" href="#rule-%s" title="%s, level %d">%s</a>'
            '<div class="mcells">%s</div></div>'
            % (LEVEL_CLASS[level], esc(rid), esc(rid), level, esc(rid), "".join(map_nodes))
        )
        rule_cards.append(
            '<article class="card" id="rule-%s"><p class="crumb"><a href="#overview">↑ Grammar overview</a></p>'
            '<h2>%s</h2><p class="levelchip %s">level %d · %s</p>'
            '<dl><dt>Violating</dt><dd>%s</dd><dt>Marked gaps</dt><dd>%s</dd>'
            '<dt>Check</dt><dd>%s</dd><dt>Validation cases</dt><dd>%s</dd>'
            '<dt>Precision</dt><dd>%s</dd><dt>Records decided</dt><dd>%s</dd></dl>'
            '<div class="inside"><b>Inside</b>%s</div></article>'
            % (esc(rid), esc(rid), LEVEL_CLASS[level], level, esc(rule.get("level")),
               esc(rule.get("violating")), esc(rule.get("gaps")), esc(rule.get("check")),
               esc(rule.get("cases")), esc(rule.get("precision")), esc(rule.get("decided")),
               "".join(sub_links))
        )

    map_html = "".join(
        '<section class="mfamily"><h3>%s</h3>%s</section>'
        % (esc(FAMILY_NAMES.get(family, family.title())), "".join(rooms))
        for family, rooms in map_rules.items()
    )

    legend = "".join(
        '<span class="legend %s">level %d · %s</span>' % (LEVEL_CLASS[n], n, name)
        for n, name in enumerate(("unchecked", "checked", "validated", "covered", "conformant"))
    )
    count_text = " · ".join("level %d: %d" % (n, level_counts[n]) for n in range(5))
    source_rows = "".join(
        "<li><code>%s</code></li>" % esc(path)
        for path in (head_dir / "grammar-ledger.tsv", head_dir / "subrule-ledger.tsv",
                     INTAKE,
                     HARNESS / "r1-r11-pilot" / "manifest.json",
                     HARNESS / "r1-r11-pilot" / "tree-comparison.json",
                     HARNESS / "r1-r11-pilot" / "r11-r12-composition.json")
    )
    overview = """<article class="card" id="overview">
<h2>Where this reading stands</h2>
<div class="stats"><span class="stat">accepted head <b>%s</b></span><span class="stat">%d rules</span><span class="stat">%d sub-rules</span><span class="stat">%d detected violations</span><span class="stat">%d grammar gaps</span></div>
<p>%s</p><div>%s</div><p>The blue fill is the campaign's existing rigor level. Reconstruction is independent: %s replayed, %s conformance-open, %s named blockers, %s fixtures-reproduced, %s surveyed, %s packet-evidence candidates, and %s unmapped.</p>
<p><b>Current implementation waves:</b> %s rooms replayed, %s fixture packets retained, %s production records proposed; %s packets still need a canonical sub-rule target.</p>
<div class="inside"><b>Inside</b><a href="#current-wave">Current implementation waves</a><a href="#dependencies">What this work depends on</a>%s</div></article>""" % (
        esc(head), len(rules), len(subs), total_v, total_g, esc(count_text), legend,
        esc(intake_counts.get("room-replayed", 0)), esc(intake_counts.get("conformance-open", 0)),
        esc(intake_counts.get("named-blocker", 0)),
        esc(intake_counts.get("fixtures-reproduced", 0)),
        esc(intake_counts.get("surveyed", 0)),
        esc(intake_counts.get("packet-evidence-candidate", 0)), esc(intake_counts.get("unmapped", 0)),
        esc(wave_counts.get("room-replayed", 0)), esc(wave_counts.get("fixtures-retained", 0)),
        esc(wave_counts.get("production-proposed", 0)), esc(len(current_wave.get("unmapped", []))),
        "".join('<a href="#rule-%s">%s</a>' % (esc(r["rule"]), esc(r["rule"])) for r in rules))
    dependencies = """<article class="card" id="dependencies"><p class="crumb"><a href="#overview">↑ Grammar overview</a></p>
<h2>What this work depends on</h2>
<p><b>PaperPrinter</b> is the proof-presentation subsystem being reconstructed. Its Python implementation is currently filed in <code>mfuton-share</code>; conceptually it belongs to <b>MFUTON</b>. MFUTON is used by FUTON work, but the exact recorded relationship from the FUTON component (possibly <code>futon6</code>) to MFUTON is not yet settled.</p>
<p class="gap">Filing gap: record the FUTON → MFUTON → PaperPrinter dependency without pretending that an external repository is itself a FUTON capability.</p>
<p>Runtime and storage dependencies such as Clojure and XTDB belong in a future “What FUTON depends on” map on Cascade Live. They are context for this work, not grammar productions.</p></article>"""
    wave_rows = "".join(
        '<li><b>%s</b>: %s — %s%s</li>'
        % (esc(packet.get("wave")), esc(packet.get("production_id")), esc(packet.get("stage")),
           (' — <a href="#sub-%s">%s</a>' % (esc(packet["target"]), esc(packet["target"])))
           if packet.get("target") else ' — <span class="gap">canonical target not declared</span>')
        for packet in current_wave.get("packets", [])
    )
    wave_card = """<article class="card" id="current-wave"><p class="crumb"><a href="#overview">↑ Grammar overview</a></p>
<h2>Current implementation waves</h2>
<p>These packets are read directly from the Hazel harness. A room replay here is a reconstruction milestone, not CI admission; the live Python agreement gate remains separate.</p>
<ul>%s</ul></article>""" % wave_rows
    sources = """<article class="card" id="sources"><p class="crumb"><a href="#overview">↑ Grammar overview</a></p>
<h2>Sources read for this writing</h2><ul>%s</ul><p>Written %s. This page is generated; do not edit the HTML.</p></article>""" % (source_rows, esc(built))
    cards_html = overview + wave_card + dependencies + "".join(rule_cards + sub_cards + production_cards) + sources

    return """<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>PaperPrinter live — canonical production reconstruction</title>
<style>
:root { color-scheme:light; --ink:#191919; --dim:#666; --paper:#f9f9f9; --surface:#fff; --tile:#e9f4ff; --line:#b8cce0; --link:#257de0; --gap:#67408b; --missing:#9b006d; --candidate:#7b4d00; --l0:#cce3fd; --l1:#9dc8f7; --l2:#6aabf1; --l3:#2370cd; --l4:#0e3d7e; --onl:#191919; --ond:#fff; }
@media (prefers-color-scheme:dark) { :root { color-scheme:dark; --ink:#efefef; --dim:#9c9c9c; --paper:#0b0b0b; --surface:#191919; --tile:#20384f; --line:#46596b; --link:#338ced; --gap:#c9a7ef; --missing:#ff73cf; --candidate:#ffc65c; --l0:#0e3d7e; --l1:#1757ac; --l2:#2370cd; --l3:#519ced; --l4:#b6d5f8; --onl:#fff; --ond:#0b0b0b; } }
* { box-sizing:border-box } body { margin:0; color:var(--ink); background:var(--paper); font:16px/1.48 system-ui,sans-serif }
header,footer { max-width:1260px; margin:auto; padding:1.2rem } header { padding-top:1.5rem }
h1 { margin:.2rem 0 } h2 { margin-top:2rem } a { color:var(--link) } .lede { max-width:850px; font-size:1.08rem }
.layout { max-width:1260px; margin:auto; padding:0 1.2rem 1.2rem; display:grid; grid-template-columns:minmax(360px,43%%) minmax(0,57%%); gap:1.2rem; align-items:start }
#map { position:sticky; top:.75rem; max-height:calc(100vh - 1.5rem); overflow:auto; background:var(--surface); border:1px solid var(--line); border-radius:10px; padding:.75rem }
#map h2 { margin:.1rem 0 .4rem } .mfamily { border-top:1px solid var(--line); padding-top:.45rem; margin-top:.5rem }.mfamily h3 { margin:.15rem 0; font-size:.86rem; color:var(--dim) }
.mroom { display:grid; grid-template-columns:48px 1fr; gap:.3rem; margin:.35rem 0 }.mr { display:flex; align-items:center; justify-content:center; border-radius:5px; font-weight:700; text-decoration:none; writing-mode:vertical-rl; min-height:46px }
.mcells { display:grid; grid-template-columns:repeat(auto-fill,minmax(45px,1fr)); gap:3px }.mnode { min-width:0 }.mc { display:flex; min-height:34px; align-items:center; justify-content:center; border:1px solid rgba(15,76,125,.52); border-radius:4px; text-decoration:none; font-size:.68rem; padding:2px; overflow:hidden }.mc span { overflow:hidden; text-overflow:ellipsis }
.mnested { margin:3px 0 0 7px; padding-left:4px; border-left:2px solid var(--line) }.mnested .mc { min-height:25px; font-size:.62rem }
#map a.hot,#map a.here { box-shadow:0 0 0 3px #ff9f1c; transform:scale(1.04); z-index:2 }
.mapkey { color:var(--dim); font-size:.76rem; margin:.5rem 0 0 }.mapkey i { display:inline-block; width:12px; height:12px; vertical-align:-1px; margin-left:.45rem }
.detail { min-width:0 }.card { display:none; background:var(--surface); border:1px solid var(--line); border-radius:10px; padding:1.15rem; min-height:360px }.card:target { display:block } body:not(:has(.card:target)) #overview { display:block }
.card h2 { margin:.2rem 0 .75rem }.crumb,.kind { color:var(--dim); font-size:.86rem }.inside { border-top:1px solid var(--line); margin-top:1rem; padding-top:.75rem; display:flex; flex-wrap:wrap; gap:.55rem }.inside b { width:100%% }.inside a { padding:.3rem .5rem; border:1px solid var(--line); border-radius:5px; text-decoration:none }
.card dl { display:grid; grid-template-columns:max-content 1fr; gap:.4rem .8rem }.card dt { color:var(--dim) }.card dd { margin:0 }.levelchip { display:inline-block; padding:.3rem .55rem; border-radius:5px }
.stats { display:flex; flex-wrap:wrap; gap:.6rem }.stat { padding:.55rem .8rem; color:var(--ink); background:var(--tile); border-radius:8px }
.legend { display:inline-block; margin:.25rem; padding:.35rem .55rem; border:1px solid #7da7cb; border-radius:5px }
.l0 { background:var(--l0) }.l1 { background:var(--l1) }.l2 { background:var(--l2) }.l0,.l1,.l2 { color:var(--onl) }.l3 { background:var(--l3) }.l4 { background:var(--l4) }.l3,.l4 { color:var(--ond) }
.mc.absent { border-style:dashed }.mc.absent span,.mc.candidate span,.mc.blocked span,.mc.surveyed span,.mc.fixtures-reproduced span,.mc.replayed span,.mc.wave-room span,.mc.boundary-agreement span,.mc.conformance-open span { background:var(--surface); border-radius:3px; padding:0 2px; font-weight:700 }.mc.absent span { color:var(--missing) }.mc.candidate span,.mc.blocked span,.mc.surveyed span,.mc.fixtures-reproduced span,.mc.wave-room span { color:var(--candidate) }.mc.replayed span,.mc.boundary-agreement span,.mc.conformance-open span { color:var(--ink) }.mc.blocked { outline:2px dotted var(--candidate); outline-offset:1px }.mc.blocked span::after { content:" !"; font-weight:800 }.mc.surveyed { border-style:solid; border-width:2px }.mc.fixtures-reproduced,.mc.wave-room { border:3px double var(--candidate) }.mc.wave-room span::after { content:" ↻"; font-weight:800 }.mc.replayed { border-style:double; border-width:3px }.mc.replayed span::after { content:" ✓"; font-weight:800 }.mc.boundary-agreement span::after { content:" ≈" }.mc.conformance-open { outline:2px dotted var(--gap); outline-offset:1px }.mc.conformance-open span::after { content:" ?"; font-weight:800 }
.recon,.wave { font-size:.88rem }.wave { color:var(--candidate) }.small,.counts { color:var(--dim); font-size:.8rem }.gap { color:var(--gap); font-weight:700 }
code { overflow-wrap:anywhere } footer { color:var(--dim); font-size:.84rem }
@media (max-width:800px) { .layout { grid-template-columns:1fr }.layout #map { position:relative; top:auto; max-height:none }.card { min-height:0 } }
</style></head><body>
<header><p><a href="cascade-live.html">← Cascade Live</a> · <a href="apm-reading-sample/lineup/progress.html">APM campaign progress</a></p>
<h1>Canonical PaperPrinter reconstruction</h1>
<p class="lede">The APM campaign says whether printed proofs satisfy the grammar. This page asks a different question: have the compositional production rules that make those pages been recovered, made executable, and replayed?</p></header>
<main class="layout"><aside id="map"><h2>Map</h2><p><a href="#overview">Grammar overview</a> · <a href="#current-wave">Current waves</a> · <a href="#dependencies">Dependencies</a> · <a href="#sources">Sources</a></p>%s
<p class="mapkey"><i class="l0"></i> level 0 <i class="l1"></i> 1 <i class="l2"></i> 2 <i class="l3"></i> 3 <i class="l4"></i> 4 · magenta unmapped · amber packet lead · amber ! named blocker · amber solid production proposed · amber double fixtures retained · amber ↻ current-wave room replayed · normal ✓ accepted-head room replayed · ≈ boundary agreement · ? conformance open</p></aside>
<section class="detail" aria-live="polite">%s</section></main>
<footer>PaperPrinter Live is linked from Cascade Live but remains a separate progress surface so its grammar hierarchy can nest to arbitrary depth.</footer>
<script>
(function () {
  var map = document.getElementById('map');
  function mark() { var id = decodeURIComponent(location.hash.slice(1)) || 'overview'; map.querySelectorAll('a.here').forEach(function(a){a.classList.remove('here')}); var a = map.querySelector('a[href="#' + CSS.escape(id) + '"]'); if (a) a.classList.add('here'); }
  function light(on) { return function (ev) { var a = ev.target.closest && ev.target.closest('a[href^="#"]'); if (!a) return; var hit = map.querySelector('a[href="' + a.getAttribute('href') + '"]'); if (hit) hit.classList.toggle('hot', on); }; }
  addEventListener('hashchange', mark); addEventListener('load', mark);
  document.addEventListener('mouseover', light(true)); document.addEventListener('mouseout', light(false));
  document.addEventListener('focusin', light(true)); document.addEventListener('focusout', light(false)); mark();
})();
</script></body></html>""" % (map_html, cards_html)


def main() -> None:
    content = page()
    OUT.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", encoding="utf-8", dir=OUT.parent, delete=False) as stream:
        stream.write(content)
        temp = Path(stream.name)
    temp.chmod(0o644)
    os.replace(temp, OUT)
    print(OUT)


if __name__ == "__main__":
    main()
