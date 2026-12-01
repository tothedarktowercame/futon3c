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
OUT = Path(os.environ.get(
    "PAPERPRINTER_LIVE_OUT",
    "/var/www/zone.hyperreal.enterprises/wip/paperprinter-live.html",
))

LEVEL_CLASS = {0: "l0", 1: "l1", 2: "l2", 3: "l3", 4: "l4"}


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
    return {
        "R1.1": {
            "state": "replayed",
            "label": "one production replayed",
            "detail": manifest.get("state", "manifest unavailable"),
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


def esc(value) -> str:
    return html.escape(str(value or ""), quote=True)


def page() -> str:
    head_dir = latest_head()
    rules = read_tsv(head_dir / "grammar-ledger.tsv")
    subs = read_tsv(head_dir / "subrule-ledger.tsv")
    recon = reconstruction()
    by_parent: dict[str, list[dict[str, str]]] = {}
    for row in subs:
        by_parent.setdefault(row["parent"], []).append(row)
    total_v = sum(int(row.get("V") or 0) for row in subs)
    total_g = sum(int(row.get("G") or 0) for row in subs)
    level_counts = {n: 0 for n in range(5)}
    for row in rules:
        level_counts[level_number(row.get("level", ""))] += 1
    head = rules[0].get("head", head_dir.name.removeprefix("head-")) if rules else head_dir.name
    built = dt.datetime.now(dt.timezone.utc).isoformat(timespec="seconds")

    rule_html = []
    for rule in rules:
        rid = rule["rule"]
        level = level_number(rule.get("level", ""))
        children = []
        for sub in by_parent.get(rid, []):
            sid = sub["id"]
            overlay = recon.get(sid)
            overlay_class = " " + overlay["state"] if overlay else " absent"
            overlay_html = (
                '<p class="recon"><b>Reconstruction:</b> %s</p><p class="small">%s</p>'
                % (esc(overlay["label"]), esc(overlay["detail"]))
                if overlay else '<p class="recon"><b>Reconstruction:</b> not started</p>'
            )
            children.append(
                '<article class="sub %s%s" id="sub-%s">'
                '<h4>%s <span>inherits level %d</span></h4>'
                '<p>%s</p><p class="counts">%s violations · %s gaps · %s</p>%s</article>'
                % (LEVEL_CLASS[level], overlay_class, esc(sid), esc(sid), level,
                   esc(sub.get("statement")), esc(sub.get("V")), esc(sub.get("G")),
                   esc(sub.get("status")), overlay_html)
            )
        rule_html.append(
            '<details class="rule %s" id="rule-%s"%s><summary><b>%s</b> '
            '<span class="badge">level %d · %s</span> '
            '<span class="metric">%s violating · %s</span></summary>'
            '<div class="rulemeta"><span>check: %s</span><span>cases: %s</span>'
            '<span>precision: %s</span><span>decided: %s</span></div>'
            '<div class="subs">%s</div></details>'
            % (LEVEL_CLASS[level], esc(rid), " open" if rid == "R1" else "", esc(rid),
               level, esc(rule.get("level", "")), esc(rule.get("violating")),
               esc(rule.get("gaps")), esc(rule.get("check")), esc(rule.get("cases")),
               esc(rule.get("precision")), esc(rule.get("decided")), "".join(children))
        )

    legend = "".join(
        '<span class="legend %s">level %d · %s</span>' % (LEVEL_CLASS[n], n, name)
        for n, name in enumerate(("unchecked", "checked", "validated", "covered", "conformant"))
    )
    count_text = " · ".join("level %d: %d" % (n, level_counts[n]) for n in range(5))
    source_rows = "".join(
        "<li><code>%s</code></li>" % esc(path)
        for path in (head_dir / "grammar-ledger.tsv", head_dir / "subrule-ledger.tsv",
                     HARNESS / "r1-r11-pilot" / "manifest.json",
                     HARNESS / "r1-r11-pilot" / "r11-r12-composition.json")
    )
    return """<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>PaperPrinter live — canonical production reconstruction</title>
<style>
:root { color-scheme:light; --ink:#191919; --dim:#666; --paper:#f9f9f9; --surface:#fff; --tile:#e9f4ff; --line:#b8cce0; --link:#257de0; --gap:#67408b; --l0:#cce3fd; --l1:#9dc8f7; --l2:#6aabf1; --l3:#2370cd; --l4:#0e3d7e; --onl:#191919; --ond:#fff; }
@media (prefers-color-scheme:dark) { :root { color-scheme:dark; --ink:#efefef; --dim:#9c9c9c; --paper:#0b0b0b; --surface:#191919; --tile:#20384f; --line:#46596b; --link:#338ced; --gap:#c9a7ef; --l0:#0e3d7e; --l1:#1757ac; --l2:#2370cd; --l3:#519ced; --l4:#b6d5f8; --onl:#fff; --ond:#0b0b0b; } }
* { box-sizing:border-box } body { margin:0; color:var(--ink); background:var(--paper); font:16px/1.48 system-ui,sans-serif }
header,main,footer { max-width:1180px; margin:auto; padding:1.2rem } header { padding-top:2rem }
h1 { margin:.2rem 0 } h2 { margin-top:2rem } a { color:var(--link) } .lede { max-width:850px; font-size:1.08rem }
.summary,.dependency,.sources { background:var(--surface); border:1px solid var(--line); border-radius:10px; padding:1rem; margin:1rem 0 }
.stats { display:flex; flex-wrap:wrap; gap:.6rem }.stat { padding:.55rem .8rem; color:var(--ink); background:var(--tile); border-radius:8px }
.legend { display:inline-block; margin:.25rem; padding:.35rem .55rem; border:1px solid #7da7cb; border-radius:5px }
.l0 { background:var(--l0) }.l1 { background:var(--l1) }.l2 { background:var(--l2) }.l0,.l1,.l2 { color:var(--onl) }.l3 { background:var(--l3) }.l4 { background:var(--l4) }.l3,.l4 { color:var(--ond) }
.rules { display:grid; gap:.8rem }.rule { border:1px solid #7da7cb; border-radius:9px; padding:.65rem }.rule summary { cursor:pointer }
.badge,.metric { margin-left:.7rem; font-size:.88rem }.rulemeta { display:flex; flex-wrap:wrap; gap:.75rem; margin:.7rem 0; font-size:.84rem }
.subs { display:grid; grid-template-columns:repeat(auto-fit,minmax(260px,1fr)); gap:.65rem }.sub { padding:.7rem; border:2px solid rgba(15,76,125,.42); border-radius:7px }
.sub h4 { margin:0 0 .4rem }.sub h4 span { float:right; font-size:.75rem; font-weight:normal }.sub p { margin:.35rem 0 }
.sub.absent { border-style:dashed }.sub.replayed { border-style:double; border-width:4px }.sub.conformance-open { outline:3px dotted #744ca0; outline-offset:2px }
.recon { font-size:.88rem }.small,.counts { color:var(--dim); font-size:.8rem }.gap { color:var(--gap); font-weight:700 }
code { overflow-wrap:anywhere } footer { color:var(--dim); font-size:.84rem }
</style></head><body>
<header><p><a href="cascade-live.html">← Cascade Live</a> · <a href="apm-reading-sample/lineup/progress.html">APM campaign progress</a></p>
<h1>Canonical PaperPrinter reconstruction</h1>
<p class="lede">The APM campaign says whether printed proofs satisfy the grammar. This page asks a different question: have the compositional production rules that make those pages been recovered, made executable, and replayed?</p></header>
<main><section class="summary"><h2>Where this reading stands</h2>
<div class="stats"><span class="stat">accepted head <b>%s</b></span><span class="stat">%d rules</span><span class="stat">%d sub-rules</span><span class="stat">%d detected violations</span><span class="stat">%d grammar gaps</span></div>
<p>%s</p><div>%s</div><p>The blue fill is the campaign's existing rigor level. Border and glyph state describe Hazel reconstruction independently: dashed is absent, double is replayed, and a purple dotted outline means a conformance hole remains.</p></section>
<section class="dependency" id="dependency-context"><h2>What this work depends on</h2>
<p><b>PaperPrinter</b> is the proof-presentation subsystem being reconstructed. Its Python implementation is currently filed in <code>mfuton-share</code>; conceptually it belongs to <b>MFUTON</b>. MFUTON is used by FUTON work, but the exact recorded relationship from the FUTON component (possibly <code>futon6</code>) to MFUTON is not yet settled.</p>
<p class="gap">Filing gap: record the FUTON → MFUTON → PaperPrinter dependency without pretending that an external repository is itself a FUTON capability.</p>
<p>Runtime and storage dependencies such as Clojure and XTDB belong in a future “What FUTON depends on” map on Cascade Live. They are context for this work, not grammar productions.</p></section>
<section><h2>Grammar and reconstructed productions</h2><div class="rules">%s</div></section>
<section class="sources"><h2>Sources read for this writing</h2><ul>%s</ul><p>Written %s. This page is generated; do not edit the HTML.</p></section></main>
<footer>PaperPrinter Live is linked from Cascade Live but remains a separate progress surface so its grammar hierarchy can nest to arbitrary depth.</footer>
</body></html>""" % (esc(head), len(rules), len(subs), total_v, total_g, esc(count_text), legend,
                       "".join(rule_html), source_rows, esc(built))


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
