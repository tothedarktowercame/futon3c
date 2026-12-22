#!/usr/bin/env python3
"""Check the PUBLISHED Cascade Live page from outside its generator.

  cascade_live_verify.py [PAGE.html]     check, write PAGE's verdict file beside it, exit 1 on failure
  cascade_live_verify.py --selftest      damage a copy of the page (and a copy of the review
                                         record) in the ways each check is named for; every one
                                         must be refused

Joe, 2026-11-30: "we have no guarantees *that the page itself* is working. Effectively the page
itself is our 'trimtab' and if we can't guarantee that it is working then there are no guarantees
at all."

The generator (cascade_live_page.py) checks its own model before it writes. That is the page
marking its own work. This program shares no code with the generator and never sees its model: it
reads the HTML a reader gets, and the files that HTML says it was read from, and decides again.
What it decides is written to <page>.verdict.json, which the page loads and shows; the page cannot
write that file. Three promises the page makes about itself are judged here:

  sources    "It says where everything came from."  Every state names the file it was read
             from, and every file the page lists is unchanged since the page was written
             (a changed file means the page is stale).
  checkable  "You can check it without us."  The page is one static file with no outside
             resources, so a saved copy is the whole page, and this program runs on a saved copy.
  outside    "It does not vouch for itself."  The structural claims hold on the published file
             (one entry, every card reachable from it, no dangling link, every card with an In
             and an Out or a marked gap, the index agreeing with the cards, top screens within
             their limits, quotations verbatim), the states, gap marks and benefit links on the
             page are recounted here from the source files and agree, and THIS program has been
             read by someone who wrote none of it, with no change to it since
             (~/storage/cascade-live/page-reviews.json).

Why the read that counts is the read of this program: the generator's output is judged here on
every publish, so a change to the generator is caught by this program or not at all. A change to
this program is caught by nobody until it is read again. So the third promise is "partly" whenever
this file has a commit after its last outside read, the reader is one of its authors (Agent-Id
trailers), or the commit the read names cannot be resolved.

What that leaves uncaught about the store (claude-14, 2026-11-30): the generator alone decides
WHICH named things get a card (from the lexicon export's word forms, since the store cannot list
more than 200 entities), so a thing with no card is missed by everyone; and this checker and the
generator ask the store the same three questions, so a wrong read path would be wrong in both.

What that leaves uncaught (claude-14, 2026-11-30): the recount covers states, part links, gap
marks and benefit links. A card's prose, and In/Out rows that are not links to parts, are not
compared with any file, so a generator change to those is caught by nobody.

A review row should carry "job": the Agency job in which the read was done. Agency's own ledger
says which seat ran a job, so a row typed under another seat's name fails here: the job must
exist, must have been run by the row's "by", and must have started after the commit it read.
When Agency does not answer, the row is counted and the note says it was not confirmed (this
part of the check needs zone; the rest runs on a saved copy).

Every parser here counts what it failed to parse: an article, a state label or a tab that the
patterns below do not match is a failure, not a card that silently drops out of the checks.

review 2026-11-30 (claude-14, of fcd62b349): an unresolvable review commit counted as current; a
review row was not compared with the commits' authors; an old read of this file outlived changes
to it; cards, state labels and tabs the patterns missed were exempt from every check; no row on
the page was compared with its file. All fixed here, each with a bad case in --selftest.
"""
import hashlib
import html
import json
import os
import re
import subprocess
import sys
import time

HOME = os.path.expanduser("~")
PAGE = "/var/www/zone.hyperreal.enterprises/wip/cascade-live.html"
AUTHORITY_URL = "https://zone.hyperreal.enterprises/wip/cascade-live-authority.json"
REVIEWS = os.path.join(HOME, "storage/cascade-live/page-reviews.json")
TC_CACHE = os.path.join(HOME, "storage/cascade-live/tc-about")
REPO = os.path.join(HOME, "code/futon3c")
GENERATORS = ["scripts/cascade_live_page.py", "scripts/futon_guide.py"]
VERIFIER = "scripts/cascade_live_verify.py"
TABS = ("wm", "futon", "tc")
STATUS_WORD = {"R": "Working", "P": "Partly", "-": "Not yet"}
ENTRY = "futon"
MAX_WORDS = 200
ID_PATTERN = re.compile(r"\b(?:R\d|B\d\d|K\d|WR-\d|G\d)")


def text_of(fragment):
    fragment = re.sub(r"<(script|style)\b.*?</\1>", " ", fragment, flags=re.S | re.I)
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", fragment))).strip()


def sha_file(path):
    h = hashlib.sha256()
    with open(os.path.expanduser(path), "rb") as f:
        for block in iter(lambda: f.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def cards_of(page):
    """{id: (links, in rows, out rows, marked gaps)} parsed from the article elements."""
    out = {}
    for m in re.finditer(r"<article\b([^>]*)>(.*?)</article>", page, flags=re.S):
        cid = re.search(r'\bid="([^"]+)"', m.group(1))
        if not cid or not re.search(r'\bclass="[^"]*\bcard\b', m.group(1)):
            continue
        body = m.group(2)
        ins = re.search(r"<b>In</b><ul>(.*?)</ul>", body, flags=re.S)
        outs = re.search(r"<b>Out</b><ul>(.*?)</ul>", body, flags=re.S)
        io = (ins.group(1) if ins else "") + (outs.group(1) if outs else "")
        out[cid.group(1)] = (set(re.findall(r'href="#([^"]+)"', body)),
                           len(re.findall(r"<li", ins.group(1))) if ins else 0,
                           len(re.findall(r"<li", outs.group(1))) if outs else 0,
                           len(re.findall(r'<li class="gapmark"', io)))
    return out


def _drop_row(page, cid, side, target):
    """PAGE with the row linking TARGET removed from card CID's In or Out list, for the
    selftest. Works inside that card's own list only, whatever else the row holds; returns
    PAGE unchanged when there is no such row (the selftest then reports the case MISSED)."""
    for m in re.finditer(r"<article\b([^>]*)>(.*?)</article>", page, flags=re.S):
        if not re.search(r'\bid="%s"' % re.escape(cid), m.group(1)):
            continue
        ul = re.search(r"<b>%s</b><ul>(.*?)</ul>" % side, m.group(2), flags=re.S)
        if not ul:
            return page
        rows = re.findall(r"<li\b.*?</li>", ul.group(1), flags=re.S)
        keep = [r for r in rows if 'href="#%s"' % target not in r]
        if len(keep) == len(rows):
            return page
        start = m.start(2) + ul.start(1)
        return page[:start] + "".join(keep) + page[start + len(ul.group(1)):]
    return page


def card_body(page, cid):
    for m in re.finditer(r"<article\b([^>]*)>(.*?)</article>", page, flags=re.S):
        if re.search(r'\bid="%s"' % re.escape(cid), m.group(1)):
            return m.group(2)
    return ""


def authority_recount(page, page_path):
    """Independently rederive the War Machine holder claim from the listed JSONL source."""
    fails = []
    ledger = next((os.path.expanduser(p) for p in source_paths(page)
                   if os.path.basename(os.path.expanduser(p)) == "registry-ledger-v1.jsonl"), None)
    if not ledger:
        return ["no registry-ledger-v1.jsonl in the source table"]
    rows, bad = [], 0
    try:
        for line in open(ledger, encoding="utf-8"):
            try:
                row = json.loads(line)
            except ValueError:
                bad += 1
                continue
            if row.get("kind") == "holder-transition" and row.get("subject_id") == "hall/war-machine":
                rows.append(row)
    except OSError as e:
        return ["authority ledger unreadable: %s" % e]
    if bad:
        fails.append("%d malformed authority-ledger rows" % bad)
    if not rows:
        return fails + ["no War Machine holder transition"]
    row = rows[-1]
    body = card_body(page, "wm-authoritative-status")
    words = text_of(body)
    for value, label in ((row.get("standing"), "standing"), (row.get("revision"), "revision"),
                         (row.get("event_id"), "event"), (row.get("observation_id"), "observation")):
        present = any(state == str(value) for state, _title in states_of(body)) if label == "standing" else str(value) in words
        if not value or not present:
            fails.append("authoritative card omits %s %r" % (label, value))
    residuals = sorted({r for c in row.get("checker_results") or [] if c.get("status") != "pass"
                        for r in c.get("residual_ids") or []})
    fails += ["authoritative card omits residual %s" % r for r in residuals if r not in words]
    if AUTHORITY_URL not in body:
        fails.append("authoritative card does not link its public source projection")
    # A nonconformant current holder must prevent the old empty join classes being painted clear.
    if row.get("standing") != "conformant":
        for cid in ("wm-term", "wm-absent", "wm-other", "wm-limits"):
            m = re.search(r'<a class="([^"]*)" href="#%s"' % re.escape(cid), page)
            if m and "clear" in m.group(1).split():
                fails.append("%s is still painted clear under a nonconformant holder" % cid)
    projection_path = re.sub(r"\.html$", "-authority.json", page_path)
    try:
        projection = json.load(open(projection_path, encoding="utf-8"))
    except (OSError, ValueError) as e:
        return fails + ["public authority projection unreadable: %s" % e]
    public = projection.get("war_machine") or {}
    for key in ("status", "holder_id", "revision", "event_id", "observation_id", "residual_ids"):
        expected = residuals if key == "residual_ids" else row.get("standing") if key == "status" else row.get(key)
        if public.get(key) != expected:
            fails.append("public authority projection %s differs from ledger" % key)
    # Recount the live tracked Hazel workspace independently.  It is evidence to browse, not a
    # substitute authority: a different HEAD must be printed as a candidate revision mismatch.
    import subprocess
    workspace = projection.get("current_hazel_workspace") or {}
    workspace_revision = workspace.get("revision")
    # The projection names the repo holding the WM rooms (futon2 since 2026-12-22); no default.
    hazel_root = workspace.get("repo")
    if not hazel_root:
        return fails + ["projected Hazel workspace names no repo"]
    try:
        subprocess.run(["git", "-C", hazel_root, "cat-file", "-e", "%s^{commit}" % workspace_revision],
                       capture_output=True, text=True, check=True, timeout=10)
        tracked = subprocess.run(
            ["git", "-C", hazel_root, "ls-tree", "-r", "--name-only", workspace_revision, "--", "holes/types/wm"],
            capture_output=True, text=True, check=True, timeout=10).stdout.splitlines()
        tracked = [p for p in tracked if re.match(r"holes/types/wm/wm-.*\.hz$", p)]
    except (OSError, subprocess.SubprocessError, TypeError) as e:
        return fails + ["projected Hazel revision unreadable: %s" % e]
    shown = {r.get("path"): r.get("sha256") for r in workspace.get("rooms") or []}
    for rel in tracked:
        content = subprocess.run(
            ["git", "-C", hazel_root, "show", "%s:%s" % (workspace_revision, rel)],
            capture_output=True, check=True, timeout=10).stdout
        digest = hashlib.sha256(content).hexdigest()
        if shown.get(rel) != digest:
            fails.append("public Hazel workspace omits or changes %s" % rel)
        cid = "wm-hazel-room-" + re.sub(r"[^a-z0-9]+", "-", os.path.basename(rel).lower()).strip("-")
        room_body = card_body(page, cid)
        if not room_body or rel not in text_of(room_body) or digest not in text_of(room_body):
            fails.append("Hazel room card omits exact path/digest for %s" % rel)
        map_link = re.search(r'<a\b[^>]*\bclass="([^"]*)"[^>]*\bhref="#%s"' % re.escape(cid), page)
        if row.get("standing") != "conformant" and (not map_link or "hasgap" not in map_link.group(1).split()):
            fails.append("nonconformant Hazel room is not red: %s" % rel)
    if set(shown) != set(tracked):
        fails.append("public Hazel workspace room set differs from tracked git files")
    workspace_body = card_body(page, "wm-hazel-workspace")
    legacy_body = card_body(page, "wm-legacy-lean-view")
    history_body = card_body(page, "wm-specification-history")
    if not workspace_body:
        fails.append("current Hazel workspace is not browsable")
    if not legacy_body:
        fails.append("archaeological Lean-join view is not browsable")
    if not history_body:
        fails.append("War Machine specification history is not browsable")
    if ('href="#wm-legacy-lean-view"' not in workspace_body or
            'href="#wm-hazel-workspace"' not in legacy_body):
        fails.append("War Machine specification views lack earlier/later navigation")
    for group in ("requirements", "alignment", "runtime"):
        if ('id="wm-hazel-group-%s"' % group) not in page:
            fails.append("current Hazel workspace omits the %s room group" % group)
    for cid in ("wm-imported", "wm-given", "wm-term", "wm-absent", "wm-other", "wm-limits", "wm-terms"):
        if ('href="#%s"' % cid) not in legacy_body:
            fails.append("archaeological view does not retain %s" % cid)
    receipt = os.path.expanduser(str(row.get("path") or ""))
    try:
        with open(receipt, encoding="utf-8") as f:
            receipt_text = f.read()
    except OSError:
        receipt_text = ""
    hm = re.search(r':hazel\s+\{:revision\s+"([^"]+)"', receipt_text)
    holder_revision = hm.group(1) if hm else None
    if public.get("hazel_revision") != holder_revision:
        fails.append("public holder Hazel revision differs from receipt")
    if holder_revision != workspace_revision and "not the revision bound" not in text_of(workspace_body):
        fails.append("Hazel revision mismatch is not shown as a gap")
    return fails


def pbloom_recount(page):
    """Independently require the displayed p(bloom) claim to remain a day-zero estimand."""
    fails = []
    spec_path = _source(page, "pbloom-collaboration-causal-spec.json")
    contract_path = _source(page, "PBLOOM-COLLABORATION-CONTRACT.md")
    receipt_path = _source(page, "pbloom-collaboration-receipt-v1.edn")
    if not all((spec_path, contract_path, receipt_path)):
        return ["p(bloom) source bundle is incomplete"]
    try:
        with open(spec_path, encoding="utf-8") as f:
            spec = json.load(f)
        with open(receipt_path, encoding="utf-8") as f:
            receipt = f.read()
    except (OSError, ValueError) as e:
        return ["p(bloom) source bundle unreadable: %s" % e]
    estimand = spec.get("meta", {}).get("pbloom_estimand", {})
    case = spec.get("meta", {}).get("day0_case", {})
    body = card_body(page, "pbloom-collaboration")
    words = text_of(body)
    if not body:
        fails.append("p(bloom) drill-down is absent")
    if "identified; not estimated" not in [label for label, _title in states_of(body)]:
        fails.append("p(bloom) empirical card lost its identified-not-estimated standing")
    for value, label in ((estimand.get("contrast"), "causal contrast"),
                         (case.get("known"), "known evidence"),
                         (case.get("unknown"), "unknown evidence")):
        if not value or str(value) not in words:
            fails.append("p(bloom) drill-down omits %s" % label)
    if estimand.get("numeric_status") != "not-estimable-day-0":
        fails.append("p(bloom) source claims a day-zero numerical status")
    if "not-estimable-day-0" not in receipt or "No probability or p(bloom) delta is emitted" not in receipt:
        fails.append("p(bloom) receipt lacks its numerical refusal")
    if "no numerical p(bloom) contribution" not in words:
        fails.append("p(bloom) drill-down hides the missing numerical estimate")
    scenario_path = _source(page, "pbloom-markov-scenarios-v1.edn")
    scenario_receipt_path = _source(page, "pbloom-markov-scenario-receipt-v1.edn")
    scenario_doc_path = _source(page, "PBLOOM-MARKOV-SCENARIOS.md")
    if not all((scenario_path, scenario_receipt_path, scenario_doc_path)):
        return fails + ["p(bloom) finite-kernel source bundle is incomplete"]
    try:
        with open(scenario_receipt_path, encoding="utf-8") as f:
            scenario_receipt = f.read()
    except OSError as e:
        return fails + ["p(bloom) finite-kernel receipt unreadable: %s" % e]
    scenario_body = card_body(page, "pbloom-markov-scenarios")
    scenario_words = text_of(scenario_body)
    scenario_visible = text_of(re.sub(r"<details\b.*?</details>", "", scenario_body, flags=re.S))
    states = [label for label, _title in states_of(scenario_body)]
    if "scenario-calculated; not empirically estimated" not in states:
        fails.append("p(bloom) scenario card lacks its non-empirical standing")
    expected_benefits = ["0.00387828", "0.04582435", "0.2175264"]
    expected_harms = ["8.505E-4", "0.0046475", "0.01344"]
    for value in expected_benefits:
        if value not in scenario_visible:
            fails.append("p(bloom) scenario card omits benefit contrast %s" % value)
    for value in expected_harms:
        if value not in scenario_visible:
            fails.append("p(bloom) scenario card omits separate harm contrast %s" % value)
    if "0.00387828 to 0.2175264" not in scenario_visible:
        fails.append("p(bloom) scenario card omits its benefit range")
    if "neither observations nor forecasts" not in scenario_words:
        fails.append("p(bloom) scenario card hides the illustrative interpretation")
    for token in expected_benefits + expected_harms:
        if token not in scenario_receipt:
            fails.append("p(bloom) scenario receipt omits %s" % token)
    if ":standing :scenario-calculated-not-empirically-estimated" not in scenario_receipt:
        fails.append("p(bloom) scenario receipt lacks its non-empirical standing")
    return fails


def registry_landing_recount(page):
    """Independently derive the #futon registry summary and node cards from the ledger."""
    fails = []
    ledger = _source(page, "registry-ledger-v1.jsonl")
    if not ledger:
        return ["#futon names no authoritative registry ledger"]
    rows, bad = [], 0
    try:
        with open(ledger, encoding="utf-8") as f:
            for line in f:
                try:
                    rows.append(json.loads(line))
                except ValueError:
                    bad += 1
    except OSError as e:
        return ["authoritative registry ledger unreadable: %s" % e]
    if bad:
        fails.append("authoritative registry has %d malformed rows" % bad)
    nodes = {r["node_id"]: r for r in rows if r.get("kind") == "node-registered" and r.get("node_id")}
    standings = {}
    for row in rows:
        if row.get("kind") == "standing-recorded" and row.get("node_id"):
            standings[row["node_id"]] = row
    halls = sum(n.get("node_kind") == "hall" for n in nodes.values())
    rooms = sum(n.get("node_kind") == "room" for n in nodes.values())
    dirty = sum(s.get("hygiene") == "dirty" for s in standings.values())
    open_work = sum(s.get("work") == "open" for s in standings.values())
    summary = "%d events · %d halls · %d rooms; %d open; %d dirty" % (
        len(rows), halls, rooms, open_work, dirty)
    landing = card_body(page, "futon")
    registry = card_body(page, "cascade-registry")
    if summary not in text_of(landing):
        fails.append("#futon omits or changes registry summary %s" % summary)
    if 'href="#cascade-registry"' not in landing:
        fails.append("#futon does not link directly to the authoritative registry")
    registry_reachable, frontier = {"cascade-registry"}, ["cascade-registry"]
    while frontier:
        parent = frontier.pop()
        for target in re.findall(r'href="#([^"]+)"', card_body(page, parent)):
            if (target.startswith("registry-") or target.startswith("cascade-registry-")) \
                    and target not in registry_reachable:
                registry_reachable.add(target)
                frontier.append(target)
    for node_id, node in nodes.items():
        cid = "registry-" + re.sub(r"[^a-z0-9]+", "-", node_id.lower()).strip("-")
        body = card_body(page, cid)
        words = text_of(body)
        if not body or str(node.get("title") or node_id) not in words or node_id not in words:
            fails.append("registry node card missing or changed: %s" % node_id)
            continue
        standing = standings.get(node_id)
        expected = ("%s · %s · %s" % (standing.get("work"), standing.get("hygiene"), standing.get("forward"))
                    if standing else "registered; standing not recorded")
        if expected not in [label for label, _title in states_of(body)]:
            fails.append("registry node standing differs for %s" % node_id)
        should_be_red = (not standing or standing.get("work") != "done" or
                         standing.get("hygiene") != "clean" or
                         standing.get("forward") not in ("current", "complete"))
        if should_be_red and 'class="gapmark"' not in body:
            fails.append("registry node incorrectly renders clear: %s" % node_id)
        if cid not in registry_reachable:
            fails.append("authoritative registry does not expose %s" % node_id)
    transitions = [r for r in rows if r.get("kind") == "holder-transition"]
    registry_words = text_of(registry)
    for row in transitions:
        for value in (row.get("revision"), row.get("standing"), row.get("predecessor_revision")):
            if value and str(value) not in registry_words:
                fails.append("registry omits holder-transition history value %s" % value)
    history = card_body(page, "cascade-registry-history")
    if not history:
        return fails + ["registry history browser is absent"]
    seen_nodes, seen_standings, event_cards = {}, {}, []
    for number, row in enumerate(rows, 1):
        if row.get("kind") == "node-registered" and row.get("node_id"):
            seen_nodes[row["node_id"]] = row
        if row.get("kind") == "standing-recorded" and row.get("node_id"):
            seen_standings[row["node_id"]] = row
        event_id = str(row.get("event_id") or "event-%d" % number)
        cid = "registry-history-" + re.sub(r"[^a-z0-9]+", "-", event_id.lower()).strip("-")
        event_cards.append(cid)
        body = card_body(page, cid)
        halls_at = sum(n.get("node_kind") == "hall" for n in seen_nodes.values())
        rooms_at = sum(n.get("node_kind") == "room" for n in seen_nodes.values())
        open_at = sum(s.get("work") == "open" for s in seen_standings.values())
        dirty_at = sum(s.get("hygiene") == "dirty" for s in seen_standings.values())
        summary_at = "%d events · %d halls · %d rooms · %d open · %d dirty" % (
            number, halls_at, rooms_at, open_at, dirty_at)
        words = text_of(body)
        if not body or event_id not in words or str(row.get("kind")) not in words or summary_at not in words:
            fails.append("history event or evidence cut differs at %s" % event_id)
        if ('href="#%s"' % cid) not in history:
            fails.append("history browser does not expose %s" % event_id)
    for offset, cid in enumerate(event_cards):
        body = card_body(page, cid)
        before = event_cards[offset - 1] if offset else "cascade-registry-history"
        after = event_cards[offset + 1] if offset + 1 < len(event_cards) else "cascade-registry"
        if ('href="#%s"' % before) not in body or ('href="#%s"' % after) not in body:
            fails.append("history event lacks previous/next navigation: %s" % cid)
    return fails


def collaboration_exhibit_recount(page):
    """Require both causal paths, all eight obligations, and both failed certificates."""
    fails = []
    paths = [_source(page, name) for name in (
        "COLLABORATION-BENEFIT-EXHIBIT.md", "collaboration-benefit-cases-v1.edn",
        "collaboration-benefit-cases-receipt-v1.edn")]
    if not all(paths):
        return ["collaboration-benefit exhibit source bundle is incomplete"]
    try:
        with open(paths[2], encoding="utf-8") as f:
            receipt = f.read()
    except OSError as e:
        return ["collaboration-benefit receipt unreadable: %s" % e]
    body = card_body(page, "pbloom-collaboration-exhibit")
    visible = text_of(re.sub(r"<details\b.*?</details>", "", body, flags=re.S))
    if "both mutual certificates incomplete" not in [label for label, _title in states_of(body)]:
        fails.append("collaboration exhibit falsely promotes or omits certificate standing")
    for step in ("Rob's Lean-to-Python problem", "Dallas collaboration", "Joe understands the mfuton IR",
                 "IR interpreter / EmitPython path", "later PaperPrinter possibility",
                 "Murch's Triangle Cubed practice", "Santa Fe collaboration",
                 "needs plus feasibility / viability / desirability", "TC causal and compositional prototypes"):
        if step not in visible:
            fails.append("collaboration exhibit omits causal-path step %s" % step)
    for obligation in ("beneficiary", "capability", "before", "after", "participant confirmation",
                       "episode attribution", "persistence", "harm check"):
        if obligation not in visible:
            fails.append("collaboration exhibit omits obligation %s" % obligation)
    for count in ("7 / 8", "6 / 8", "2 / 8"):
        if count not in visible:
            fails.append("collaboration exhibit omits evidence count %s" % count)
    for blocker in ("Confirmed by Rob in a live call with Joe on 2026-12-16", "no harm review is recorded",
                    "approximate and consent-gated", "persistence and harm review are missing"):
        if blocker not in visible:
            fails.append("collaboration exhibit omits blocker %s" % blocker)
    if visible.count("mutual-benefit-certified? false") != 2:
        fails.append("collaboration exhibit does not show two failed mutual certificates")
    if receipt.count(":mutual-benefit-certified? false") != 2:
        fails.append("collaboration receipt does not bind two failed mutual certificates")
    if "completeness only" not in visible or "magnitude, probability" not in visible:
        fails.append("collaboration exhibit confuses evidence completeness with benefit size")
    if "85/100" in visible or "90/100" in visible or "not quoted as Murch's words" not in visible:
        fails.append("collaboration exhibit publishes the recalled numeric wording as Murch's quote")
    for boundary in ("participant-confirmed-causal-account",
                     "action-enabling-benefit-not-yet-capability-gain",
                     "Joe proceeded with the Mozilla Incubator proposal",
                     "would not have put in the proposal otherwise",
                     "Murch's exact wording remains Joe's report until Murch confirms it",
                     "does not alter the 6 / 8 Santa Fe Joe capability-certificate evidence count",
                     "not a strict capability gain"):
        if boundary not in visible:
            fails.append("collaboration exhibit loses action-benefit boundary %s" % boundary)
    if ":formal-fit :action-enabling-benefit-not-yet-capability-gain" not in receipt or \
            ":known-action-benefit-preserved true" not in receipt:
        fails.append("collaboration receipt collapses action benefit into strict capability gain")
    for boundary in ("Dallas reciprocal capacity cascade — 4 realised/reported, 1 prospective",
                     "Santa Fe reciprocal capacity cascade — 6 realised/reported, 2 prospective",
                     "[prospective — not accomplished] readable AI-produced proofs",
                     "[prospective — not accomplished] later paid joint work",
                     "[prospective — not accomplished] later community benefits",
                     "Solid edges are realised/reported evidence relations",
                     "dotted edges are prospective possibilities, never accomplished benefits"):
        if boundary not in visible:
            fails.append("collaboration exhibit loses realised/prospective distinction %s" % boundary)
    if "paid-work possibility helped motivate the Santa Fe visit" not in visible or \
            "actual paid joint work remains a separate later possibility" not in visible:
        fails.append("collaboration exhibit collapses visit motivation into accomplished paid work")
    for realised in ("Joe's IR capacity", "mfuton IR contribution", "PaperPrinter enablement",
                     "Murch encouragement", "quick proposal turnaround", "working relationship before visit",
                     "Santa Fe information exchange", "FUTON / Triangle Cubed case",
                     "fellowship method example"):
        if realised not in visible:
            fails.append("collaboration exhibit omits capacity-cascade node %s" % realised)
    if "Murch self-assessed ability +5 percent" not in visible:
        fails.append("collaboration exhibit omits the graph-bound Murch self-assessment")
    if ":realised-and-prospective-links-distinguished true" not in receipt:
        fails.append("collaboration receipt loses realised/prospective distinction")
    for token in ('id="capacity-herd"', 'data-herd-story="dallas"', 'data-herd-story="santa"',
                  'data-herd-story="both"', 'id="herd-step"', 'id="herd-play"',
                  'data-dallas-realised="4"', 'data-dallas-prospective="1"',
                  'data-santa-realised="6"', 'data-santa-prospective="2"'):
        if token not in body:
            fails.append("collaboration interactive demo omits %s" % token)
    if body.count('class="herd-edge realised"') != 10 or body.count('class="herd-edge prospective"') != 3:
        fails.append("collaboration interactive demo edge classes disagree with checked cascades")
    if "this demo does not optimise matching or aggregate benefit" not in visible:
        fails.append("collaboration demo omits its optimisation boundary")
    return fails


def states_of(fragment):
    """[(label, title)] for every element whose class list has 'state', in any attribute order."""
    out = []
    for attrs, label in re.findall(r"<span\b([^>]*)>([^<]*)</span>", fragment):
        cls = re.search(r'\bclass="([^"]*)"', attrs)
        if cls and "state" in cls.group(1).split():
            title = re.search(r'\btitle="([^"]*)"', attrs)
            out.append((label.strip(), html.unescape(title.group(1)) if title else ""))
    return out


def source_paths(page):
    return [html.unescape(p) for p in re.findall(r'<tr\b[^>]*\bdata-path="([^"]+)"', page)]


def _source(page, basename):
    for p in source_paths(page):
        if os.path.basename(p) == basename:
            return os.path.expanduser(p)
    return None


def registry_wires(dag_text):
    """{(from, to)} of the :registry-vs-lean :edges in aif-lean-dag.edn, and the count the file
    itself gives for them (a mismatch means this pattern has stopped reading the file)."""
    start = dag_text.find(":registry-vs-lean")
    section = dag_text[start:] if start >= 0 else ""
    edges = section.find(":edges")
    section = section[edges:] if edges >= 0 else ""
    wires = set(re.findall(r"\{:from :([\w-]+),\s*:to :([\w-]+),", section))
    said = re.search(r":registry-edges (\d+)", dag_text)
    return wires, int(said.group(1)) if said else None


def recount(page):
    """Failures where a row on the page disagrees with the file it says it was read from. The
    files are found through the page's own source table and read here, not through the generator."""
    fails = []

    def load(name):
        path = _source(page, name)
        if not path:
            fails.append("%s is not in the page's source table, so nothing can be recounted from it" % name)
            return None
        try:
            return open(path, encoding="utf-8").read()
        except OSError:
            fails.append("%s cannot be read" % name)
            return None

    hmap, proc, dag = load("harness-map.json"), load("process-edges.json"), load("aif-lean-dag.edn")
    cards = cards_of(page)
    parts = sorted(c for c in cards if c.startswith("part-"))
    steps = sorted(c for c in cards if c.startswith("step-") or c.startswith("band-"))
    if not parts or not steps:
        fails.append("no part or step cards to recount")

    # 1. each part's state is its status in harness-map.json; each step's count is the count over
    #    the parts its own card lists.
    if hmap:
        boxes = json.loads(hmap).get("boxes") or {}

        def head_state(cid):
            head = re.search(r"<h3>(.*?)</h3>", card_body(page, cid), flags=re.S)
            got = states_of(head.group(1)) if head else []
            return got[0] if len(got) == 1 else None

        for c in parts:
            want = STATUS_WORD.get((boxes.get(c[5:]) or {}).get("status"), "not yet measured")
            got = head_state(c)
            if not got or got[0] != want:
                fails.append("%s shows %r, harness-map.json gives %r" % (c, got[0] if got else None, want))
        step_states = []
        for c in steps:
            inside = re.search(r'<p class="contains">(.*?)</p>', card_body(page, c), flags=re.S)
            marks = [(boxes.get(p) or {}).get("status") for p in re.findall(r'href="#part-([^"]+)"', inside.group(1) if inside else "")]
            run = marks.count("R")
            word = "Working" if marks and run == len(marks) else "Not yet" if marks and all(m == "-" for m in marks) else "Partly"
            want = (word, "%d of %d parts working; read from harness-map.json" % (run, len(marks)))
            got = head_state(c)
            step_states.append(want)
            if not marks or got != want:
                fails.append("%s shows %r, its parts in harness-map.json give %r" % (c, got, want))
        top = re.search(r'<section id="p-futon">(.*?)(?=<div class="gapindex"|<div class="detail")', page, flags=re.S)
        counted = [s for s in states_of(top.group(1) if top else "") if " parts working" in s[1]]
        if not counted:
            fails.append("the FUTON top screen shows no counted state")
        fails += ["the FUTON top screen shows %r, which no step card recounts to" % (s,) for s in counted if s not in step_states]

    # 2. a part's In and Out are FUTON's own relations, no more, no fewer: the wires in
    #    harness-map.json that state a process, and the process links. A wire that only the War
    #    Machine registry has is not a FUTON input or output (Joe, 2026-11-30: the War Machine is
    #    a reference subsystem, FUTON has its own model). A gap mark stands exactly where there
    #    are none.
    if dag and proc and hmap:
        reg, said = registry_wires(dag)
        if said is None or len(reg) != said:
            fails.append("read %d wires from aif-lean-dag.edn, the file says %s" % (len(reg), said))
        wires = {tuple(k.split("->", 1)) for k, v in (json.loads(hmap).get("wires") or {}).items()
                 if "->" in k and (v or {}).get("process")}
        wires |= {(e["from"], e["to"]) for e in json.loads(proc).get("edges") or []}
        for c in parts:
            node, body = c[5:], card_body(page, c)
            for side, want in (("In", {a for a, b in wires if b == node}), ("Out", {b for a, b in wires if a == node})):
                ul = re.search(r"<b>%s</b><ul>(.*?)</ul>" % side, body, flags=re.S)
                got = set(re.findall(r'href="#part-([^"]+)"', ul.group(1))) if ul else set()
                gap = bool(ul) and 'class="gapmark"' in ul.group(1)
                if got != want:
                    fails.append("%s %s links %s, the files give %s" % (c, side, sorted(got), sorted(want)))
                if gap != (not want):
                    fails.append("%s %s %s a gap mark and the files give %d links" % (c, side, "has" if gap else "has no", len(want)))

        # 2b. a step's In and Out are the steps that its parts' FUTON relations in
        #     harness-map.json cross to or from, no more, no fewer. (The process links are
        #     shown on parts only.) Which parts a step holds is read from the step's own card.
        where = {}
        for c in steps:
            inside = re.search(r'<p class="contains">(.*?)</p>', card_body(page, c), flags=re.S)
            for part in re.findall(r'href="#part-([^"]+)"', inside.group(1) if inside else ""):
                where[part] = c
        # 2c. which step holds a part is given by control-stages.edn (the assurance band for
        #     :band :assurance, otherwise the part's :stage), read here with this file's own
        #     code. Every part is listed under exactly that step and no other. (claude-14's
        #     read of 62853b83b: a part moved consistently across the page was accepted.)
        try:
            stages_text = open(os.path.join(HOME, "code/p4ng/empirics-futon/control-stages.edn"), encoding="utf-8").read()
        except OSError:
            stages_text = None
        if stages_text is None:
            fails.append("control-stages.edn could not be read, so no part's step is checked")
        else:
            given = {m.group(1): ("band-assurance" if m.group(3) == "assurance" else "step-" + m.group(2))
                     for m in re.finditer(r'\{:node "([^"]+)" :stage "([^"]+)" :band :(\w+)', stages_text)}
            given.setdefault("SCAN", "band-assurance")   # the one node the harness figure adds itself
            listed = {}
            for c in steps:
                inside = re.search(r'<p class="contains">(.*?)</p>', card_body(page, c), flags=re.S)
                for part in re.findall(r'href="#part-([^"]+)"', inside.group(1) if inside else ""):
                    listed.setdefault(part, []).append(c)
            for c in parts:
                node = c[5:]
                want, got = given.get(node), sorted(listed.get(node, []))
                if got != ([want] if want else []) or not want:
                    fails.append("%s is listed under %s, control-stages.edn gives %s" % (c, got or "no step", want or "no step"))
        hw = {tuple(k.split("->", 1)) for k, v in (json.loads(hmap).get("wires") or {}).items()
              if "->" in k and (v or {}).get("process")}
        cross = {(where[a], where[b]) for a, b in hw if a in where and b in where and where[a] != where[b]}
        for c in steps:
            body = card_body(page, c)
            for side, want in (("In", {a for a, b in cross if b == c}), ("Out", {b for a, b in cross if a == c})):
                ul = re.search(r"<b>%s</b><ul>(.*?)</ul>" % side, body, flags=re.S)
                got = set(re.findall(r'href="#((?:step|band)-[^"]+)"', ul.group(1))) if ul else set()
                if got != want:
                    fails.append("%s %s links %s, the files give %s" % (c, side, sorted(got), sorted(want)))

    # 3. (moved) what a benefit card links is recounted from the store: cascade_recount.
    return fails


STORE_URL = "http://localhost:7073/api/alpha/arxana/query"


def _store(edn, tries=4):
    """The store's answer as text, asked again when its index is behind; None when it does not answer."""
    import urllib.request
    for _ in range(tries):
        try:
            req = urllib.request.Request(STORE_URL, data=edn.encode("utf-8"), headers={
                "Content-Type": "application/edn", "x-arxana-principal": "arxana-service"})
            with urllib.request.urlopen(req, timeout=4) as r:
                text = r.read().decode("utf-8", "replace")
        except (OSError, ValueError):
            return None
        if ":stale-index" in text[:200]:
            time.sleep(0.5)
            continue
        return text
    return None


NO_ANSWER = "the store did not answer"


def _edn(text):
    """Read one EDN value from the store's answer (maps, vectors, strings, keywords, numbers, true,
    false, nil), character by character. Written for this checker; the generator has its own."""
    i = [0]
    n = len(text)

    def ws():
        while i[0] < n and (text[i[0]].isspace() or text[i[0]] == ","):
            i[0] += 1

    def value():
        ws()
        c = text[i[0]]
        if c in "{[(":
            i[0] += 1
            items = []
            while True:
                ws()
                if text[i[0]] in "}])":
                    i[0] += 1
                    break
                items.append(value())
            if c in "[(":           # a list (a lazy sequence prints as one) reads as a vector
                return items
            if len(items) % 2:
                raise ValueError("a map with a key and no value")
            return {(tuple(k) if isinstance(k, list) else k): val for k, val in zip(items[0::2], items[1::2])}
        if c == '"':
            j = i[0] + 1
            while text[j] != '"':
                j += 2 if text[j] == "\\" else 1
            raw = text[i[0]:j + 1]
            i[0] = j + 1
            return json.loads(raw)
        if c == "#":
            # The store prints a namespaced map as #:ns{:k v}; a set as #{...}; a tagged value as
            # #tag value. Each is read as what it holds. (claude-14, 2026-11-30: these were read
            # as bare tokens, which shifted every later key and value in the map by one.)
            if text.startswith("#_", i[0]):      # discard the next value
                i[0] += 2
                value()
                return value()
            if text.startswith("##", i[0]):      # ##Inf, ##-Inf, ##NaN: kept as their own text
                j = i[0]
                while j < n and not text[j].isspace() and text[j] not in ",{}[]()":
                    j += 1
                tok = text[i[0]:j]
                i[0] = j
                return tok
            if text.startswith("#{", i[0]):
                i[0] += 2
                items = []
                while True:
                    ws()
                    if text[i[0]] == "}":
                        i[0] += 1
                        return items
                    items.append(value())
            j = i[0] + 1
            while j < n and not text[j].isspace() and text[j] not in ',{}[]()"':
                j += 1
            tag = text[i[0] + 1:j]
            i[0] = j
            inner = value()
            if tag.startswith(":") and isinstance(inner, dict):
                return {(":%s/%s" % (tag[1:], k[1:]) if isinstance(k, str) and k.startswith(":") and "/" not in k else k): v
                        for k, v in inner.items()}
            return inner
        if c in "}])":
            raise ValueError("unbalanced")
        j = i[0]
        while j < n and not text[j].isspace() and text[j] not in ",{}[]()":
            j += 1
        tok = text[i[0]:j]
        if not tok:
            raise ValueError("empty token")
        i[0] = j
        if tok in ("nil", "true", "false"):
            return {"nil": None, "true": True, "false": False}[tok]
        try:
            return int(tok)
        except ValueError:
            return tok  # keywords keep their colon here
    try:
        return value()
    except (IndexError, ValueError):
        return None


def store_recount(page):
    """Failures where a named-thing card that says it was read from a store disagrees with it.
    A card is selected by the same reading of its state as the state check uses ("read from X"
    with X a store the source table lists), so no card can name the store and escape this check
    (claude-14, 2026-11-30: a title "read from substrate-2 (live)" was accepted by one check and
    skipped by the other). The store is asked by the card's slug; the card's title must be the
    :name, and its state label the :status and :live, of the lexicon's OWN attestation about the
    entity (method lexicon/entity-survey), not of any other writer's. An answer cut short is a
    failure that says so. A store that does not answer gives the single failure NO_ANSWER, which
    verdict() reports as the promise partly kept: an outage is not evidence the page is wrong."""
    stores = set(re.findall(r'<tr\b[^>]*\bdata-store="([^"]+)"', page))
    files = {os.path.basename(p) for p in source_paths(page)}
    fails, asked = [], 0
    for m in re.finditer(r"<article\b([^>]*)>(.*?)</article>", page, flags=re.S):
        cid = re.search(r'\bid="thing-([^"]+)"', m.group(1))
        if not cid:
            continue
        slug = html.unescape(cid.group(1))
        head = re.search(r"<h3>(.*?)</h3>", m.group(2), flags=re.S)
        states = states_of(head.group(1)) if head else []
        named = re.search(r"read from (\S+)", states[0][1]) if len(states) == 1 else None
        if not named or (named.group(1) not in stores and named.group(1) not in files):
            fails.append("thing-%s: its heading names neither a listed store nor a listed file" % slug)
            continue
        if named.group(1) not in stores:
            # claude-14, 2026-11-30: a thing card read from a file was skipped by every recount.
            fails.append("thing-%s says it was read from the file %s; a named thing is read from the store, or it is not recounted by anything" % (slug, named.group(1)))
            continue
        asked += 1
        label, title = states[0][0], text_of(re.sub(r"<span\b.*$", "", head.group(1), flags=re.S))
        rec = _store('{:query/type :records-by-field :type-revision [:lexicon/entity 1] :field :entity/slug :value "%s" :limit 2}' % slug)
        if rec is None:
            return [NO_ANSWER + " at %s, so the cards read from it could not be recounted" % time.strftime("%H:%M UTC", time.gmtime())]
        records = (_edn(rec) or {}).get(":records") or []
        if len(records) != 1:
            fails.append("thing-%s: the store has %d lexicon entities with that slug" % (slug, len(records)))
            continue
        atts = _edn(_store('{:query/type :attestations :subject-id "%s" :limit 200}' % records[0].get(":id")) or "") or {}
        if atts.get(":truncated?") is not False:
            fails.append("thing-%s: the store's list of attestations about it was cut short or unreadable, so it was not recounted" % slug)
            continue
        ids = atts.get(":attestation-ids") or []
        body = _edn(_store("{:query/type :records-by-ids :record-ids [%s]}" % " ".join(json.dumps(a) for a in ids)) or "") or {} if ids else {}
        own = [r.get(":record") or {} for r in body.get(":results") or []
               if ((r.get(":record") or {}).get(":method") or {}).get(":id") == "lexicon/entity-survey"]
        if not own:
            fails.append("thing-%s: the store holds no attestation by the lexicon about it" % slug)
            continue
        # The lexicon has been loaded more than once, so an entity can carry several of its
        # attestations. The newest by :event-time is the one the page must match; if two share
        # the newest time and differ, there is no single answer and that is a failure.
        newest = max(str(r.get(":event-time") or "") for r in own)
        latest = [r.get(":content") or {} for r in own if str(r.get(":event-time") or "") == newest]
        if any((c.get(":name"), c.get(":status"), c.get(":live")) != (latest[0].get(":name"), latest[0].get(":status"), latest[0].get(":live")) for c in latest):
            fails.append("thing-%s: the lexicon's newest attestations in the store disagree with each other" % slug)
            continue
        content = latest[0]
        if content.get(":name") != title:
            fails.append("thing-%s is titled %r; the lexicon's attestation in the store names it %r" % (slug, title, content.get(":name")))
        want = " · ".join(w for w in (content.get(":status"), content.get(":live")) if w)
        if label != want:
            fails.append("thing-%s shows %r; the store gives %r" % (slug, label, want))
    if stores and not asked and not fails:
        fails.append("the page lists a store as a source but no card says it was read from it")
    return fails


def _all_records(type_id):
    """Every record of a type as the store lists them, following :next-after while the answer
    is cut short. Returns (records, complete?) or (None, False) when the store does not answer."""
    out, seen, after = [], set(), None
    while True:
        text = _store("{:query/type :records-by-type :type-revision [:%s 1] :limit 200%s}" % (type_id, ' :after "%s"' % after if after else ""))
        if text is None:
            return None, False
        d = _edn(text) or {}
        recs = d.get(":records")
        if not isinstance(recs, list):
            return None, False
        new = [r for r in recs if r.get(":id") not in seen]
        seen.update(r.get(":id") for r in new)
        out += new
        if d.get(":truncated?") is False:
            return out, True
        if not new or not d.get(":next-after"):
            return out, False
        after = d[":next-after"]


def cascade_recount(page):
    """Failures where a benefit card, or a card under "For the people who run it", links other
    capabilities than the store's enlarges records give it. The store is asked here, with this
    file's own reader: every [:cascade/capability 1] record for its id, every [:cascade/enlarges 1]
    record for its two ends. A card id is the capability id with a prefix: B.. -> ben-B..,
    K.. -> cap-K.., G.. -> gap-G.., R-K.. -> run-K... A cut-short list is a failure that says so."""
    caps, ok1 = _all_records("cascade/capability")
    links, ok2 = _all_records("cascade/enlarges")
    if caps is None or links is None:
        return [NO_ANSWER + " at %s, so the benefit cards could not be recounted" % time.strftime("%H:%M UTC", time.gmtime())]
    if not (ok1 and ok2):
        return ["the store's list of capabilities or of enlarges links was cut short, so the benefit cards were not recounted"]

    def cid(c):
        c = str(c)
        return "run-" + c[2:] if c.startswith("R-") else {"B": "ben-", "K": "cap-", "G": "gap-"}.get(c[:1], "?-") + c

    name = {r.get(":id"): (r.get(":asserted-content") or {}).get(":capability/id") for r in caps}
    if None in name.values() or not name:
        return ["the store's capability records could not be read (%d records, some with no id)" % len(caps)]
    want, want_out = {}, {}
    for r in links:
        ends = {e.get(":role"): (e.get(":target") or {}).get(":clusion/id") for e in r.get(":endpoints") or []}
        a, b = name.get(ends.get(":from")), name.get(ends.get(":to"))
        if not a or not b:
            return ["an enlarges link in the store points at something that is not a capability record"]
        sign = (r.get(":asserted-content") or {}).get(":sign")
        if sign != ":plus":
            # The page draws every link as "enlarges"/"enlarged by". A minus link drawn that way
            # would say the opposite of the record (claude-14, 2026-11-30).
            return ["the store holds an enlarges link from %s to %s with sign %s; this checker only knows how a plus link is drawn, so the links were not recounted" % (a, b, sign)]
        want.setdefault(cid(b), set()).add(cid(a))
        want_out.setdefault(cid(a), set()).add(cid(b))
    cards = cards_of(page)
    mine = sorted(c for c in cards if c.startswith("ben-") or c.startswith("run-"))
    fails = [] if mine else ["no benefit cards to recount"]
    for c in mine:
        ul = re.search(r"<b>In</b><ul>(.*?)</ul>", card_body(page, c), flags=re.S)
        got = set(re.findall(r'href="#((?:cap|gap)-[^"]+)"', ul.group(1))) if ul else set()
        if got != want.get(c, set()):
            fails.append("%s links %s, the store's enlarges records give %s" % (c, sorted(got), sorted(want.get(c, set()))))
    # The same links read from the other end: a card that enlarges something says so under Out,
    # and that is where a reader goes from a capability to what it enlarges. (claude-14,
    # 2026-11-30: a false Out row, and a true one deleted, both passed while only In was read.)
    for c in sorted(x for x in cards if x.startswith(("cap-", "gap-", "run-"))):
        ul = re.search(r"<b>Out</b><ul>(.*?)</ul>", card_body(page, c), flags=re.S)
        got = set(re.findall(r'href="#((?:ben|run)-[^"]+)"', ul.group(1))) if ul else set()
        if got != want_out.get(c, set()):
            fails.append("%s says under Out that it enlarges %s, the store's enlarges records give %s" % (c, sorted(got), sorted(want_out.get(c, set()))))
    expected = {cid(v) for v in name.values() if str(v)[:1] == "B" or str(v).startswith("R-")}
    fails += ["the store has the capability behind %s, and the page has no card for it" % c for c in sorted(expected - set(mine))]
    fails += ["the page has %s, and the store has no capability behind it" % c for c in sorted(set(mine) - expected)]
    return fails


def judge(page, check_files=True, check_store=True):
    """[(promise, name, ok, detail)] for one page text."""
    res = []

    def add(promise, name, fails):
        res.append((promise, name, not fails, "; ".join(fails[:4]) + (" (+%d more)" % (len(fails) - 4) if len(fails) > 4 else "")))

    cards = cards_of(page)
    ids = set(re.findall(r'\bid="([^"]+)"', page))
    articles = len(re.findall(r"<article\b", page))
    add("outside", "every card on the page was parsed by this checker",
        ["%d article elements, %d parsed as cards" % (articles, len(cards))] if articles != len(cards) or not cards else [])

    # outside: structure
    seen, todo = set(), [ENTRY]
    while todo:
        c = todo.pop()
        if c in seen or c not in cards:
            continue
        seen.add(c)
        todo += list(cards[c][0])
    add("outside", "there is one entry card and every card is reachable from it",
        (["no entry card #%s" % ENTRY] if ENTRY not in cards else []) +
        ["%s is not reachable" % c for c in cards if c not in seen])
    add("outside", "no link on the page points at nothing",
        sorted({"#" + t for t in re.findall(r'href="#([^"]+)"', page) if t not in ids}))
    add("outside", "every card has an In and an Out, or a marked gap where the data records none",
        ["%s has no %s" % (c, side) for c, (_l, i, o, _g) in cards.items()
         for side, n in (("In", i), ("Out", o)) if n == 0] + (["no cards at all"] if not cards else []))
    index = re.search(r'<div class="gapindex".*?</div>\s*(?=<div class="detail")', page, flags=re.S)
    fails = []
    if not index:
        fails.append("no gap index")
    else:
        blocks = dict((k, len(re.findall(r"<tr><td>", b))) for k, b in
                      re.findall(r'<details id="gi-(\w+)">(.*?)</details>', index.group(0), flags=re.S))
        marked = sum(g for _l, _i, _o, g in cards.values())
        if blocks.get("io") != marked:
            fails.append("%d gaps marked on cards, %s listed in the index" % (marked, blocks.get("io")))
        head = re.search(r"<h2>To fill in: (\d+)</h2>", index.group(0))
        if not head or int(head.group(1)) != sum(blocks.values()):
            fails.append("the index heading says %s, its tables hold %d" % (head.group(1) if head else "nothing", sum(blocks.values())))
    add("outside", "the index of things to fill in agrees with the cards", fails)
    fails = []
    tabs = dict(re.findall(r'<section\b[^>]*\bid="p-(\w+)"[^>]*>(.*?)</section>', page, flags=re.S))
    fails += ["the %s tab is missing" % t for t in TABS if t not in tabs]
    for key, body in tabs.items():
        top = text_of(re.split(r'<div class="gapindex"|<div class="detail"', body)[0])
        n = len(re.findall(r"[A-Za-z][A-Za-z0-9'’-]*", top))
        if n > MAX_WORDS:
            fails.append("%s top screen is %d words" % (key, n))
        fails += ["%s top screen shows the id %s" % (key, i) for i in sorted(set(ID_PATTERN.findall(top)))]
    add("outside", "each top screen is at most %d words and shows no registry id" % MAX_WORDS,
        fails)
    fails = []
    if "tc" not in tabs:
        fails.append("no Triangle Cubed tab to check")
    else:
        source = ""
        for path in source_paths(page):
            if os.path.dirname(os.path.expanduser(path)) != TC_CACHE:
                continue
            try:
                raw = open(os.path.expanduser(path), encoding="utf-8", errors="replace").read()
            except OSError:
                continue
            source += " " + _norm(text_of(re.sub(r"<!--.*?-->", "", raw, flags=re.S)))
        quotes = re.findall(r"<q\b[^>]*>(.*?)</q>", tabs["tc"], flags=re.S)
        if not quotes:
            fails.append("the tab quotes nothing")
        fails += ["not on their pages as listed in the source table: %r" % text_of(q)[:60] for q in quotes
                  if _norm(text_of(q)) not in source]
    add("outside", "every quoted Triangle Cubed sentence is on their pages word for word", fails)

    # sources
    fails = []
    states = states_of(page)
    spans = len(re.findall(r'class="state\b', page))
    if spans != len(states) or not states:
        fails.append("%d state labels on the page, %d parsed" % (spans, len(states)))
    listed = {os.path.basename(p) for p in source_paths(page)} | {os.path.basename(PAGE)[:-5] + ".verdict.json"} \
        | set(re.findall(r'<tr\b[^>]*\bdata-store="([^"]+)"', page))
    for label, title in states:
        named = re.search(r"read from (\S+)", title)
        if named and named.group(1) not in listed:
            fails.append("state %r names %s, which the page's source table does not list" % (label, named.group(1)))
        elif not named and label != "not yet measured":
            fails.append("state %r names no source" % label)
    add("sources", "every state label names a file in the page's source table, or says it is not measured", fails)
    add("sources", "states and gap marks recounted from the source files agree with the page",
        recount(page) if check_files else [])
    if re.search(r'<tr\b[^>]*\bdata-store="', page):
        add("sources", "the named things read from the store are what the store says now", store_recount(page) if check_files and check_store else [])
        add("sources", "the links between capabilities and what they enlarge are the store's, read from both ends (titles, 'a capability of' rows, counts of work items, witnesses and quoted lines are not recounted)", cascade_recount(page) if check_files and check_store else [])
    rows = re.findall(r'<tr data-path="([^"]+)" data-sha="([^"]+)"', page)
    fails = [] if rows else ["the page lists no source files"]
    if check_files:
        for path, sha in rows:
            try:
                now = sha_file(html.unescape(path))
            except OSError:
                fails.append("%s is gone" % path)
                continue
            if now != sha:
                fails.append("%s has changed since the page was written" % os.path.basename(path))
    add("sources", "every file the page was read from is unchanged since it was written (else the page is stale)", fails)

    # checkable
    fails = ["outside resource: " + m[:60] for m in re.findall(r'<(?:script|img|iframe|link|audio|video|source)\b[^>]*\b(?:src|href)="[^"]*"', page)]
    fails += ["outside resource in a style: " + m[:60] for m in re.findall(r"url\([^)]*\)|@import[^;]*;", page)]
    add("checkable", "the page is one static file with no outside resources", fails)
    return res


def _norm(text):
    for a, b in (("’", "'"), ("‘", "'"), ("“", '"'), ("”", '"'), ("\xa0", " ")):
        text = text.replace(a, b)
    return re.sub(r"\s+", " ", text).strip()


def _git(*args):
    try:
        r = subprocess.run(["git", "-C", REPO] + list(args), capture_output=True, text=True, timeout=20)
    except (OSError, subprocess.SubprocessError):
        return None
    return r.stdout if r.returncode == 0 else None


def _dirty(paths=None):
    """True when the files have uncommitted changes, or git cannot say (an empty answer is clean)."""
    out = _git("status", "--porcelain", "--", *(paths or [VERIFIER]))
    return out is None or bool(out.strip())


def commits_since(commit, paths):
    """Commits to paths after commit, or None when git cannot say (an unknown commit included).
    None is never read as zero."""
    if not re.fullmatch(r"[0-9a-f]{7,40}", str(commit or "")):
        return None
    out = _git("rev-list", "--count", "%s..HEAD" % commit, "--", *paths)
    try:
        return int(out.strip()) if out is not None else None
    except ValueError:
        return None


def authors_of(paths):
    """The Agent-Id trailers of every commit to paths, or None when git cannot say."""
    out = _git("log", "--format=%(trailers:key=Agent-Id,valueonly)", "--", *paths)
    if out is None:
        return None
    return {line.strip() for line in out.splitlines() if line.strip()}


AGENCY = "http://localhost:7070/api/alpha/invoke/jobs/"


def fetch_job(job_id):
    """The Agency job record, {} when Agency says there is no such job, None when it does not answer."""
    import urllib.error
    import urllib.request
    if not re.fullmatch(r"[\w-]+", str(job_id or "")):
        return {}
    try:
        with urllib.request.urlopen(AGENCY + job_id, timeout=5) as r:
            return (json.load(r) or {}).get("job") or {}
    except urllib.error.HTTPError as e:
        return {} if e.code == 404 else None   # only "not found" means there is no such job
    except (OSError, ValueError):
        return None


def job_problem(row, job):
    """Why the row's job does not back the row, '' when it does, None when Agency did not answer."""
    if not row.get("job"):
        return "it names no Agency job"
    if job is None:
        return None
    if not job:
        return "Agency has no job %s" % row.get("job")
    if job.get("agent-id") != row.get("by"):
        return "its job was run by %s" % job.get("agent-id")
    when = _git("show", "-s", "--format=%cI", str(row.get("commit")))
    try:
        import datetime
        committed = datetime.datetime.fromisoformat(when.strip())
        started = datetime.datetime.fromisoformat(re.sub(r"(\.\d{6})\d*Z$", r"\1+00:00", str(job.get("started-at"))).replace("Z", "+00:00"))
    except (AttributeError, ValueError):
        return "its job's start cannot be compared with the commit"
    return "its job started before the commit it says it read" if started < committed else ""


def read_reviews(path=None):
    try:
        rows = json.load(open(path or REVIEWS, encoding="utf-8")).get("reviews") or []
    except (OSError, ValueError):
        return []
    return [r for r in rows if isinstance(r, dict)]


def _repo_path(p):
    """A path as this repo names it: 'scripts/x.py'. A path in another repo keeps its repo's name
    in front and so matches nothing here."""
    p = os.path.normpath(os.path.expanduser(str(p)))
    for lead in (os.path.join(HOME, "code/futon3c") + os.sep, "futon3c" + os.sep):
        if p.startswith(lead):
            return p[len(lead):]
    return p


def _row_is_of(row, paths, mentions, every=True):
    """Is this review row a read of these files? A row that names its file or files ("file": a
    path or a list of paths, as this repo names them) is a read of exactly those, whatever else
    its text mentions; with every=True it must name every one of paths (a read of walk.js alone
    is not a read of the walk and its judge), with every=False any one. A row without "file"
    (the older rows) is matched on its heading, the text before the first "diff", comma, bracket
    or semicolon, where the row says what was read; a program mentioned later does not count.
    An older row of some other shape is not counted: the failure is a read that has to be
    recorded again, never a read credited to the wrong file."""
    named = row.get("file")
    if named:
        named = set(_repo_path(f) for f in (named if isinstance(named, list) else [named]))
        want = set(_repo_path(p) for p in paths)
        return want <= named if every else bool(want & named)
    head = re.split(r"\bdiffs?\b|[,(;]", str(row.get("read") or ""), maxsplit=1)[0]
    return all(re.search(m, head) for m in mentions)


def program_read(rows, paths, mentions, what, fetch=fetch_job):
    """(current, note) for a program this page's promises rest on. current is True only when the
    newest review row whose "read" matches every pattern in mentions names a commit git resolves,
    is signed by someone who is not an author of those files, was run in an Agency job by that
    signer after the commit, and the files have no commit and no uncommitted change since."""
    mine = [r for r in rows if _row_is_of(r, paths, mentions)]
    if not mine:
        return False, "%s has not been read by anyone but its author" % what
    row = mine[-1]
    since, authors = commits_since(row.get("commit"), paths), authors_of(paths)
    who = "%s was last read by %s at commit %s (%s)" % (what, row.get("by"), row.get("commit"), row.get("at"))
    if authors is None or not authors:
        return False, who + "; its authors cannot be read from git, so the read is not counted"
    if not row.get("by") or row.get("by") in authors:
        return False, who + "; %s is one of its authors, so the read is not counted" % row.get("by")
    if since is None:
        return False, who + "; git does not know that commit, so the read is not counted"
    if since:
        return False, who + "; it has changed in %d commit%s since" % (since, "" if since == 1 else "s")
    if _dirty(paths):
        return False, who + "; the copy now running has changes that are not committed, so the read does not cover it"
    problem = job_problem(row, fetch(row.get("job")) if row.get("job") else {})
    if problem:
        return False, who + "; %s, so the read is not counted" % problem
    return True, who + "; it has not changed since" + (
        "; Agency did not answer, so who ran the read is not confirmed" if problem is None
        else "; Agency confirms %s ran that read" % row.get("by"))


def outside_read(rows, fetch=fetch_job):
    """(current, note) for THIS program; the generators' last outside read is reported in the
    note and does not decide the promise (see the header)."""
    current, note = program_read(rows, [VERIFIER], [r"cascade_live_verify"], "this checking program", fetch)
    gen = [r for r in rows if _row_is_of(r, GENERATORS, [r"cascade_live_page|futon_guide|cascade-live\.html"], every=False)]
    if gen:
        row = gen[-1]
        since = commits_since(row.get("commit"), GENERATORS)
        note += "; the page's generator was last read by %s at commit %s; %s" % (
            row.get("by"), row.get("commit"),
            "commits since unknown" if since is None else "%d commit%s to it since" % (since, "" if since == 1 else "s"))
    else:
        note += "; the page has never been read by anyone but its author"
    return current, note


NAV_PROGRAMS = ["js/cascade-live-guarantees/walk.js", "js/cascade-live-guarantees/guarantees.js"]
# The guarantees the navigation judge must report, by name. Written out here, not read from the
# judge, so a judge that drops one, or a nav.json that lists something else, is refused.
NAV_GUARANTEES = {
    "the walk saw the page",
    "at most 1 card is shown at a time",
    "what a link points at is what is shown",
    "every spatial address alias shows its addressed card",
    "the registry map follows its B and K room hierarchy",
    "one tab is shown, and it is the tab the target is in",
    "up: every card shows a link to its parent, and going up always ends at a tab",
    "down: every card shows links to what is inside it, and every card is reached from a tab by shown links",
    "clicking a link lands on what it names",
    "back: the browser's back button returns to where you came from",
    "the collaboration demo preserves filters, causal order, join, counts and standing",
    "each Hazel room states the inference a reader can make",
    "each Hazel room leaves enough screen for reading",
}


def judge_nav(nav, build, page):
    """(state, [(promise, name, ok, detail)], note) from the navigation judge's report. The report
    is not trusted to say what it covered (claude-14, 2026-11-30: a nav.json with one check named
    "anything" was reported as kept): it must carry exactly the guarantees named above, be of this
    writing of the page, and record at least one view per card and tab and one click per Up link,
    counted here from the page."""
    try:
        checks = [(str(c["guarantee"]), c["ok"] is True, json.dumps(c.get("violations") or [])[:200]) for c in nav["checks"]]
        views, clicks = int(nav["views"]), int(nav["clicks"])
    except (KeyError, TypeError, ValueError):
        return "not yet checked", [], "the browser walk on file cannot be read"
    if str(nav.get("build")) != str(build):
        return "not yet checked", [], "the browser walk on file is of an earlier writing of this page"
    cards = cards_of(page)
    ups = len(re.findall(r'<a\b[^>]*\bclass="up"', page))
    names = [n for n, _ok, _d in checks]
    short = []
    if set(names) != NAV_GUARANTEES or len(names) != len(NAV_GUARANTEES):
        short.append("it reports %d guarantees; missing: %s; not expected: %s" % (
            len(names), sorted(NAV_GUARANTEES - set(names)) or "none", sorted(set(names) - NAV_GUARANTEES) or "none"))
    if views < len(cards) + 4:
        short.append("it saw %d views; the page has %d cards and 3 tabs" % (views, len(cards)))
    downs = sum(len(re.findall(r"<a\b", para)) for para in re.findall(r'<p class="contains">(.*?)</p>', page, flags=re.S))
    if clicks < ups + downs + 3:
        short.append("it made %d clicks; the page has %d Up links, %d links down and 3 tab links" % (clicks, ups, downs))
    rows = [("navigable", name, ok, "" if ok else detail) for name, ok, detail in checks if name in NAV_GUARANTEES]
    rows.append(("navigable", "the browser walk covered this page and reported every guarantee", not short, "; ".join(short)))
    tall = (nav.get("taller_than_a_screen") or []) + (nav.get("views_taller_than_a_screen") or [])
    note = "walked in a browser from the published file (not through the web server): %d views, %d clicks; %d view%s taller than a %s px screen%s" % (
        views, clicks, len(tall), "" if len(tall) == 1 else "s", nav.get("screen"),
        " (%s)" % ", ".join("%s %s px" % (t.get("view") or t.get("card") or "the opening view", t.get("height")) for t in tall[:6]) if tall else "")
    return ("kept" if all(ok for _p, _n, ok, _d in rows) else "broken"), rows, note


def navigable(page_path, build, rows=None, fetch=fetch_job):
    """The fourth promise, "You can find your way". It is judged by js/cascade-live-guarantees (a
    browser walk, then relations over what the walk saw), which writes <page>.nav.json; judge_nav
    decides whether that report can be believed. Like the third promise it is "partly" until the
    walk and the judge have been read by someone who wrote neither."""
    try:
        nav = json.load(open(re.sub(r"\.html$", "", page_path) + ".nav.json", encoding="utf-8"))
        page = open(page_path, encoding="utf-8").read()
    except (OSError, ValueError):
        return "not yet checked", [], "no browser walk of this page is on file"
    state, checks, note = judge_nav(nav, build, page)
    current, read = program_read(rows or [], NAV_PROGRAMS, [r"walk\.js", r"guarantees\.js"],
                                 "the walk and its judge (walk.js, guarantees.js)", fetch)
    if state == "kept" and not current:
        state = "partly"
    return state, checks, note + "; " + read


def verdict(page_path, reviews_path=None):
    page = open(page_path, encoding="utf-8").read()
    res = judge(page)
    authority_fails = authority_recount(page, page_path)
    res.append(("sources", "the War Machine authoritative card and public projection agree with the latest holder transition",
                not authority_fails, "; ".join(authority_fails[:4]) +
                (" (+%d more)" % (len(authority_fails) - 4) if len(authority_fails) > 4 else "")))
    pbloom_fails = pbloom_recount(page)
    res.append(("sources", "the p(bloom) drill-down states the checked causal contrast and refuses an unobserved number",
                not pbloom_fails, "; ".join(pbloom_fails)))
    registry_fails = registry_landing_recount(page)
    res.append(("sources", "the #futon landing card exposes every authoritative registry hall, room and standing",
                not registry_fails, "; ".join(registry_fails[:4]) +
                (" (+%d more)" % (len(registry_fails) - 4) if len(registry_fails) > 4 else "")))
    collaboration_fails = collaboration_exhibit_recount(page)
    res.append(("sources", "the collaboration exhibit shows both causal paths and keeps both mutual certificates false",
                not collaboration_fails, "; ".join(collaboration_fails[:4]) +
                (" (+%d more)" % (len(collaboration_fails) - 4) if len(collaboration_fails) > 4 else "")))
    build = re.search(r'data-build="([^"]+)"', page)
    promises = {}
    for key in ("sources", "checkable", "outside"):
        promises[key] = "kept" if all(ok for p, _n, ok, _d in res if p == key) else "broken"
    # A store that did not answer leaves its rows unconfirmed, not wrong: partly, with the time.
    bad = [d for p, _n, ok, d in res if p == "sources" and not ok]
    if bad and all(d.startswith(NO_ANSWER) for d in bad):
        promises["sources"] = "partly"
    reviews = read_reviews(reviews_path)
    current, note = outside_read(reviews)
    promises["navigable"], nav_rows, nav_note = navigable(page_path, build.group(1) if build else None, reviews)
    res += nav_rows
    if promises["outside"] == "kept" and not current:
        promises["outside"] = "partly"
    return {"page": os.path.basename(page_path), "build": build.group(1) if build else None,
            "page_sha256": hashlib.sha256(page.encode("utf-8")).hexdigest(),
            "checked_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()), "checked_epoch": int(time.time()),
            "checker": "futon3c/scripts/cascade_live_verify.py",
            "promises": promises, "outside_read": note, "navigation": nav_note,
            "checks": [{"promise": p, "check": n, "ok": ok, "detail": d} for p, n, ok, d in res]}


def selftest(page_path):
    """Damage the page, and the review record, in the way each check is named for. Returns the
    number of damaged inputs that were NOT refused."""
    page = open(page_path, encoding="utf-8").read()
    clean = [r for r in judge(page, check_store=False) if not r[2]]
    if clean:
        print("the undamaged page already fails (%s); the bad cases below prove less than they should" % clean[0][1])
    first = re.search(r'<article class="card[^"]*" id="(part-[^"]+)">.*?</article>', page, flags=re.S)
    C_PARSED = "every card on the page was parsed by this checker"
    C_REACH = "there is one entry card and every card is reachable from it"
    C_LINK = "no link on the page points at nothing"
    C_IO = "every card has an In and an Out, or a marked gap where the data records none"
    C_INDEX = "the index of things to fill in agrees with the cards"
    C_TOP = "each top screen is at most %d words and shows no registry id" % MAX_WORDS
    C_QUOTE = "every quoted Triangle Cubed sentence is on their pages word for word"
    C_STATE = "every state label names a file in the page's source table, or says it is not measured"
    C_RECOUNT = "states and gap marks recounted from the source files agree with the page"
    C_SHA = "every file the page was read from is unchanged since it was written (else the page is stale)"
    C_STATIC = "the page is one static file with no outside resources"
    quote = re.search(r"<q>(\w+)", page)
    part_state = re.search(r'(id="part-R6">.*?<span class="state" title="[^"]*">)Working', page, flags=re.S)
    damaged = [
        ("a card removed (links to it dangle)", page.replace(first.group(0), "", 1), C_LINK),
        ("a card nothing links to", page.replace("</article>", '</article><article class="card k-part" id="orphan"><b>In</b><ul><li>x</li></ul><b>Out</b><ul><li>x</li></ul></article>', 1), C_REACH),
        ("a card with an empty In", re.sub(r"<b>In</b><ul>.*?</ul>", "<b>In</b><ul></ul>", page, count=1, flags=re.S), C_IO),
        ("a gap marked on a card but not indexed", re.sub(r"(<b>Out</b><ul>)", r'\1<li class="gapmark">[gap: unlisted]</li>', page, count=1), C_INDEX),
        ("an outside resource", page.replace("</main>", '<img src="https://example.org/x.png"></main>', 1), C_STATIC),
        ("a top screen padded past its limit", page.replace('<section id="p-futon">', '<section id="p-futon"><p>' + "word " * 210 + "</p>", 1), C_TOP),
        ("a registry id on a top screen", page.replace('<section id="p-wm">', '<section id="p-wm"><p>see R9</p>', 1), C_TOP),
        ("the Triangle Cubed tab renamed", page.replace('<section id="p-tc">', '<section id="p-tcx">', 1), C_TOP),
        ("the Triangle Cubed tab renamed (quotes unchecked)", page.replace('<section id="p-tc">', '<section id="p-tcx">', 1), C_QUOTE),
        ("a changed word inside a quotation", page.replace(quote.group(0), "<q>Zzyzx", 1) if quote else page, C_QUOTE),
        ("a card whose tag this checker cannot parse", page.replace('<article class="card k-part" id="part-R6">', '<article data-x="1" id="part-R6" class="k-part">', 1), C_PARSED),
        ("a source file recorded with another content hash", re.sub(r'(<tr data-path="[^"]+" data-sha=")[0-9a-f]{8}', r"\g<1>00000000", page, count=1), C_SHA),
        ("a state with no source", page.replace("</main>", '<span class="state" title="">Working</span></main>', 1), C_STATE),
        ("a state with no source, attributes reordered", page.replace("</main>", '<span id="x" title="" class="state">Working</span></main>', 1), C_STATE),
        ("a state naming a file the page does not list", page.replace("</main>", '<span class="state" title="read from elsewhere.json">Working</span></main>', 1), C_STATE),
        ("a part shown as Working that its file calls otherwise", re.sub(r'(id="part-R15">.*?<span class="state" title="[^"]*">)Partly', r"\1Working", page, count=1, flags=re.S), C_RECOUNT),
        # The two count cases are built from whatever the page shows now. They were pinned to
        # "0 of 3" and became no-ops when the map changed (found 2026-11-30: reported MISSED).
        ("a step whose count is one too high",
         re.sub(r'(<h3>Notice <span class="tag">perceive</span> <span class="state" title=")(\d+)( of )',
                lambda m: m.group(1) + str(int(m.group(2)) + 1) + m.group(3), page, count=1), C_RECOUNT),
        ("a top-screen count no step card has",
         re.sub(r'title="\d+ of \d+ parts working', 'title="99 of 99 parts working', page, count=1), C_RECOUNT),
        ("a gap mark where the files record an input", re.sub(r'(id="part-R6">.*?<b>In</b><ul>).*?</ul>', r'\1<li class="gapmark">[gap: no input recorded]</li></ul>', page, count=1, flags=re.S), C_RECOUNT),
        ("an input link no file records", re.sub(r'(id="part-R15">.*?<b>In</b><ul>).*?</ul>', r'\1<li><a href="#part-R6">from somewhere</a></li></ul>', page, count=1, flags=re.S), C_RECOUNT),
    ]
    C_STORE = "the named things read from the store are what the store says now"
    if 'data-store="' in page:
        named = re.search(r'(<article\b[^>]*\bid="thing-agency"[^>]*>.*?<h3>)([^<]*)', page, flags=re.S)
        damaged += [
            ("a named thing whose title is not the store's", page.replace(named.group(0), named.group(1) + "Agincourt ", 1) if named else page, C_STORE),
            ("a named thing the store does not hold", page.replace('id="thing-agency"', 'id="thing-no-such-entry"', 1), C_STORE),
            ("a retitled named thing whose state title is reworded to slip past (claude-14's case)",
             re.sub(r'(<article\b[^>]*\bid="thing-agency"[^>]*>.*?<h3>)([^<]*)(.*?)title="read from substrate-2"',
                    r'\1Agincourt \3title="read from substrate-2 (live)"', page, count=1, flags=re.S), C_STORE),
            ("a named thing whose state is not the store's", re.sub(
                r'(<article\b[^>]*\bid="thing-agency"[^>]*>.*?title="read from substrate-2">)[^<]*', r"\1retired", page, count=1, flags=re.S), C_STORE),
            ("a named thing whose heading names no source at all", re.sub(
                r'(<article\b[^>]*\bid="thing-agency"[^>]*>.*?)title="read from substrate-2"', r'\1title="trust me"', page, count=1, flags=re.S), C_STORE),
            ("a state read from a store the page does not list", page.replace('data-store="substrate-2"', 'data-store="elsewhere"', 1), C_STATE),
        ]
    C_CASCADE = "the links between capabilities and what they enlarge are the store's, read from both ends (titles, 'a capability of' rows, counts of work items, witnesses and quoted lines are not recounted)"
    if 'data-store="' in page:
        damaged += [
            ("a benefit enlarged by a capability the store does not give it", re.sub(r'(id="ben-B01">.*?<b>In</b><ul>)', r'\1<li><a href="#cap-K12">enlarged by: x</a></li>', page, count=1, flags=re.S), C_CASCADE),
            ("a benefit with a link the store gives it removed", _drop_row(page, "ben-B01", "In", "cap-K5"), C_CASCADE),
            ("a benefit card the store has no capability for", page.replace('id="ben-B01"', 'id="ben-B99"', 1), C_CASCADE),
            ("a capability card saying under Out that it enlarges what the store does not give it (claude-14's case)", re.sub(r'(id="cap-K12">.*?<b>Out</b><ul>)', r'\1<li><a href="#ben-B01">enlarges: x</a></li>', page, count=1, flags=re.S), C_CASCADE),
            ("a capability card with an Out link the store gives it removed (claude-14's case)", _drop_row(page, "cap-K5", "Out", "ben-B03"), C_CASCADE),
            ("an operator card linked to a capability the store does not give it", re.sub(r'(id="run-K4">.*?<b>In</b><ul>)', r'\1<li><a href="#cap-K7">enlarged by: x</a></li>', page, count=1, flags=re.S), C_CASCADE),
        ]
    missed = 0
    for what, text, check in damaged:
        # the store is asked only for the cases about the store (each asking is ~50 queries)
        hit = [r for r in judge(text, check_store=(check in (C_STORE, C_CASCADE))) if r[1] == check and not r[2]] if text != page else []
        print("%s  %s -> %s" % ("refused" if hit else "MISSED ", what, hit[0][3][:90] if hit else "the check passed"))
        missed += not hit

    authority_cases = [
        ("the authoritative standing changed in the page only",
         re.sub(r'(id="wm-authoritative-status".*?<span class="state"[^>]*>)[^<]+',
                r'\1conformant', page, count=1, flags=re.S)),
        ("the authoritative residual removed from the page",
         page.replace("wm-residual/missing-concrete-three-layer-denominator", "residual-removed-from-page")),
        ("the public source link removed from the authoritative card",
         page.replace(AUTHORITY_URL, "https://example.invalid/not-the-source", 1)),
        ("the current Hazel workspace removed from the page",
         page.replace('id="wm-hazel-workspace"', 'id="wm-hazel-workspace-removed"', 1)),
        ("the War Machine specification history removed from the page",
         page.replace('id="wm-specification-history"', 'id="wm-specification-history-removed"', 1)),
        ("the archaeological Lean view removed from the page",
         page.replace('id="wm-legacy-lean-view"', 'id="wm-legacy-lean-view-removed"', 1)),
    ]
    for what, text in authority_cases:
        fails = authority_recount(text, page_path) if text != page else []
        print("%s  %s -> %s" % ("refused" if fails else "MISSED ", what, fails[0][:90] if fails else "the check passed"))
        missed += not fails

    # The review record. A read counts only if all three hold; each bad row breaks one.
    head = (_git("rev-parse", "--short=9", "HEAD") or "").strip()
    authors = sorted(authors_of([VERIFIER]) or [])
    good = {"by": "nobody-who-wrote-it", "at": "now", "commit": head, "read": "cascade_live_verify.py", "job": "j1"}
    later = {"agent-id": "nobody-who-wrote-it", "started-at": "2999-01-01T00:00:00.123456789Z"}
    jobs = {"j1": later, "j-other": dict(later, **{"agent-id": "someone-else"}),
            "j-early": dict(later, **{"started-at": "2000-01-01T00:00:00Z"}), "j-down": None}
    fetch = lambda j: jobs.get(j, {})
    dirty = _dirty()
    last = (_git("log", "-1", "--format=%h", "--", VERIFIER) or "").strip()
    before = (_git("rev-parse", "--short=9", last + "~1") or "").strip() if last else ""
    rows = [
        ("a read by a non-author at HEAD (the one case that should count)", [good], not dirty),
        ("a read naming a commit git does not know", [dict(good, commit="deadbeef")], False),
        ("a read naming something that is not a commit", [dict(good, commit="HEAD")], False),
        ("a read signed by an author of this file", [dict(good, by=authors[0] if authors else None)], False),
        ("a read with no name on it", [dict(good, by="")], False),
        ("a read of this file from before its last change", [dict(good, commit=before)], False),
        ("an older read of this file, then a newer read of the page only", [dict(good, commit=before), dict(good, read="cascade-live.html")], False),
        ("no read of this file at all", [dict(good, read="cascade-live.html")], False),
        ("a read with no Agency job", [dict(good, job="")], False),
        ("a read naming a job Agency does not have", [dict(good, job="j-none")], False),
        ("a read whose job another seat ran", [dict(good, job="j-other")], False),
        ("a read whose job started before the commit", [dict(good, job="j-early")], False),
        ("a read whose job cannot be confirmed because Agency is down (counted, and said so)", [dict(good, job="j-down")], not dirty),
    ]
    for what, rs, want in rows:
        got = outside_read(rs, fetch)[0]
        ok = got == want
        print("%s  review: %s -> %s" % (("counted" if got else "refused") if ok else "MISSED ", what, outside_read(rs, fetch)[1][:110]))
        missed += not ok
    # The navigation report. The good one is built from the page; each bad one must not be "kept".
    n_cards, n_up = len(cards_of(page)), len(re.findall(r'<a\b[^>]*\bclass="up"', page))
    n_down = sum(len(re.findall(r"<a\b", para)) for para in re.findall(r'<p class="contains">(.*?)</p>', page, flags=re.S))
    good_nav = {"build": "b", "views": n_cards + 4, "clicks": n_up + n_down + 3, "screen": 768,
                "checks": [{"guarantee": g, "ok": True, "violations": []} for g in sorted(NAV_GUARANTEES)]}
    navs = [
        ("a full report (the one case that should be kept)", good_nav, "kept"),
        ("a report with one check named 'anything'", dict(good_nav, checks=[{"guarantee": "anything", "ok": True}]), "broken"),
        ("a report with one guarantee dropped", dict(good_nav, checks=good_nav["checks"][1:]), "broken"),
        ("a report with an extra, unknown guarantee", dict(good_nav, checks=good_nav["checks"] + [{"guarantee": "anything", "ok": True}]), "broken"),
        ("a report whose walk saw one view", dict(good_nav, views=1), "broken"),
        ("a report whose walk clicked once", dict(good_nav, clicks=1), "broken"),
        ("a report whose walk clicked no link down", dict(good_nav, clicks=n_up + 3), "broken"),
        ("a report with a guarantee that failed", dict(good_nav, checks=[dict(c, ok=(k != 2)) for k, c in enumerate(good_nav["checks"])]), "broken"),
        ("a report whose ok is the word 'yes'", dict(good_nav, checks=[dict(c, ok="yes") for c in good_nav["checks"]]), "broken"),
        ("a report of another writing of the page", dict(good_nav, build="other"), "not yet checked"),
        ("a report with no checks field", {"build": "b", "views": 500, "clicks": 500}, "not yet checked"),
    ]
    for what, nav, want in navs:
        got = judge_nav(nav, "b", page)[0]
        print("%s  navigation: %s -> %s" % ("MISSED " if got != want else "kept   " if got == "kept" else "refused", what, got))
        missed += got != want
    got = program_read([dict(good, read="walk.js and guarantees.js", by=(sorted(authors_of(NAV_PROGRAMS) or ["?"])[0]))], NAV_PROGRAMS,
                       [r"walk\.js", r"guarantees\.js"], "the walk and its judge", fetch)
    print("%s  navigation: a read of the walk signed by its author -> %s" % ("MISSED " if got[0] else "refused", got[1][:90]))
    missed += got[0]
    got = program_read([dict(good, read="walk.js only")], NAV_PROGRAMS, [r"walk\.js", r"guarantees\.js"], "the walk and its judge", fetch)
    print("%s  navigation: a read that names only one of the two programs -> %s" % ("MISSED " if got[0] else "refused", got[1][:90]))
    missed += got[0]
    if dirty:
        print("note: this file has uncommitted changes, which no review row can cover; commit before relying on the verdict")
    return missed


def main(argv):
    if len(argv) > 1 and argv[1] == "--selftest":
        return 1 if selftest(argv[2] if len(argv) > 2 else PAGE) else 0
    page_path = argv[1] if len(argv) > 1 else PAGE
    v = verdict(page_path)
    out = re.sub(r"\.html$", "", page_path) + ".verdict.json"
    tmp = out + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(v, f, indent=1)
    os.replace(tmp, out)
    for c in v["checks"]:
        print("%-4s [%s] %s%s" % ("ok" if c["ok"] else "FAIL", c["promise"], c["check"], "" if c["ok"] else ": " + c["detail"]))
    print("promises: " + ", ".join("%s %s" % kv for kv in v["promises"].items()))
    print(v["outside_read"])
    print(v["navigation"])
    print("wrote " + out)
    return 0 if all(c["ok"] for c in v["checks"]) else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv))
