#!/usr/bin/env python3
"""Cascade Live as one readable, traversable page: wip/cascade-live.html.

  cascade_live_page.py            run the checks, then write the page
  cascade_live_page.py --check    run the checks and the bad cases, write nothing

Joe, 2026-11-30: "a fresh page for me to look at ... build that up so it matches the readable
design"; "The whole cascade is subject to a 'reachability criterion'. We need to be clear what
inputs and outputs are to each element, the graph should be traversable from one clear entry point
to any other point -- these are pretty much 'minimal' requirements to make sense of it and improve
it."

The page is the three top screens of futon_guide.py (War Machine, FUTON, Triangle Cubed) and,
under the FUTON tab, the cascade as cards. One entry card (FUTON). Every other card is reached
from it by links: FUTON -> the five steps and the assurance band -> their parts (the harness
boxes) and the capabilities each step needs -> the benefits weighed -> the gaps that block them.
Every card says what comes in and what goes out, each with a link to the card at the other end.
Where the data records no input or no output, the card prints a marked gap, not a blank.

Nothing in the cards is typed except the plain names of the steps and the glossary of terms: the
rest is read from
  ~/storage/cascade-live/work-grammar/harness-map.json   boxes and wires mapped to our process
  ~/storage/cascade-live/work-grammar/relation.json      benefits, capabilities, gaps, items
  p4ng/empirics-futon/control-stages.edn                 the stage and band of each box
  ~/storage/cascade-live/lean-dag/aif-lean-dag.edn       the wires between boxes, with terms
                                                         (p4ng's copy when that one is absent)

Checks the generator refuses to publish on, each with a constructed bad case:
  - reachability: every card is reached from the entry card by following links;
  - no dangling link: every link lands on a card that exists;
  - inputs and outputs: every card has an In and an Out, each a real row or a marked gap;
  - the top-screen checks of futon_guide.py.
"""
import collections
import copy
import ast
import hashlib
import html
import json
import os
import re
import sys
import time
import urllib.request

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cascade_store  # noqa: E402
import capacity_outcome_model as outcome_model  # noqa: E402
import capacity_evolution_experiment as evolution_model  # noqa: E402
import futon_guide as G  # noqa: E402

HOME = os.path.expanduser("~")
OUT = os.environ.get("CASCADE_LIVE_OUT", "/var/www/zone.hyperreal.enterprises/wip/cascade-live.html")
HERD_OUT = os.environ.get("CAPACITY_HERD_OUT", "/var/www/zone.hyperreal.enterprises/wip/capacity-herd.html")
HERD_ARTWORK = "kindness-cascade-joe.webp"
AUTHORITY_OUT = os.environ.get(
    "CASCADE_LIVE_AUTHORITY_OUT",
    "/var/www/zone.hyperreal.enterprises/wip/cascade-live-authority.json")
AUTHORITY_URL = os.environ.get(
    "CASCADE_LIVE_AUTHORITY_URL",
    "https://zone.hyperreal.enterprises/wip/cascade-live-authority.json")
DISPATCH_OUT = os.environ.get("CASCADE_DISPATCH_OUT",
                              os.path.join(HOME, "storage/cascade-live/cascade-live.dispatch.json"))
DAG = [os.path.join(HOME, "storage/cascade-live/lean-dag/aif-lean-dag.edn"),
       os.path.join(HOME, "code/p4ng/empirics-futon/aif-lean-dag.edn")]
ENTRY = "futon"

STAGES = ["PERCEIVE", "BELIEVE", "EVALUATE", "SELECT", "ACT"]
#: Plain names and sentences of the steps: the same words as the FUTON top screen.
PLAIN = {"PERCEIVE": ("Notice", "It reads its own records."),
         "BELIEVE": ("Keep an account", "It holds one description of itself, open to query."),
         "EVALUATE": ("Weigh", "It scores possible work against the named benefits."),
         "SELECT": ("Choose", "It picks the next work, or declines."),
         "ACT": ("Act", "People and agents do the work; the result is recorded."),
         "assurance": ("No marking its own work",
                       "Nothing counts as done until something outside says so.")}
#: What a wire carries, in words. Only the terms I can gloss with confidence; any other term is
#: printed as its symbol and counted as a gap in the page's own vocabulary.
TERMS = {"o": "what was observed", "mu": "the current belief", "pi": "the chosen policy",
         "u": "the action taken", "world": "the changed world", "eps": "the prediction error",
         "A": "how states show up as observations", "B": "how states change",
         "C": "what is preferred", "C-tau": "what is preferred, by time",
         "G": "the expected cost of each option", "F-pi": "how badly each option fits what was seen",
         "E": "habit: what has been chosen before", "Pi": "how much each source is trusted",
         "Q-pi": "the weight given to each option", "Q-o-pi": "what each option is expected to show",
         # 2026-12-01, on codex-13's relay of Joe's request; checked against machineStateRolloutAtCandidate
         # (a probability for every state at each step 0..T, starting from the current belief) and the
         # registry's :predicted-state row. "how likely each state is", not "the state": it is a distribution.
         "Q-s-pi": "how likely each state is at each step ahead, under each option",
         "s-next": "the predicted next state", "q0": "the starting belief",
         # written 2026-12-01 from the equations registry's :meaning and :defines-note for each
         "o-law": "how likely each observation is, given the last state and action",
         "pref-record": "what a target's record says is wanted, with its evidence, how strongly each counts, and what is ruled out",
         "C-tau-mission": "what is preferred at each step, read from the target's record",
         "C-tau-tokens": "what is preferred at each step, over sets of tokens",
         "step-data-history": "the inputs to choosing an action, built from the recorded history",
         # written 2026-11-30 from the equations registry's own description and the Lean comment
         "a-conc": "the running counts of what was seen in each state", "interp": "a pattern as it is read: what it needs, forbids and produces",
         "r": "which use of a pattern sits inside which", "rates": "how often each check is wrong, in each direction",
         "ref-label": "the reviewed judgement a check is measured against", "T": "how many steps ahead a policy looks",
         "tau": "how sharply it chooses between options", "U-t": "the things a target's own text names",
         "wc": "the verdict on one piece of work: its failures, or none"}
STATUS_WORD = {"R": "Working", "P": "Partly", "-": "Not yet"}


#: The kinds of thing to fill, in the order the index shows them.
GAP_KINDS = collections.OrderedDict([
    ("io", "Parts with no recorded input or output"),
    ("draft", "Draft links to confirm"),
    ("notyet", "Parts nothing realises yet"),
    ("named", "Capabilities claimed or lacking, with no recorded instance of anyone doing them"),
    ("gloss", "Terms with no plain-words gloss"),
    ("against", "Evidence against something this page states as a belief"),
    ("probe", "Named things nothing asks whether they are running"),
    ("backlog", "Open work items that reach no benefit, by the reason recorded"),
    ("lean", "Joins between parts that the Lean model does not make yet"),
    ("maths", "Terms not yet stated in symbols from the Lean source"),
    ("ask", "Our readings of Triangle Cubed, to confirm with them"),
    ("unbuilt", "Sections of this page not built")])
WIRE_FILL = "a wire in the Lean DAG (aif-lean-dag.edn), or a row in aif-equations.edn :holes saying it is absent"
PLUMBING_FILL = "process-edges.json: a process link saying what reaches it or what it hands on"
UNBUILT = [("The Risk line on each part (how it goes wrong)", "from p4ng/empirics-futon/r-wr-factoring.edn"),
           ("Work items as cards (the open items, shown only as counts)", "from relation.json and batch-W*.p1.tsv"),
           ("One recorded cycle of the War Machine (what it saw, weighed and chose)", "from the machine's trace files")]

# The War Machine (first tab): how much of its design the Lean model joins up. The class of each
# wire is gen_lean_dag.bb's; the words are ours.
WM = "wm"
NOT_A_GAP = ("imported", "given")  # join classes with nothing to fill in
LEAN_CLASS = collections.OrderedDict([
    ("imported", ("Joins the Lean model makes",
                  "The receiving part's Lean module imports the module that declares what it receives.")),
    ("given", ("Inputs the model takes as given",
               "What is handed over comes from outside the model (the world the agents act in). The equations "
               "registry records that the Lean model takes it as given and states nothing about it, so there is no join to make.")),
    ("term-present-not-imported", ("Joins half made: the term is in Lean, the import is not",
                                   "What is handed over has a Lean declaration, but the receiving part's module does not import it.")),
    ("absent", ("Joins the Lean model does not have",
                "Nothing in the Lean model declares what is handed over, or nothing in the receiving part takes it.")),
    ("other", ("Joins with no Lean module at one end",
               "No Lean module is placed at the sending or the receiving part."))])

JOIN_ANCHORS = {}  # stable join-row id -> War Machine class card


def join_anchor(a, b):
    return "wm-join-%s-%s" % (a, b)


def _all_wires_read(wires, dag_path):
    """True only when the diagram was read and this program parsed as many joins as the diagram
    says it has (:registry-edges). A missing diagram, or one whose edges are written in a form
    this program does not parse, gives an empty class of gaps that means nothing."""
    try:
        said = re.search(r":registry-edges\s+(\d+)", open(dag_path, encoding="utf-8").read())
    except (OSError, TypeError):
        return False
    return bool(said) and len(wires) > 0 and len(wires) == int(said.group(1))


WM_LIMITS = os.path.join(HOME, "storage/cascade-live/wm-joins/open-limits.json")
AUTHORITY_LEDGER = os.path.join(
    HOME, "code/futon4/holes/missions/M-formal-cascade-live/registry-ledger-v1.jsonl")
WORKING_MODEL = os.path.join(
    HOME, "code/futon4/holes/missions/M-formal-cascade-live/instantiate-working-model-v1.json")
PBLOOM_DIR = os.path.join(HOME, "code/futon3c/holes/labs/M-diagramprover")
PBLOOM_CONTRACT = os.path.join(PBLOOM_DIR, "PBLOOM-COLLABORATION-CONTRACT.md")
PBLOOM_SPEC = os.path.join(PBLOOM_DIR, "pbloom-collaboration-causal-spec.json")
PBLOOM_RECEIPT = os.path.join(PBLOOM_DIR, "pbloom-collaboration-receipt-v1.edn")
PBLOOM_MARKOV_DOC = os.path.join(PBLOOM_DIR, "PBLOOM-MARKOV-SCENARIOS.md")
PBLOOM_MARKOV_SPEC = os.path.join(PBLOOM_DIR, "pbloom-markov-scenarios-v1.edn")
PBLOOM_MARKOV_RECEIPT = os.path.join(PBLOOM_DIR, "pbloom-markov-scenario-receipt-v1.edn")
COLLAB_EXHIBIT_DOC = os.path.join(PBLOOM_DIR, "COLLABORATION-BENEFIT-EXHIBIT.md")
COLLAB_EXHIBIT_SPEC = os.path.join(PBLOOM_DIR, "collaboration-benefit-cases-v1.edn")
COLLAB_EXHIBIT_RECEIPT = os.path.join(PBLOOM_DIR, "collaboration-benefit-cases-receipt-v1.edn")
COLLAB_NETWORK_OBSERVATION = os.path.join(PBLOOM_DIR, "collaboration-network-observation-v1.edn")
COLLAB_NETWORK_RECEIPT = os.path.join(PBLOOM_DIR, "collaboration-network-observation-receipt-v1.edn")
RIGHT_ACTION_RECEIPT = os.path.join(
    HOME, "code/futon3c/holes/excursions/right-action-combiners/receipt-v0.json")
CASCADE_PATTERN_DIR = os.path.join(HOME, "code/futon3/library/cascade-live")
CASCADE_CAMPUS_PATTERN = os.path.join(
    CASCADE_PATTERN_DIR, "generate-the-campus-with-a-small-cascade.flexiarg")
CASCADE_CAUSAL_PATTERN = os.path.join(
    CASCADE_PATTERN_DIR, "declare-the-causal-reading-separately.flexiarg")
CASCADE_COMPOSITION = os.path.join(CASCADE_PATTERN_DIR, "cascade-composition-v1.json")

CASCADE_FIT_ROWS = [
    ("ESTABLISH-THE-WHOLE", "Authoritative specification registry", "cascade-registry"),
    ("GIVE-THE-WHOLE-CONTINUITY", "Registry history and earlier states", "cascade-registry-history"),
    ("ESTABLISH-JURISDICTION", "Typed holder and specification transformations", "cascade-specification-transformations"),
    ("DIFFERENTIATE-HALLS-AND-ROOMS", "Benefits, capabilities and addressed rooms", "cascade-registry-benefits"),
    ("FIND-OUT-BEFORE-BUILDING", "What nobody can do yet", "gaps"),
    ("JOIN-WORK-TO-WHAT-IT-IS-FOR", "The benefit-aligned backlog", "backlog"),
    ("MAKE-CIRCULATION-VISIBLE", "Recorded work moving through Notice, Weigh, Choose and Act", "step-PERCEIVE"),
    ("REPAIR-THE-CAMPUS-CONTINUOUSLY", "Visible, counted gaps and changing priorities", "gap-index"),
]


def read_wm_authority():
    """The latest typed holder transition for the War Machine.

    This is currentness evidence, distinct from the older Lean-join inventory below.  A malformed
    line is counted and makes the projection unreadable rather than being silently skipped.
    """
    rows, bad = [], 0
    try:
        for line in open(AUTHORITY_LEDGER, encoding="utf-8"):
            try:
                row = json.loads(line)
            except ValueError:
                bad += 1
                continue
            if row.get("kind") == "holder-transition" and row.get("subject_id") == "hall/war-machine":
                rows.append(row)
    except OSError:
        return {"status": "unreadable", "gaps": ["authority ledger could not be read"]}
    if bad:
        return {"status": "unreadable", "gaps": ["%d malformed authority-ledger rows" % bad]}
    if not rows:
        return {"status": "unbound", "gaps": ["no War Machine holder transition"]}
    row = rows[-1]
    failures = [c for c in row.get("checker_results") or [] if c.get("status") != "pass"]
    receipt = os.path.expanduser(str(row.get("path") or ""))
    digest_ok = False
    try:
        digest_ok = _sha(receipt) == row.get("content_digest")
    except OSError:
        pass
    receipt_text = ""
    try:
        with open(receipt, encoding="utf-8") as f:
            receipt_text = f.read()
    except OSError:
        pass
    hazel_revision = None
    hazel_match = re.search(r":hazel\s+\{:revision\s+\"([^\"]+)\"", receipt_text)
    if hazel_match:
        hazel_revision = hazel_match.group(1)
    authority_rooms = []
    for path, digest in re.findall(
            r'\{:path\s+\"([^\"]*wm-[^\"]+\.hz)\"\s+:sha256\s+\"([0-9a-f]{64})\"', receipt_text):
        authority_rooms.append({"path": path, "sha256": digest})
    return {
        "status": row.get("standing") or "unknown",
        "subject_id": row.get("subject_id"),
        "holder_id": row.get("holder_id"),
        "revision": row.get("revision"),
        "event_id": row.get("event_id"),
        "observation_id": row.get("observation_id"),
        "observed_at": row.get("observed_at"),
        "receipt_path": receipt,
        "receipt_sha256": row.get("content_digest"),
        "receipt_digest_ok": digest_ok,
        "hazel_revision": hazel_revision,
        "authority_rooms": authority_rooms,
        "checks": row.get("checker_results") or [],
        "residual_ids": sorted({r for c in failures for r in c.get("residual_ids") or []}),
        "gaps": ([] if digest_ok else ["the holder receipt is missing or its digest differs"]),
    }


def read_cascade_registry():
    """Read the complete append-only registry used by the FUTON landing projection."""
    rows, bad = [], 0
    try:
        with open(AUTHORITY_LEDGER, encoding="utf-8") as f:
            for line in f:
                try:
                    rows.append(json.loads(line))
                except ValueError:
                    bad += 1
    except OSError:
        return {"status": "unreadable", "rows": [], "bad": 0, "nodes": {}, "standings": {}, "relations": []}
    nodes = {r["node_id"]: r for r in rows if r.get("kind") == "node-registered" and r.get("node_id")}
    standings = {}
    for row in rows:
        if row.get("kind") == "standing-recorded" and row.get("node_id"):
            standings[row["node_id"]] = row
    relations = [r for r in rows if r.get("kind") == "relation-recorded"]
    transitions = [r for r in rows if r.get("kind") == "holder-transition"]
    addresses = {r["node_id"]: r for r in rows
                 if r.get("kind") == "spatial-address-assigned" and r.get("node_id")}
    evolution = {"supersedes", "refactors-to", "merges-into", "archives", "abandons"}
    transformations = [r for r in relations if r.get("relation_type") in evolution]
    transformations.extend(transitions)
    return {"status": "ok" if not bad else "malformed", "rows": rows, "bad": bad,
            "nodes": nodes, "standings": standings, "relations": relations,
            "addresses": addresses, "transitions": transitions, "transformations": transformations}


def read_cascade_working_model():
    try:
        with open(WORKING_MODEL, encoding="utf-8") as f:
            return json.load(f)
    except (OSError, ValueError):
        return None


def transformation_claims(row):
    """Return recorded preservation/change/invalidation claims without inventing any."""
    if row.get("kind") != "holder-transition":
        return (row.get("preserved_claims") or [], row.get("changed_claims") or [],
                row.get("invalidated_claims") or [])
    checks = row.get("checker_results") or []
    preserved = ["checker remains passing: %s" % c.get("checker_id")
                 for c in checks if c.get("status") == "pass"]
    changed = ["holder revision: %s → %s" % (
        row.get("predecessor_revision", "unknown"), row.get("revision", "unknown"))]
    invalidated = [residual for c in checks if c.get("status") != "pass"
                   for residual in c.get("residual_ids") or []]
    return preserved, changed, invalidated


def spatial_address_alias(address):
    """The compact fragment form printed spatial addresses use in URLs."""
    return re.sub(r"\s+", "", str(address or "")) or None


def build_registry_landing(cards, add, index):
    """Make the authoritative registry visible from the exact #futon landing card."""
    registry = read_cascade_registry()
    model = read_cascade_working_model()
    entry = cards[ENTRY]
    nodes, standings = registry["nodes"], registry["standings"]
    addresses = registry.get("addresses") or {}
    halls = [n for n in nodes.values() if n.get("node_kind") == "hall"]
    rooms = [n for n in nodes.values() if n.get("node_kind") == "room"]
    dirty = sum(1 for s in standings.values() if s.get("hygiene") == "dirty")
    open_work = sum(1 for s in standings.values() if s.get("work") == "open")
    label = "%d events · %d halls · %d rooms" % (len(registry["rows"]), len(halls), len(rooms))
    card = add(Card("cascade-registry", "group", "Authoritative specification registry", ENTRY,
                    "registry", "The current halls and rooms recorded by Cascade Live's append-only registry. "
                    "A registered room is not thereby complete or clean.",
                    G.State(label if registry["status"] == "ok" else G.NOT_MEASURED,
                            AUTHORITY_LEDGER if registry["status"] == "ok" else None)))
    entry.contains.insert(0, card.id)
    entry.sections.insert(0, ("Authoritative Cascade Live registry", [
        (label + "; %d open; %d dirty" % (open_work, dirty), card.id),
        ("Every status below comes from the append-only registry; missing standing remains missing.", None)]))
    card.ins = [("registry-ledger-v1.jsonl", None)]
    card.outs = [("the registered halls and rooms below", None)]
    card.sections.append(("Versioned holder observations", [
        ("%s: %s at %s%s" % (
            row.get("revision", "revision missing"), row.get("standing", "standing missing"),
            row.get("observed_at", "time missing"),
            "; supersedes %s" % row["predecessor_revision"]
            if row.get("predecessor_revision") else ""), None)
        for row in registry.get("transitions") or []
    ] or [("No holder transition has been recorded.", None)]))
    EXTRA_SOURCES.append(("registry-ledger-v1.jsonl", AUTHORITY_LEDGER, "append-only authority registry",
                          "the current Cascade Live halls, rooms, relations and recorded standings"))
    EXTRA_SOURCES.append(("instantiate-working-model-v1.json", WORKING_MODEL, "verified working model",
                          "the proposal refusal, dispatch examples, and bounded counterfactual"))
    if registry["status"] != "ok":
        words = "the authoritative registry is unreadable or has %d malformed rows" % registry["bad"]
        card.notes.append(Gap(words))
        index["named"].append((card.id, words, AUTHORITY_LEDGER.replace(HOME, "~")))
        return
    ids = {node_id: "registry-" + re.sub(r"[^a-z0-9]+", "-", node_id.lower()).strip("-")
           for node_id in nodes}
    mission_capability = {}
    for relation in registry["relations"]:
        if relation.get("relation_type") != "offers-mission":
            continue
        for source in relation.get("sources") or []:
            for target in relation.get("targets") or []:
                if target in mission_capability and mission_capability[target] != source:
                    raise SystemExit("registry mission %s is offered by more than one capability room" % target)
                mission_capability[target] = source

    benefits_group = add(Card("cascade-registry-benefits", "group", "Benefits (B)", card.id,
                              "benefit rooms", "Benefit rooms from the live capability store. Each points to "
                              "the recorded K rooms that enlarge it.",
                              G.State("%d recorded benefits" % sum(k.startswith("B") for k in CASCADE_CAPS),
                                      os.path.join(G.GRAMMAR, "relation.json"))))
    capabilities_group = add(Card("cascade-registry-capabilities", "group", "Capabilities (K)", card.id,
                                  "capability rooms", "Capability rooms from the registry. Each contains the "
                                  "missions it is recorded as offering.",
                                  G.State("%d registered capability rooms" % sum(
                                      n.startswith("room/capability-k") for n in nodes), AUTHORITY_LEDGER)))
    card.contains.extend([benefits_group.id, capabilities_group.id])
    benefits_group.ins = [("recorded B capabilities in the live store", None)]
    benefits_group.outs = [("the benefit rooms below", None)]
    capabilities_group.ins = [("registered K rooms and offers-mission relations", None)]
    capabilities_group.outs = [("the capability rooms below", None)]

    def registry_node_order(item):
        node_id = item[0]
        return (0 if node_id.startswith("room/capability-k") else
                2 if node_id.startswith("mission/") else 1, node_id)

    for node_id, node in sorted(nodes.items(), key=registry_node_order):
        cid = ids[node_id]
        standing = standings.get(node_id)
        state = ("%s · %s · %s" % (standing.get("work"), standing.get("hygiene"), standing.get("forward"))
                 if standing else "registered; standing not recorded")
        address = addresses.get(node_id, {}).get("address")
        title = ((address + " · ") if address else "") + str(node.get("title") or node_id)
        parent = (capabilities_group.id if node_id.startswith("room/capability-k") else
                  (ids.get(mission_capability.get(node_id)) or card.id)
                  if node_id.startswith("mission/") else card.id)
        node_card = add(Card(cid, "thing", title, parent,
                             str(node.get("node_kind") or "node"), str(node.get("retention_basis") or ""),
                             G.State(state, AUTHORITY_LEDGER)))
        cards[parent].contains.append(cid)
        if address:
            node_card.aliases.append(spatial_address_alias(address))
        node_card.ins = [("registered as %s" % node_id, None)]
        if node.get("node_kind") == "room" and not address:
            node_card.notes.append(Gap("the room has no immutable spatial address assignment"))
        node_card.outs = []
        if standing:
            node_card.sections.append(("Recorded standing", [
                ("work %s; hygiene %s; forward %s; observed %s" % (
                    standing.get("work"), standing.get("hygiene"), standing.get("forward"),
                    standing.get("observed_at")), None)]))
            nonclear = []
            if standing.get("work") != "done":
                nonclear.append("work is %s" % standing.get("work", "unknown"))
            if standing.get("hygiene") != "clean":
                nonclear.append("hygiene is %s" % standing.get("hygiene", "unknown"))
            if standing.get("forward") not in ("current", "complete"):
                nonclear.append("forward standing is %s" % standing.get("forward", "unknown"))
            if nonclear:
                words = "recorded registry standing is not clear: " + "; ".join(nonclear)
                node_card.notes.append(Gap(words))
                index["named"].append((node_card.id, words, "a later versioned standing event"))
        else:
            words = "the registered node has no standing observation"
            node_card.notes.append(Gap(words))
            index["named"].append((node_card.id, words, "a versioned standing event"))

    k_room_for = {node_id.rsplit("-", 1)[-1].upper(): ids[node_id]
                  for node_id in nodes if node_id.startswith("room/capability-k")}
    benefit_to_k = collections.defaultdict(list)
    for relation in CASCADE_LINKS.get("enlarges") or []:
        source, target = str(relation.get("from", "")), str(relation.get("to", ""))
        if source in k_room_for and target.startswith("B"):
            benefit_to_k[target].append(source)
    for benefit_id in sorted(k for k in CASCADE_CAPS if k.startswith("B")):
        row = CASCADE_CAPS[benefit_id]
        portal_id = "registry-benefit-" + benefit_id.lower()
        portal = add(Card(portal_id, "thing", "%s · %s" % (
            benefit_id, str(row.get("card-title") or row.get("title") or benefit_id)), benefits_group.id,
            "benefit room", "A directory view of the recorded capabilities that enlarge this benefit.",
            G.State("recorded benefit", os.path.join(G.GRAMMAR, "relation.json"))))
        benefits_group.contains.append(portal.id)
        canonical = "ben-" + benefit_id
        portal.ins = [("full benefit account", canonical if canonical in cards else benefits_group.id)]
        portal.outs = [("enlarged by %s" % k, k_room_for[k]) for k in sorted(set(benefit_to_k[benefit_id]))]
        if not portal.outs:
            portal.outs = [("no enlarging K capability is recorded", benefits_group.id)]
    for relation in registry["relations"]:
        for source in relation.get("sources") or []:
            if source not in ids:
                continue
            for target in relation.get("targets") or []:
                if target in ids:
                    cards[ids[source]].outs.append(("%s: %s" % (
                        relation.get("relation_type", "relates to"), cards[ids[target]].title), ids[target]))
                    cards[ids[target]].ins.append(("%s from %s" % (
                        relation.get("relation_type", "related"), cards[ids[source]].title), ids[source]))
    for node_id, cid in ids.items():
        if not cards[cid].outs:
            cards[cid].outs = [("no outgoing registry relation recorded", card.id)]

    # Evolution is navigated by semantic transformation, separately from transaction order.
    transforms = add(Card("cascade-specification-transformations", "group",
                          "How specifications transform", card.id, "transformations",
                          "Typed predecessor/successor changes. Missing preservation, change, or "
                          "invalidation evidence stays visible as unrecorded.",
                          G.State("%d typed transformations" % len(registry["transformations"]),
                                  AUTHORITY_LEDGER)))
    card.contains.insert(0, transforms.id)
    transforms.ins = [("typed evolution relations and holder transitions", card.id)]
    transforms.outs = [("the current registry projection", card.id)]
    for number, row in enumerate(registry["transformations"], 1):
        is_transition = row.get("kind") == "holder-transition"
        kind = "supersedes" if is_transition else row.get("relation_type", "unknown")
        sources = ([row.get("predecessor_node")] if is_transition else row.get("sources") or [])
        targets = ([row.get("successor_node")] if is_transition else row.get("targets") or [])
        identity = str(row.get("relation_id") or row.get("event_id") or "transformation-%d" % number)
        tid = "registry-transformation-" + re.sub(r"[^a-z0-9]+", "-", identity.lower()).strip("-")
        preserved, changed, invalidated = transformation_claims(row)
        title = "%s: %s → %s" % (kind, ", ".join(filter(None, sources)),
                                  ", ".join(filter(None, targets)))
        tcard = add(Card(tid, "thing", title, transforms.id, kind,
                         str(row.get("rationale") or "No rationale recorded."),
                         G.State(str(row.get("standing") or "typed"), AUTHORITY_LEDGER)))
        transforms.contains.append(tid)
        tcard.ins = [("predecessor: %s" % (", ".join(filter(None, sources)) or "not recorded"),
                     ids.get(sources[0]) if len(sources) == 1 and sources[0] in ids else transforms.id)]
        tcard.outs = [("successor: %s" % (", ".join(filter(None, targets)) or "not recorded"),
                      ids.get(targets[0]) if len(targets) == 1 and targets[0] in ids else card.id)]
        tcard.sections.append(("Transformation identity", [
            ("relation %s; kind %s" % (identity, kind), None),
            ("evidence boundary %s" % (row.get("observed_at") or row.get("event_id") or "not recorded"), None)]))
        tcard.sections.append(("Preserved claims", [(claim, None) for claim in preserved]
                               or [("No preserved claims are recorded.", None)]))
        tcard.sections.append(("Changed claims", [(claim, None) for claim in changed]
                               or [("No changed claims are recorded.", None)]))
        tcard.sections.append(("Invalidated claims", [(claim, None) for claim in invalidated]
                               or [("No invalidated claims are recorded.", None)]))
        if is_transition:
            tcard.sections.append(("Revision boundary", [
                ("%s → %s" % (row.get("predecessor_revision"), row.get("revision")), None)]))

    # Browse the append-only transaction history as reproducible evidence cuts.
    history = add(Card("cascade-registry-history", "group", "Registry history and earlier states",
                       card.id, "history", "One card per immutable ledger event, in transaction order. "
                       "Each card shows the registry summary immediately after that event.",
                       G.State("%d immutable events" % len(registry["rows"]), AUTHORITY_LEDGER)))
    card.contains.insert(0, history.id)
    history.ins = [("the append-only ledger in file order", None)]
    history.outs = [("the current registry projection", card.id)]
    seen_nodes, seen_standings, event_cards = {}, {}, []
    for number, row in enumerate(registry["rows"], 1):
        if row.get("kind") == "node-registered" and row.get("node_id"):
            seen_nodes[row["node_id"]] = row
        if row.get("kind") == "standing-recorded" and row.get("node_id"):
            seen_standings[row["node_id"]] = row
        event_id = str(row.get("event_id") or "event-%d" % number)
        cid = "registry-history-" + re.sub(r"[^a-z0-9]+", "-", event_id.lower()).strip("-")
        title = "%02d · %s" % (number, event_id)
        event = add(Card(cid, "thing", title, history.id, str(row.get("kind") or "event"),
                         "Immutable registry event; this is evidence at a cut, not the current state.",
                         G.State(str(row.get("standing") or row.get("kind") or "event"), AUTHORITY_LEDGER)))
        history.contains.append(cid)
        event_cards.append(cid)
        halls_at = sum(n.get("node_kind") == "hall" for n in seen_nodes.values())
        rooms_at = sum(n.get("node_kind") == "room" for n in seen_nodes.values())
        open_at = sum(s.get("work") == "open" for s in seen_standings.values())
        dirty_at = sum(s.get("hygiene") == "dirty" for s in seen_standings.values())
        event.sections.append(("Evidence cut after this event", [
            ("%d events · %d halls · %d rooms · %d open · %d dirty" % (
                number, halls_at, rooms_at, open_at, dirty_at), None),
            ("kind %s" % row.get("kind", "missing"), None)]))
        if row.get("node_id") and row.get("node_id") in seen_standings:
            s = seen_standings[row["node_id"]]
            event.sections.append(("Node standing at this cut", [
                ("%s: work %s; hygiene %s; forward %s" % (
                    row["node_id"], s.get("work"), s.get("hygiene"), s.get("forward")), None)]))
        if row.get("predecessor_revision"):
            event.sections.append(("Version transition", [
                ("%s → %s; standing %s" % (
                    row.get("predecessor_revision"), row.get("revision"), row.get("standing")), None)]))
        event.folds.append(("Exact ledger event", json.dumps(row, sort_keys=True, indent=2)))
    for offset, cid in enumerate(event_cards):
        cards[cid].ins = [("previous event", event_cards[offset - 1] if offset else history.id)]
        cards[cid].outs = [("next event", event_cards[offset + 1] if offset + 1 < len(event_cards) else card.id)]

    walkthrough = add(Card("cascade-working-model-walkthrough", "group", "Working-model walkthrough",
                           card.id, "demo", "The bounded proposal, admission, and counterfactual cases "
                           "used by the public demonstration.",
                           G.State("available" if model else G.NOT_MEASURED,
                                   WORKING_MODEL if model else None)))
    card.contains.insert(0, walkthrough.id)
    walkthrough.ins = [("verified working-model fixture", card.id)]
    walkthrough.outs = [("the authoritative registry", card.id)]
    if not model:
        words = "the verified working-model fixture is unreadable"
        walkthrough.notes.append(Gap(words))
        index["named"].append((walkthrough.id, words, WORKING_MODEL.replace(HOME, "~")))
    else:
        proposal = model.get("room_proposal") or {}
        benefit = next((f for f in model.get("admission_fixtures") or []
                        if f.get("id") == "admission/unassessed-benefit"), {})
        proposal_card = add(Card("cascade-demo-proposal", "thing", "Propose a room without completing it",
                                 walkthrough.id, "proposal", str(proposal.get("purpose") or ""),
                                 G.State(str(proposal.get("derived_state") or "unknown"), WORKING_MODEL)))
        walkthrough.contains.append(proposal_card.id)
        proposal_card.ins = [("proposal %s" % proposal.get("id", "not recorded"), walkthrough.id)]
        proposal_card.outs = [("admission decision", "cascade-demo-admission")]
        proposal_card.sections.append(("Completion boundary", [
            ("requested %s; derived %s" % (proposal.get("requested_state"), proposal.get("derived_state")), None),
            ("refusal %s" % proposal.get("refusal", "not recorded"), None)]))
        admission = add(Card("cascade-demo-admission", "thing", "Unassessed benefit is refused",
                             walkthrough.id, "admission", "A current specification does not supply a "
                             "beneficiary or causal mechanism.",
                             G.State(str(benefit.get("decision") or "unknown"), WORKING_MODEL)))
        walkthrough.contains.append(admission.id)
        admission.ins = [("proposal admission", proposal_card.id)]
        admission.outs = [("bounded counterfactual", "cascade-demo-counterfactual")]
        admission.sections.append(("Reasons", [(str(reason), None) for reason in benefit.get("reasons") or []]
                                   or [("No reasons recorded.", None)]))
        channel = model.get("operator_turn_channel") or {}
        counterfactual = add(Card("cascade-demo-counterfactual", "thing",
                                  "Operator-turn counterfactual", walkthrough.id, "counterfactual",
                                  str(channel.get("scope") or ""), G.State("bounded", WORKING_MODEL)))
        walkthrough.contains.append(counterfactual.id)
        counterfactual.ins = [("with operator-turn observation: %s" % channel.get("with_channel", "unknown"),
                               admission.id)]
        counterfactual.outs = [("without observation: %s" % channel.get("without_channel", "unknown"), card.id)]


def _hazel_bool_value(name, declarations, seen=None):
    """Evaluate the small boolean expression language used by WM room results."""
    seen = set() if seen is None else seen
    if name in seen or name not in declarations:
        return None
    seen = seen | {name}
    source = re.sub(r"\btrue\b", "True", declarations[name])
    source = re.sub(r"\bfalse\b", "False", source)
    source = source.replace("&&", " and ").replace("||", " or ")
    source = re.sub(r"\s+", " ", source).strip()
    try:
        tree = ast.parse(source, mode="eval")
    except SyntaxError:
        return None

    def value(node):
        if isinstance(node, ast.Constant) and isinstance(node.value, (bool, int, str)):
            return node.value
        if isinstance(node, ast.Name):
            if node.id == "True": return True
            if node.id == "False": return False
            return _hazel_bool_value(node.id, declarations, seen)
        if isinstance(node, ast.BoolOp):
            vals = [value(x) for x in node.values]
            if any(x is None for x in vals): return None
            return all(vals) if isinstance(node.op, ast.And) else any(vals)
        if isinstance(node, ast.UnaryOp) and isinstance(node.op, ast.Not):
            operand = value(node.operand)
            return None if operand is None else not operand
        if isinstance(node, ast.Compare) and len(node.ops) == len(node.comparators) == 1:
            left, right = value(node.left), value(node.comparators[0])
            if left is None or right is None: return None
            op = node.ops[0]
            if isinstance(op, ast.Eq): return left == right
            if isinstance(op, ast.NotEq): return left != right
            if isinstance(op, ast.Gt): return left > right
            if isinstance(op, ast.GtE): return left >= right
            if isinstance(op, ast.Lt): return left < right
            if isinstance(op, ast.LtE): return left <= right
        if isinstance(node, ast.BinOp):
            left, right = value(node.left), value(node.right)
            if left is None or right is None: return None
            if isinstance(node.op, ast.Add): return left + right
            if isinstance(node.op, ast.Sub): return left - right
        return None

    return value(tree.body)


def hazel_completion_results(content):
    """Return named room completion results, not every literal boolean input."""
    declarations = dict(re.findall(r"\blet\s+([A-Za-z0-9_]+)\s*=\s*(.*?)\s+in\b", content, re.S))
    final = re.search(r"\bin\s*\(([^()]*)\)\s*$", content, re.S)
    final_names = re.findall(r"\b[A-Za-z][A-Za-z0-9_]*\b", final.group(1)) if final else []
    negative_controls = ("false_", "wrong_", "missing_", "double_", "hidden_", "unguarded_",
                         "oracle_absence_")
    exact = {"row_complete", "greenlight", "certificate", "conforming_certificate",
             "all_falsifiers_caught", "wiring_preserved", "implementation_aligned"}
    suffixes = ("_complete", "_greenlight", "_contract_passes", "_specified", "_aligned")
    candidates = [name for name in final_names
                  if not name.startswith(negative_controls)
                  and (name in exact or name.endswith(suffixes))]
    results = [(name, _hazel_bool_value(name, declarations)) for name in candidates]
    return [(name, value if isinstance(value, bool) else None) for name, value in results]


def read_wm_hazel_workspace():
    """Inventory the tracked WM Hazel rooms without treating the worktree as authority.

    The WM rooms live in futon2 holes/types/wm (Joe, 2026-12-22); ~/hazel is the
    engine only. The projection names the repo so the verifier reads the same one."""
    import subprocess
    root = os.path.join(HOME, "code", "futon2")
    rooms_dir = "holes/types/wm"
    try:
        revision = subprocess.run(
            ["git", "-C", root, "rev-parse", "HEAD"], capture_output=True, text=True,
            check=True, timeout=10).stdout.strip()
        branch = subprocess.run(
            ["git", "-C", root, "branch", "--show-current"], capture_output=True, text=True,
            check=True, timeout=10).stdout.strip()
        tracked = subprocess.run(
            ["git", "-C", root, "ls-tree", "-r", "--name-only", revision, "--", rooms_dir], capture_output=True,
            text=True, check=True, timeout=10).stdout.splitlines()
    except (OSError, subprocess.SubprocessError):
        return {"status": "unreadable", "repo": root, "revision": None, "branch": None, "rooms": []}
    rooms = []
    for rel in (p for p in tracked if re.match(r"holes/types/wm/wm-.*\.hz$", p)):
        path = os.path.realpath(os.path.join(root, rel))
        if not path.startswith(os.path.realpath(root) + os.sep):
            continue
        try:
            content = subprocess.run(
                ["git", "-C", root, "show", "%s:%s" % (revision, rel)], capture_output=True,
                text=True, check=True, timeout=10).stdout
            rooms.append({"path": rel,
                          "sha256": __import__("hashlib").sha256(content.encode("utf-8")).hexdigest(),
                          "content": content})
        except (OSError, subprocess.SubprocessError):
            return {"status": "unreadable", "repo": root, "revision": revision, "branch": branch, "rooms": rooms}
    return {"status": "tracked-candidate", "repo": root, "revision": revision, "branch": branch, "rooms": rooms}


def write_authority_projection(authority, workspace):
    """Publish the exact small currentness projection linked by the page."""
    tmp = AUTHORITY_OUT + ".tmp"
    os.makedirs(os.path.dirname(AUTHORITY_OUT), exist_ok=True)
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump({"schema": "futon.cascade-live/public-authority-projection-v1",
                   "source_ledger": AUTHORITY_LEDGER.replace(HOME, "~"),
                   "war_machine": authority,
                   "current_hazel_workspace": workspace}, f, ensure_ascii=False, indent=2)
        f.write("\n")
    os.replace(tmp, AUTHORITY_OUT)


def build_pbloom(cards, add, index):
    """Expose the checked day-zero causal estimand without upgrading it to a measured benefit."""
    try:
        with open(PBLOOM_SPEC, encoding="utf-8") as f:
            spec = json.load(f)
        with open(PBLOOM_CONTRACT, encoding="utf-8") as f:
            contract = f.read()
        with open(PBLOOM_RECEIPT, encoding="utf-8") as f:
            receipt = f.read()
        estimand = spec["meta"]["pbloom_estimand"]
        case = spec["meta"]["day0_case"]
        readable = True
    except (OSError, ValueError, KeyError, TypeError):
        estimand, case, contract, receipt, readable = {}, {}, "", "", False
    card = add(Card(
        "pbloom-collaboration", "benefit", "p(bloom): collaboration contribution", "step-EVALUATE",
        "p-bloom", "A checked causal contrast for asking whether collaboration produces a lasting "
        "capability in a named population. Structural identification is not a probability estimate.",
        G.State("identified; not estimated" if readable else G.NOT_MEASURED,
                PBLOOM_RECEIPT if readable else None)))
    cards["step-EVALUATE"].contains.append(card.id)
    card.ins = [("DiagramProver causal specification and pinned checker receipt", None)]
    card.outs = [("a bounded benefit component, once beneficiary and counterfactual observations exist",
                  "step-EVALUATE")]
    if not readable:
        words = "the p(bloom) causal bundle could not be read"
        card.notes.append(Gap(words))
        index["named"].append((card.id, words, PBLOOM_SPEC.replace(HOME, "~")))
        return
    card.sections.append(("Estimand", [
        (str(estimand.get("contrast")), None),
        (str(estimand.get("meaning")), None),
        ("identification: backdoor adjustment on C0 (selection and project context)", None)]))
    card.sections.append(("Day-zero evidence boundary", [
        ("known: " + str(case.get("known")), None),
        ("unknown: " + str(case.get("unknown")), None)]))
    card.notes.append(Gap("no numerical p(bloom) contribution: beneficiary persistence, harm, and counterfactual observations are absent"))
    index["named"].append((card.id, "p(bloom) estimand identified but not numerically estimable",
                           "named reader, persistence, harm and counterfactual observations"))
    card.folds.append(("The checked collaboration contract", contract))
    card.folds.append(("The pinned DiagramProver receipt", receipt))
    for label, path, authority, says in (
            ("p(bloom) collaboration contract", PBLOOM_CONTRACT, "checked causal contract",
             "the interpretation and evidence boundary of the contribution"),
            ("p(bloom) causal specification", PBLOOM_SPEC, "DiagramProver input",
             "the variables, arrows, intervention, sensors and missing observations"),
            ("p(bloom) DiagramProver receipt", PBLOOM_RECEIPT, "pinned checker result",
             "canonicality, identification, Lean bindings and refusal to estimate")):
        EXTRA_SOURCES.append((label, path, authority, says))

    # Real collaboration traces: evidence-completeness display, not a benefit score.
    try:
        with open(COLLAB_EXHIBIT_DOC, encoding="utf-8") as f:
            exhibit_doc = f.read()
        with open(COLLAB_EXHIBIT_SPEC, encoding="utf-8") as f:
            exhibit_spec = f.read()
        with open(COLLAB_EXHIBIT_RECEIPT, encoding="utf-8") as f:
            exhibit_receipt = f.read()
        receipt_data = edn_read(exhibit_receipt)
        results = (receipt_data or {}).get("results") or {}
        checks = (receipt_data or {}).get("checks") or {}
        dallas = results.get("rob-dallas") or {}
        santa = results.get("murch-santa-fe") or {}
        expected_counts = {
            ("rob-dallas", "joe"): {"strong": 3, "bounded": 4, "not-public-evidence": 1, "total": 8},
            ("rob-dallas", "rob"): {"strong": 3, "bounded": 4, "not-public-evidence": 1, "total": 8},
            ("murch-santa-fe", "joe"): {"strong": 3, "bounded": 3, "not-public-evidence": 2, "total": 8},
            ("murch-santa-fe", "murch"): {"strong": 0, "bounded": 2, "not-public-evidence": 6, "total": 8},
        }
        actual_counts = {
            (case, party): (((results.get(case) or {}).get("parties") or {}).get(party) or {}).get("evidence-counts")
            for case, party in expected_counts}
        required_source = "Rob confirmed this in a live call with Joe on 2026-12-16"
        if (not receipt_data or actual_counts != expected_counts or
                dallas.get("mutual-benefit-certified?") is not False or
                santa.get("mutual-benefit-certified?") is not False or
                not checks.get("rob-live-transcription-confirmation-preserved") or
                not checks.get("rob-confirmation-reversion-and-generalisation-plants-rejected") or
                required_source not in exhibit_spec or
                "exact wording is not in the current record" not in exhibit_receipt):
            raise ValueError("collaboration receipt lacks required boundary")
        exhibit_readable = True
    except (OSError, ValueError):
        exhibit_doc, exhibit_spec, exhibit_receipt, exhibit_readable = "", "", "", False
    exhibit = add(Card(
        "pbloom-collaboration-exhibit", "benefit", "Collaboration benefit evidence: Dallas and Santa Fe",
        card.id, "collaboration-evidence", "Two causal paths and their certificate obligations. "
        "Counts describe evidence completeness, never benefit magnitude or probability.",
        G.State("both mutual certificates incomplete" if exhibit_readable else G.NOT_MEASURED,
                COLLAB_EXHIBIT_RECEIPT if exhibit_readable else None)))
    card.contains.append(exhibit.id)
    exhibit.ins = [("checked Rob/Murch collaboration evidence cases", None)]
    exhibit.outs = [("the empirical p(bloom) estimand", card.id)]
    exhibit.sections.append(("Open the demo", [
        ("Standalone capacity-herd page (complete without JavaScript)",
         "https://zone.hyperreal.enterprises/wip/capacity-herd.html")]))
    if not exhibit_readable:
        words = "the collaboration-benefit exhibit receipt could not be read"
        exhibit.notes.append(Gap(words))
        index["named"].append((exhibit.id, words, COLLAB_EXHIBIT_RECEIPT.replace(HOME, "~")))
        return
    exhibit.sections.append(("Dallas causal path", [
        (Pre("Rob's Lean-to-Python problem\n  → Dallas collaboration\n  → Joe understands the mfuton IR\n"
             "  → IR interpreter / EmitPython path\n  → later PaperPrinter possibility"), None),
        ("Confirmed by Rob in a live call with Joe on 2026-12-16. Blocked: no harm review is recorded.", None)]))
    exhibit.sections.append(("Santa Fe causal path", [
        (Pre("Murch's Triangle Cubed practice\n  → Santa Fe collaboration\n  → needs plus feasibility / viability / desirability\n"
             "  → TC causal and compositional prototypes\n  → candidate later-work improvements"), None),
        ("Blocked: Murch-side wording is approximate and consent-gated; persistence and harm review are missing.", None)]))
    exhibit.sections.append(("Proposal-enabling action benefit", [
        ("Standing: participant-confirmed-causal-account.", None),
        ("Formal fit: action-enabling-benefit-not-yet-capability-gain.", None),
        ("Outcome: Joe proceeded with the Mozilla Incubator proposal.", None),
        ("Counterfactual: Joe states that he would not have put in the proposal otherwise.", None),
        ("Trigger: Murch reportedly said “let's go for it!”", None),
        ("Attribution boundary: Joe can state the effect on himself; Murch's exact wording remains Joe's report until Murch confirms it.", None),
        ("This action benefit does not alter the 6 / 8 Santa Fe Joe capability-certificate evidence count and is not a strict capability gain.", None)]))
    exhibit.sections.append(("Dallas reciprocal capacity cascade — 4 realised/reported, 1 prospective", [
        (Pre("Rob's transcription problem\n"
             "  ── [reported] Dallas collaboration\n"
             "  ── [participant-confirmed] Joe's IR capacity\n"
             "  ── [repository-receipt] mfuton IR contribution\n"
             "  ── [repository-receipt] PaperPrinter enablement\n"
             "  ┈┈ [prospective — not accomplished] readable AI-produced proofs"), None)]))
    exhibit.sections.append(("Santa Fe reciprocal capacity cascade — 6 realised/reported, 2 prospective", [
        (Pre("Murch encouragement\n"
             "  ── [participant-confirmed] quick proposal turnaround\n"
             "  ── [operator-report] working relationship before visit\n"
             "       └── [operator-observed] Santa Fe information exchange\n"
             "            ├┈┈ [prospective — not accomplished] later paid joint work\n"
             "            ├── [operator-report] Murch self-assessed ability +5 percent\n"
             "            ── [repository-receipt] FUTON / Triangle Cubed case\n"
             "            ── [repository-receipt] fellowship method example\n"
             "            ┈┈ [prospective — not accomplished] later community benefits"), None)]))
    exhibit.sections.append(("Eight-obligation evidence matrix", [
        (Pre("obligation              Dallas Joe  Dallas Rob  Santa Fe Joe  Santa Fe Murch\n"
             "beneficiary             backed      backed      backed        backed\n"
             "capability              backed      backed      backed        approximate\n"
             "before                  backed      backed      missing       approximate\n"
             "after                   backed      backed      backed        approximate\n"
             "participant confirmation backed      backed      backed        consent-gated\n"
             "episode attribution     backed      backed      backed        backed\n"
             "persistence             backed      backed      backed        missing\n"
             "harm check              missing     missing     missing       missing\n"
             "BACKED / 8              7 / 8       7 / 8       6 / 8         2 / 8\n"
             "GATED / 8               1 / 8       1 / 8       2 / 8         6 / 8"), None)]))
    exhibit.sections.append(("Certificate standing", [
        ("Dallas mutual-benefit-certified? false", None),
        ("Santa Fe mutual-benefit-certified? false", None)]))
    exhibit.notes.append("The recalled numeric coding comparison is not quoted as Murch's words.")
    exhibit.notes.append("Evidence counts measure completeness only—not magnitude, probability, or a score for either person.")
    exhibit.notes.append("Solid edges are realised/reported evidence relations; dotted edges are prospective possibilities, never accomplished benefits.")
    exhibit.notes.append("The paid-work possibility helped motivate the Santa Fe visit; actual paid joint work remains a separate later possibility, not an accomplished outcome.")
    # Interactive projection derived from the typed EDN edges above.  Labels are mechanical
    # renderings of ids; no second, unchecked story representation is maintained here.
    def cascade_edges(case_id, next_case=None):
        start = exhibit_spec.index(":" + case_id)
        end = exhibit_spec.index(":" + next_case, start) if next_case else len(exhibit_spec)
        block = exhibit_spec[start:end]
        cstart = block.index(":capacity-cascade")
        cend = block.index(":path", cstart) if ":path" in block[cstart:] else len(block)
        return re.findall(
            r"\{:from :([\w-]+) :to :([\w-]+)\s+:status :([\w-]+) :beneficiaries \[([^]]+)\]\}",
            block[cstart:cend])
    def label(ident):
        return ident.replace("-possible", " enablement").replace("-", " ")
    dallas_edges = cascade_edges("rob-dallas", "murch-santa-fe")
    santa_edges = cascade_edges("murch-santa-fe")
    if len(dallas_edges) != 5 or len(santa_edges) != 8:
        raise ValueError("checked capacity-cascade edge counts changed")
    exhibit.capacity_edges = {"dallas": dallas_edges, "santa": santa_edges}
    with open(COLLAB_NETWORK_OBSERVATION, encoding="utf-8") as f:
        network_observation = f.read()
    with open(COLLAB_NETWORK_RECEIPT, encoding="utf-8") as f:
        network_receipt = f.read()
    for token in (":temporal-order [:dallas :santa-fe]", ":present-at-both [:joe]",
                  ":participants [:joe :rob :murch]", ":consensus? false",
                  ":standing :operator-reported-not-independent-mutual-certification",
                  ":kind :operator-framing-not-empirical-conclusion",
                  ":rob-benefit :more-effective-python-refactoring-of-complex-proof",
                  ":to :murch-self-assessed-ability-plus-5-percent",
                  ":source :joe-live-transcription-report",
                  ":boundary :no-separate-written-confirmation-claimed",
                  ":sequence :first-networking-call-during-santa-fe-week",
                  ":standing :joe-reported-completed-call",
                  ":standing :joe-report-of-judy-interest",
                  ":standing :joe-report-of-existing-apollo-practice",
                  ":verification :not-independently-verified",
                  ":prospective-use :input-example-for-futon-team-up-demo",
                  ":no-judy-or-apollo-endorsement-claimed",
                  ":standing :murch-self-assessment-reported-by-joe",
                  ":effect :working-together-pushed-self-assessed-ability-up-by-5-percent",
                  ":paid-joint-work :prospective-not-accomplished",
                  ":not-independently-measured",
                  ":not-a-population-estimate",
                  ":not-a-mutual-benefit-certificate",
                  '"/home/joe/mozilla-fellowship-draft-v3.md"'):
        if token not in network_observation:
            raise ValueError("collaboration network observation lost boundary: " + token)
    if not all(token in network_receipt for token in (":temporal-order-preserved true",
                                                       ":consensus-not-claimed true",
                                                       ":mutual-benefit-not-promoted true",
                                                       ":orientation-not-empirical-conclusion true",
                                                       ":dallas-shared-ir-effect-preserved true",
                                                       ":rob-effect-remains-operator-reported true",
                                                       ":apollo-call-remains-joe-reported true",
                                                       ":judy-interest-remains-attributed true",
                                                       ":apollo-demo-branch-reflexive true",
                                                       ":apollo-adoption-and-results-remain-prospective true",
                                                       ":endorsement-adoption-and-fee-promotion-plants-rejected true",
                                                       ":paid-joint-work-remains-prospective true",
                                                       ":murch-five-percent-remains-self-assessment true",
                                                       ":paid-work-and-objective-measurement-promotion-plants-rejected true")):
        raise ValueError("collaboration network receipt stale")
    exhibit.network_observation = network_observation
    exhibit.network_receipt = network_receipt
    EXTRA_SOURCES.extend([
        ("collaboration network observation", COLLAB_NETWORK_OBSERVATION, "operator-reported network slice",
         "presence, temporal order, remote conversations and epistemic boundaries"),
        ("collaboration network observation receipt", COLLAB_NETWORK_RECEIPT, "network-boundary check",
         "temporal continuity without consensus or mutual-benefit promotion")])
    def edge_html(story, edges):
        rows = []
        for step, (src, dst, status, beneficiaries) in enumerate(edges, 1):
            prospective = status == "prospective"
            people = " ".join(x.lstrip(":").replace("-", " ") for x in beneficiaries.split())
            rows.append('<li class="herd-edge %s" data-story="%s" data-step="%d" data-status="%s" hidden>'
                        '<span class="edge-mark" aria-hidden="true">%s</span>'
                        '<span class="edge-text"><b>%s</b> → <b>%s</b>'
                        '<small>%s · lanes: %s%s</small></span></li>' % (
                            "prospective" if prospective else "realised", story, step, status,
                            "┈┈" if prospective else "━━", html.escape(label(src)), html.escape(label(dst)),
                            html.escape("prospective — not accomplished" if prospective else "realised/reported: " + status),
                            html.escape(people), " · downstream possibility" if prospective else ""))
        return "".join(rows)
    exhibit.extra_html = (
        '<div class="capacity-herd" id="capacity-herd" data-dallas-realised="4" data-dallas-prospective="1" '
        'data-santa-realised="6" data-santa-prospective="2">'
        '<h4>Interactive reciprocal-capacity herd</h4>'
        '<div class="herd-controls" role="group" aria-label="Capacity cascade story">'
        '<button type="button" data-herd-story="dallas">Dallas</button>'
        '<button type="button" data-herd-story="santa">Santa Fe</button>'
        '<button type="button" data-herd-story="both" aria-pressed="true">Both</button>'
        '<button type="button" id="herd-step">Next step</button><button type="button" id="herd-play">Play</button></div>'
        '<p id="herd-status" aria-live="polite"></p>'
        '<div class="herd-lanes" aria-label="Person and population lanes">'
        '<span>Joe</span><span>Rob</span><span>Murch</span><span>downstream communities / readers</span></div>'
        '<ol class="herd-story" aria-label="Dallas typed edges">%s</ol>'
        '<ol class="herd-story" aria-label="Santa Fe typed edges">%s</ol>'
        '<p class="herd-join" id="herd-join" hidden><b>Both-story join:</b> Rob/Joe technical machinery + '
        'Murch/Joe organisational case → present fellowship method/demo.</p>'
        '<p class="herd-summary"><b>Structural edge counts:</b> Dallas 4 realised/reported + 1 prospective; '
        'Santa Fe 6 realised/reported + 2 prospective. These are not benefit magnitude or probability.</p>'
        '<p class="noteline">Next question: later compare pairing policies over p(bloom) vectors subject to consent, fairness and harm constraints; this demo does not optimise matching or aggregate benefit.</p>'
        '</div>' % (edge_html("dallas", dallas_edges), edge_html("santa", santa_edges)))
    exhibit.folds.append(("Checked exhibit explanation", exhibit_doc))
    exhibit.folds.append(("Typed collaboration cases", exhibit_spec))
    exhibit.folds.append(("Pinned collaboration-case receipt", exhibit_receipt))
    for label, path, authority, says in (
            ("collaboration benefit exhibit", COLLAB_EXHIBIT_DOC, "evidence-display contract",
             "the causal paths, attribution limits and application interpretation"),
            ("collaboration benefit cases", COLLAB_EXHIBIT_SPEC, "typed case input",
             "the eight obligations and their evidence status for each party"),
            ("collaboration benefit receipt", COLLAB_EXHIBIT_RECEIPT, "pinned checker result",
             "evidence completeness, blockers and failed mutual certificates")):
        EXTRA_SOURCES.append((label, path, authority, says))

    # A separate layer: calculated consequences of illustrative kernels, never an empirical update.
    try:
        with open(PBLOOM_MARKOV_DOC, encoding="utf-8") as f:
            markov_doc = f.read()
        with open(PBLOOM_MARKOV_SPEC, encoding="utf-8") as f:
            markov_spec = f.read()
        with open(PBLOOM_MARKOV_RECEIPT, encoding="utf-8") as f:
            markov_receipt = f.read()
        scenario_rows = {}
        for scenario in ("conservative", "central", "optimistic"):
            result = re.search(
                r":%s\s+\{\s*:benefit\s+\{.*?:delta-p-bloom\s+([0-9.E-]+)\}\s*"
                r":harm\s+\{.*?:delta\s+([0-9.E-]+)\}\}" % scenario,
                markov_receipt, flags=re.S)
            if not result:
                raise ValueError("missing scenario result")
            scenario_rows[scenario] = (result.group(1), result.group(2))
        span = re.search(r":range\s+\{:delta-p-bloom\s+\[([0-9.E-]+)\s+([0-9.E-]+)\]", markov_receipt)
        if not span or ":standing :scenario-calculated-not-empirically-estimated" not in markov_receipt:
            raise ValueError("missing scenario standing or range")
        markov_readable = True
    except (OSError, ValueError):
        markov_doc, markov_spec, markov_receipt, scenario_rows, span, markov_readable = "", "", "", {}, None, False
    scenario_card = add(Card(
        "pbloom-markov-scenarios", "benefit", "p(bloom) finite-kernel scenarios", card.id,
        "p-bloom-scenarios", "Conditional calculations from three published illustrative assumption sets.",
        G.State("scenario-calculated; not empirically estimated" if markov_readable else G.NOT_MEASURED,
                PBLOOM_MARKOV_RECEIPT if markov_readable else None)))
    card.contains.append(scenario_card.id)
    scenario_card.ins = [("three finite stochastic-kernel assumption sets", None)]
    scenario_card.outs = [("the empirical estimand remains identified; not estimated", card.id)]
    if not markov_readable:
        words = "the finite-kernel scenario receipt could not be read"
        scenario_card.notes.append(Gap(words))
        index["named"].append((scenario_card.id, words, PBLOOM_MARKOV_RECEIPT.replace(HOME, "~")))
        return
    scenario_card.sections.append(("Benefit contrasts (illustrative)", [
        ("%s: %s" % (name, scenario_rows[name][0]), None)
        for name in ("conservative", "central", "optimistic")]))
    scenario_card.sections.append(("Benefit range", [
        ("%s to %s" % (span.group(1), span.group(2)), None)]))
    scenario_card.sections.append(("Harm contrasts (kept separate)", [
        ("%s: %s" % (name, scenario_rows[name][1]), None)
        for name in ("conservative", "central", "optimistic")]))
    scenario_card.notes.append("These are consequences of illustrative assumptions, neither observations nor forecasts.")
    scenario_card.folds.append(("Finite-kernel scenario explanation", markov_doc))
    scenario_card.folds.append(("Scenario assumptions", markov_spec))
    scenario_card.folds.append(("Pinned scenario receipt", markov_receipt))
    for label, path, authority, says in (
            ("p(bloom) Markov scenario explanation", PBLOOM_MARKOV_DOC, "scenario contract",
             "why the calculation is illustrative rather than empirical"),
            ("p(bloom) Markov scenario assumptions", PBLOOM_MARKOV_SPEC, "finite-kernel inputs",
             "the three explicit illustrative kernel sets"),
            ("p(bloom) Markov scenario receipt", PBLOOM_MARKOV_RECEIPT, "pinned calculation receipt",
             "the benefit range, separate harm contrasts and calculation standing")):
        EXTRA_SOURCES.append((label, path, authority, says))


def build_wm_limits(cards, add, index, wm, nodes):
    """A card for limits recorded on joins the Lean model makes: a join can read 'imported' and
    still not cover what the machine does. Each open limit is a thing to fill in, marked on the
    map like a join the model does not make (Joe, 2026-12-01: "add the red marks"). Read from
    WM_LIMITS; an entry with "closed-by" is listed and not marked."""
    try:
        data = json.load(open(WM_LIMITS, encoding="utf-8"))
        if not isinstance(data, dict) or not isinstance(data.get("limits"), list):
            raise ValueError("open-limits.json is not an object with a list of limits")
        limits = [l for l in data["limits"] if isinstance(l, dict) and l.get("id")]
        unread = len(data["limits"]) - len(limits)  # entries that are not an object with an id
        readable = True
    except (OSError, ValueError):
        limits, readable, unread = [], False, 0
    still = [l for l in limits if not l.get("closed-by")]
    card = add(Card("wm-limits", "wm", "Joins made, with a limit recorded", wm.id, "",
                    "The Lean model makes each of these joins, and records what the join does not yet cover. "
                    "An open one is a red square on the map and a gap below. The full account of each is in the file named under In.",
                    G.State("%d open of %d" % (len(still) + unread, len(limits) + unread), WM_LIMITS) if readable else G.State(G.NOT_MEASURED, None)))
    wm.contains.append(card.id)
    # Every recorded limit closed, and every entry readable: the green mark (none left of this kind).
    card.map_clear = bool(readable and limits and not still and not unread)
    EXTRA_SOURCES.append(("open-limits.json", WM_LIMITS, "a person's reading",
                          "the limits recorded on War Machine joins, each with where the Lean source or the registry records it"))
    card.ins = [("read from open-limits.json; each entry names the Lean file or registry row that records the limit", None)]
    if not readable:
        card.outs = [Gap("the list of limits could not be read")]
        index["lean"].append((card.id, "the list of limits on War Machine joins could not be read", WM_LIMITS.replace(HOME, "~")))
        return
    if not limits and not unread:
        card.outs = [("none recorded at this writing", None)]
    if unread:  # counted as open: an entry that cannot be read is not evidence that nothing is open
        card.outs.append(Gap("%d entr%s in the list could not be read" % (unread, "y" if unread == 1 else "ies")))
        index["lean"].append((card.id, "%d entr%s in the list of limits could not be read" % (unread, "y" if unread == 1 else "ies"),
                              WM_LIMITS.replace(HOME, "~")))
    for l in limits:
        at = "part-" + str(l.get("at")) if l.get("at") in nodes else None
        said = lambda k: str(l.get(k) or "not recorded")
        closed = l.get("closed-by")
        # One short line per limit (Joe, 2026-12-01: "too verbose for our house style"). The long
        # account (why, commits, what is left in full) stays in the file the card cites.
        if l.get("line"):
            text = str(l["line"])
            if closed:
                text = "Closed: %s. Left: %s" % (text, said("left"))
            elif l.get("needs-short"):
                text = "%s. Needs: %s" % (text, l["needs-short"])
        else:
            text = "%s: missing %s" % (said("title"), said("missing")) + (" (closed)" if closed else "")
        while any(text == t for t, _, _ in card.map_rows):  # two limits worded alike stay two rows
            text += " [%s]" % l["id"]
        anchor = "wm-limit-" + re.sub(r"[^a-z0-9-]", "-", str(l["id"]).lower())
        # An open limit prints as a gap, in red like its square on the map, and stays on this card;
        # a closed one is plain. The part it sits at is a separate link (Joe, 2026-12-01: the card
        # made "no obvious reference to the red boxes" and the open rows led elsewhere).
        where = [(" At: ", None), (nodes[l["at"]][2], at)] if at else []
        if closed:
            card.outs.append([(text, None)] + where)
        else:
            gap = Gap(text)
            gap.anchor, gap.where = anchor, where
            card.outs.append(gap)
        card.row_ids[text] = anchor
        JOIN_ANCHORS[anchor] = card.id
        card.map_rows.append((text, not closed, anchor))
        if not closed:
            index["lean"].append((card.id, text, "the Lean model: " + said("needs")))  # the map counts it from the index


WM_CHECKLIST = os.path.join(HOME, "storage/cascade-live/wm-r-checklist.json")
PAGE_URL = "https://zone.hyperreal.enterprises/wip/cascade-live.html"


def _n(n, one, many=None):
    return "%d %s" % (n, one if n == 1 else (many or one + "s"))


def _checklist_lean(end):
    """One clause for a row's Lean end: how many modules, and what a reading against the click found."""
    ps = end.get("pointers") or []
    if not ps:
        return "Lean: none named"
    kinds = collections.Counter(p.get("reading") or ("changed" if p.get("status") in ("changed", "missing") else "unread") for p in ps)
    words = [("matches", "%d matches what a click computes", "%d match what a click computes"),
             ("differs", "%d differs from what a click computes", "%d differ from what a click computes"),
             ("no-counterpart", "%d has nothing on the click path", "%d have nothing on the click path"),
             ("old-path", "%d is about a path the click does not use", "%d are about a path the click does not use"),
             ("unread", "%d not yet read against the click", "%d not yet read against the click"),
             ("changed", "%d changed or missing since it was recorded", "%d changed or missing since they were recorded")]
    return "Lean: %s, %s" % (_n(len(ps), "module"), ", ".join((one if kinds[k] == 1 else many) % kinds[k] for k, one, many in words if kinds[k]))


def _checklist_clojure(end):
    ps = end.get("pointers") or []
    if not ps:
        return "function: none on the click path does this"
    out = []
    for p in ps:
        short = p.get("name", "?").replace("futon2.aif.", "").replace("futon3c.", "")
        if p.get("status") in ("missing", "changed", "ambiguous", "unreadable"):
            out.append("%s (%s since it was recorded)" % (short, p["status"]))
        elif p.get("reach") == "reached":
            out.append("%s (a click calls it)" % short)
        elif p.get("reach") == "conditional":
            out.append("%s (a click calls it only when %s)" % (short, p.get("condition") or "a condition holds"))
        elif p.get("reach") == "not-reached":
            rep = p.get("replacement")
            out.append("%s (no click calls it; %s)" % (short, "the click calls %s, which does part of the job" % rep.replace("futon2.aif.", "").replace("futon3c.", "") if rep
                                                         else "nothing on the click path does this job"))
        else:
            out.append("%s (not checked against the click)" % short)
    return "function: " + "; ".join(out)


def build_wm_checklist(cards, add, index):
    """What the running War Machine does against each numbered requirement, read from the
    checklist check (futon2 holes/labs/wm-contract/wm-r-checklist.edn, checked by
    scripts/check_wm_r_checklist.clj --json). Joe, 2026-12-05: the War Machine material here
    "suggests that the War Machine is all completed, which we know now isn't really the case".
    The Lean model's joins say what the design states; this card says what a click does."""
    try:
        data = json.load(open(WM_CHECKLIST, encoding="utf-8"))
        rows = [r for r in data.get("rows") or [] if isinstance(r, dict) and r.get("id")]
        if not rows:
            raise ValueError("no rows")
    except (OSError, ValueError):
        data, rows = {}, []
    done = sum(1 for r in rows if r.get("done"))
    card = add(Card("wm-checklist", "wm", "What a click does, requirement by requirement", WM, "",
                    "Each numbered requirement on the War Machine has a paragraph that states it, Lean that says it "
                    "exactly, a function that a click calls, a room where it can be tried, and a record tying these "
                    "together. A requirement counts as met only when all of these are there and someone has read "
                    "the Lean against the function and found they agree.",
                    G.State("%d met of %d" % (done, len(rows)), WM_CHECKLIST) if rows else G.State(G.NOT_MEASURED, None)))
    cards[WM].contains.append(card.id)
    cards[WM].notes.append("The model on this tab is the design as written in Lean. It does not say the running machine does "
                           "what the design states. For that, see the card \"What a click does, requirement by requirement\".")
    EXTRA_SOURCES.append(("wm-r-checklist.json", WM_CHECKLIST, "generated by the checklist check",
                          "each War Machine requirement: its paragraph, Lean, function, room and record, and whether each is there"))
    if not rows:
        card.ins = [Gap("the checklist check could not be read")]
        card.outs = [Gap("so nothing is shown about what a click does")]
        for g in card.ins + card.outs:
            GAP_INDEX[g.text] = ("the War Machine checklist check could not be read", WM_CHECKLIST.replace(HOME, "~"))
        return
    card.ins = [("read from wm-r-checklist.json: the check ran at %s on checklist version %s%s" % (
        str(data.get("checked-at", "?"))[:16].replace("T", " ") + " UTC", str(data.get("checklist-commit", "?"))[:9],
        ", which had changes not yet committed" if data.get("checklist-uncommitted") else ""), None)]
    if done < len(rows):
        gap = Gap("%d of %d requirements are not met" % (len(rows) - done, len(rows)))
        GAP_INDEX[gap.text] = ("War Machine: %s by what a click does" % gap.text, "futon2 holes/labs/wm-contract/wm-r-checklist.edn")
        card.outs = [gap]
    else:
        card.outs = [("all %d requirements are met" % len(rows), None)]
    state_words = {"present": "there", "absent": "none", "stale": "out of date"}
    lines = []
    for r in rows:
        ends = r.get("ends") or {}
        st = lambda e: (ends.get(e) or {}).get("state", "absent")
        title = r.get("title") or ("how cascades are scored" if r["id"] == "cascade-scoring" else "no paragraph states this")
        cat = "paragraph " + {"present": "there", "absent": "missing", "stale": "moved or reworded"}[st("catalogue")]
        arx = ends.get("arxana") or {}
        lines.append([
            ("%s, %s: %s. " % (r["id"], title, "met" if r.get("done") else "not met"), None),
            (Pre("%s; %s; %s; room %s; record %s." % (
                cat, _checklist_lean(ends.get("lean") or {}), _checklist_clojure(ends.get("clojure") or {}),
                state_words[st("hazel")], state_words[st("arxana")] if arx.get("pointers") else "none")), None),
            ("open this row in Emacs", "%s#emacs=wm-r://%s" % (PAGE_URL, r["id"]))])
    card.sections.append(("Each requirement", lines))
    card.notes.append("\"Open this row in Emacs\" puts a link for Emacs in the address. On a phone, share the page to Termux "
                      "after tapping it; the row then opens in the Emacs on the server.")


def build_wm(cards, add, index, wires, nodes, plumbing, dag_path, authority, workspace):
    name = os.path.basename(dag_path or "aif-lean-dag.edn")
    wm = add(Card(WM, "wm", "The War Machine", ENTRY, "",
                  "The component of FUTON that runs the loop on its own. Its design is written out as a "
                  "model in Lean, a language in which a computer checks each step, so the page can say "
                  "which joins between its parts the model makes and which it does not."))
    cards[ENTRY].contains.append(WM)
    wm.ins = [[(PLAIN["PERCEIVE"][0], "step-PERCEIVE"), (": FUTON's records and the open work", None)]]
    wm.outs = [[(PLAIN["SELECT"][0], "step-SELECT"), (": a choice of the next work, with the reasons recorded", None)]]
    wm.notes.append("Its 25 model parts are mapped to FUTON parts for comparison. That mapping is a theory correspondence, "
                    "not FUTON's specification; a missing Lean join is a War Machine gap, not automatically a FUTON gap.")
    standing = str(authority.get("status") or "unknown")
    current = add(Card("wm-authoritative-status", "wm", "Current authoritative standing", WM, "holder",
                       "Cascade Live currentness comes from the versioned holder transition, not from an empty "
                       "class in the older Lean-join inventory.", G.State(standing, AUTHORITY_LEDGER)))
    wm.contains.append(current.id)
    current.ins = [("the latest War Machine holder transition in registry-ledger-v1.jsonl", None)]
    current.outs = [("open the public source projection", AUTHORITY_URL)]
    current.sections.append(("Binding", [
        ("subject %s; holder %s; revision %s" % (
            authority.get("subject_id", "missing"), authority.get("holder_id", "missing"),
            authority.get("revision", "missing")), None),
        ("event %s; observation %s" % (
            authority.get("event_id", "missing"), authority.get("observation_id", "missing")), None)]))
    current.sections.append(("Checks", [
        ("%s: %s" % (c.get("checker_id", "unnamed"), c.get("status", "unknown")), None)
        for c in authority.get("checks") or []]))
    residuals = authority.get("residual_ids") or []
    if standing != "conformant" or residuals or authority.get("gaps"):
        words = "current holder is %s%s" % (
            standing, "; residuals: " + ", ".join(residuals) if residuals else "")
        current.notes.append(Gap(words))
        index["lean"].append((current.id, words, "the next passing holder observation"))
    for words in authority.get("gaps") or []:
        current.notes.append(Gap(words))
        index["lean"].append((current.id, words, "repair the authority source or receipt binding"))
    EXTRA_SOURCES.append(("registry-ledger-v1.jsonl", AUTHORITY_LEDGER, "append-only authority registry",
                          "the current War Machine holder, revision, standing, observation and residuals"))
    if authority.get("receipt_path"):
        EXTRA_SOURCES.append(("War Machine holder receipt", authority["receipt_path"], "checked holder observation",
                              "the individual checker results behind the current standing"))
    history_card = add(Card(
        "wm-specification-history", "wm", "Browse War Machine specification history", WM, "history",
        "Use Earlier and Later to move between comparable specification views. The append-only registry "
        "currently contains only one War Machine holder transition, so missing intermediate observations "
        "are shown as a gap rather than reconstructed.",
        G.State("2 browsable views; 1 holder transition", AUTHORITY_LEDGER)))
    wm.contains.append(history_card.id)
    history_card.ins = [("the archaeological Lean projection", "wm-legacy-lean-view")]
    history_card.outs = [("the current tracked Hazel candidate", "wm-hazel-workspace")]
    history_card.notes.append(Gap("intermediate specification states have no holder observations in the registry"))
    index["lean"].append((history_card.id,
                          "intermediate specification states have no holder observations in the registry",
                          "later append-only holder transitions"))
    authority_revision = authority.get("hazel_revision")
    workspace_revision = workspace.get("revision")
    workspace_card = add(Card(
        "wm-hazel-workspace", "wm", "Current Hazel workspace (candidate)", history_card.id, "hazel-workspace",
        "These are the tracked War Machine Hazel rooms in the live Hazel repository. Exact bytes bound "
        "by the holder receipt are labelled as such; the rest are work in progress, not authority. "
        "Rooms are grouped mechanically by their tracked filenames to make the workspace legible.",
        G.State("%d tracked rooms" % len(workspace.get("rooms") or []), AUTHORITY_OUT)))
    history_card.contains.append(workspace_card.id)
    workspace_card.ins = [("← Earlier: archaeological Lean-join view", "wm-legacy-lean-view"),
                          ("read from tracked demo/wm-*.hz files at Hazel revision %s" %
                           (workspace_revision or "unreadable"), None)]
    workspace_card.outs = [("the current holder observation", current.id)]
    workspace_card.sections.append(("Revision", [
        ("workspace %s (%s); holder receipt %s" % (
            workspace_revision or "unreadable", workspace.get("branch") or "detached",
            authority_revision or "not recorded"), None)]))
    if not workspace_revision or workspace_revision != authority_revision:
        words = "the live Hazel workspace revision is not the revision bound by the current holder receipt"
        workspace_card.notes.append(Gap(words))
        index["lean"].append((workspace_card.id, words, "a new checked holder observation"))
    bound = {os.path.basename(r["path"]): r["sha256"] for r in authority.get("authority_rooms") or []}
    group_specs = collections.OrderedDict([
        ("requirements", ("Requirement rooms", "Files ending in row-room.hz: one room per named requirement row.")),
        ("alignment", ("Alignment and conformance", "Tracked manifests, witnesses, crosswalks and wiring-preservation rooms.")),
        ("runtime", ("Runtime, carriers and stage projection", "Tracked runtime boundaries, adapters, carriers and stage rooms.")),
        ("model", ("Other model sources", "Tracked model rooms not classified by the three filename rules above.")),
    ])

    def room_group(filename):
        if filename.endswith("-row-room.hz"):
            return "requirements"
        if any(word in filename for word in ("aligned-", "crosswalk", "wiring-preservation")):
            return "alignment"
        if any(word in filename for word in ("runtime", "carrier", "stage-projection", "three-layer")):
            return "runtime"
        return "model"

    grouped = collections.OrderedDict((key, []) for key in group_specs)
    try:
        checklist_rows = {r["id"].lower(): r for r in json.load(open(WM_CHECKLIST, encoding="utf-8")).get("rows", [])}
    except (OSError, ValueError, KeyError):
        checklist_rows = {}

    def room_reading(base, exact_bound, completion_results):
        """Turn a room's committed declarations into the four things a reader needs to know."""
        stem = re.sub(r"\.hz$", "", base)
        row_id = re.sub(r"^wm-|-(?:row-room)$", "", stem)
        row = checklist_rows.get(row_id.lower()) if base.endswith("-row-room.hz") else None
        if row:
            title = row.get("title") or ("How cascades are scored" if row_id == "cascade-scoring" else row_id.replace("-", " "))
            title = title[:1].upper() + title[1:]
            question = "Does the running War Machine meet %s: %s?" % (row.get("id", row_id), title.rstrip(".?"))
            significance = ("This is one requirement used to decide whether a click implements the written "
                            "War Machine design, rather than merely resembling it.")
        else:
            title = re.sub(r"-(?:v\d+|room)$", "", re.sub(r"^wm-", "", stem)).replace("-", " ")
            title = title[:1].upper() + title[1:]
            question = "What does this room establish about %s?" % title.lower()
            significance = ("This room supplies one tracked piece of the current Hazel workspace; its result can "
                            "support a holder observation but is not authority by itself.")
        known = [(name, value) for name, value in completion_results if value is not None]
        failed = [name for name, value in known if value is False]
        completion = ("The room's named completion result%s must evaluate true, and the checked current-status "
                      "record must cover this exact source." % ("s" if len(known) != 1 else ""))
        if failed:
            blockers = ", ".join(x.replace("_", " ") for x in failed)
            current = "Not complete: %s %s false; this source is %s." % (
                blockers, "is" if len(failed) == 1 else "are",
                "covered by the current checked status record" if exact_bound else
                "tracked, but not covered by the current checked status record")
        elif known:
            current = ("Named completion result%s %s true; this source is %s." % (
                "s" if len(known) != 1 else "", "are" if len(known) != 1 else "is",
                "covered by the current checked status record" if exact_bound else
                "tracked, but not covered by the current checked status record"))
        else:
            current = ("No named completion result could be evaluated statically; this source is %s." %
                       ("covered by the current checked status record" if exact_bound else
                        "tracked, but not covered by the current checked status record"))
        return title, {"question": question, "significance": significance, "completion": completion,
                       "current": current, "source": base}, failed

    for room in workspace.get("rooms") or []:
        grouped[room_group(os.path.basename(room["path"]))].append(room)
    group_cards = {}
    for key, (title, description) in group_specs.items():
        if not grouped[key]:
            continue
        group_card = add(Card(
            "wm-hazel-group-" + key, "wm", title, workspace_card.id, "hazel-room-group",
            description + " This grouping is a reading aid, not an authority or completion claim.",
            G.State("%d tracked rooms" % len(grouped[key]), AUTHORITY_OUT)))
        workspace_card.contains.append(group_card.id)
        group_card.ins = [("classified from the tracked filename at this workspace revision", workspace_card.id)]
        group_card.outs = [("the current holder observation", current.id)]
        group_cards[key] = group_card
    for room in workspace.get("rooms") or []:
        rel = room["path"]
        path = os.path.join(HOME, "hazel", rel)
        base = os.path.basename(rel)
        cid = "wm-hazel-room-" + re.sub(r"[^a-z0-9]+", "-", base.lower()).strip("-")
        exact_bound = bound.get(base) == room["sha256"]
        group_card = group_cards[room_group(base)]
        completion_results = hazel_completion_results(room["content"])
        room_title, reader_contract, failed_completion = room_reading(base, exact_bound, completion_results)
        room_card = add(Card(cid, "wm", room_title, group_card.id, "hazel-room",
                             "A reading of the room's named declarations, with the exact source retained below.",
                             G.State("checked current input" if exact_bound else "not yet checked current", AUTHORITY_OUT)))
        room_card.reader_contract = reader_contract
        group_card.contains.append(room_card.id)
        room_card.ins = [("%s at SHA-256 %s" % (rel, room["sha256"]), None)]
        room_card.outs = [("covered by the checked current-status record" if exact_bound else
                           "awaits a checked current-status record", current.id)]
        room_card.folds.append(("Exact Hazel source", room["content"]))
        if not exact_bound:
            words = "tracked Hazel candidate is not bound by the current holder observation"
            room_card.notes.append(TypedHole(
                words,
                "Checked current status for this exact source.",
                "The source is tracked; the current holder receipt does not bind this exact room digest.",
                "A passing status record binds this exact room digest."))
            index["lean"].append((room_card.id, words, "a checked holder transition binding this exact room revision"))
        elif standing != "conformant":
            words = "receipt-bound input belongs to a %s holder" % standing
            room_card.notes.append(TypedHole(
                words, "A conformant checked status record for this room.",
                "The current record covers this room, but its overall standing is %s." % standing,
                "Discharge the record's failed checks and append a conformant status record."))
            index["lean"].append((room_card.id, words, "a conformant holder observation"))
        if failed_completion:
            words = "%d named completion result%s remain false" % (
                len(failed_completion), "" if len(failed_completion) == 1 else "s")
            room_card.notes.append(TypedHole(
                words, "A true room-completion result.",
                "False: %s." % ", ".join(x.replace("_", " ") for x in failed_completion),
                "The named evidence exists and the room check passes."))
            index["lean"].append((room_card.id, words, "the Hazel room's own predicates"))
        if base == "wm-aligned-build-current-v1.hz":
            residual = re.search(r"let residual_count = (\d+) in", room["content"])
            missing = re.search(r"let runtime_missing_count = (\d+) in", room["content"])
            if residual and missing and (int(residual.group(1)) or int(missing.group(1))):
                words = "%s residual obligations; %s runtime witnesses missing" % (
                    residual.group(1), missing.group(1))
                room_card.notes.append(TypedHole(
                    words, "No manifest residuals and no missing runtime witnesses.",
                    words.capitalize() + ".",
                    "Discharge the manifest obligations, add the runtime witnesses, and regenerate this room."))
                index["lean"].append((room_card.id, words, "discharge the manifest residuals and runtime witness gap"))
    EXTRA_SOURCES.append(("cascade-live-authority.json", AUTHORITY_OUT, "immutable build projection",
                          "one-revision snapshot of the current Hazel workspace and holder binding"))
    legacy = add(Card(
        "wm-legacy-lean-view", "wm", "Archaeological Lean-join view (not current)", history_card.id, "legacy",
        "This preserves the earlier all-clear-looking rooms for inspection. They classify joins in an "
        "older Lean-derived diagram; they do not state current War Machine or Hazel conformance.",
        G.State("historical projection", dag_path) if dag_path else G.State(G.NOT_MEASURED, None)))
    history_card.contains.insert(0, legacy.id)
    legacy.ins = [("the older generated Lean join diagram", None)]
    legacy.outs = [("Later → current tracked Hazel candidate", workspace_card.id)]
    legacy.notes.append("Empty classes below are historical observations, not an all-clear verdict.")
    wm.notes.append("The authoritative holder currently says %s. Empty categories below describe only the older "
                    "Lean-join classification; they do not establish conformance." % standing)
    # Is the generated diagram at least as new as the Lean source it was generated from?
    try:
        import subprocess
        lean_at = int(subprocess.run(["git", "-C", os.path.join(HOME, "code/mathlib4"), "log", "-1", "--format=%ct", "--", "DarkTower/WarMachine"],
                                     capture_output=True, text=True, timeout=10).stdout.strip() or 0)
        dag_at = int(os.path.getmtime(dag_path)) if dag_path else 0
        day = lambda t: time.strftime("%Y-%m-%d", time.gmtime(t))
        if lean_at and dag_at and dag_at >= lean_at:
            wm.notes.append("The diagram of its joins was generated on %s, after the last change to the Lean source (%s)." % (day(dag_at), day(lean_at)))
        elif lean_at and dag_at:
            wm.notes.append(Gap("the diagram of its joins was generated on %s, before the last change to the Lean source (%s)" % (day(dag_at), day(lean_at))))
            index["lean"].append((WM, "the join diagram is older than the Lean source", "run p4ng/empirics-futon/gen_lean_dag.bb"))
    except (OSError, ValueError):
        pass
    groups = collections.OrderedDict((k, []) for k in LEAN_CLASS)
    for a, b, terms, cls in wires:
        groups[cls if cls in groups else "other"].append((a, b, terms))
    for cls, rows in groups.items():
        title, does = LEAN_CLASS[cls]
        card = add(Card("wm-" + cls.split("-")[0], "wm", title, legacy.id, "", does,
                        G.State("%d of %d" % (len(rows), len(wires)), dag_path) if dag_path else G.State(G.NOT_MEASURED, None)))
        legacy.contains.append(card.id)
        card.ins = [("read from %s, which is generated from the Lean sources" % name, None)]
        if not rows:
            # An empty class is not a missing output. For a class of gaps it is the good case.
            card.outs = [("none: no join is of this kind at this writing", None)]
            # Only when the diagram was read: with no diagram every class is empty and nothing is known.
            card.map_clear = _all_wires_read(wires, dag_path) and cls not in NOT_A_GAP
        for a, b, terms in sorted(rows):
            if a in nodes and b in nodes:
                text = "%s \u2192 %s: %s" % (nodes[a][2], nodes[b][2], term_words(terms))
                card.outs.append((text, "part-" + a))
                anchor = join_anchor(a, b)
                card.row_ids[text] = anchor
                JOIN_ANCHORS[anchor] = card.id
                card.map_rows.append((text, cls not in NOT_A_GAP, anchor))
                if cls not in NOT_A_GAP:
                    index["lean"].append((card.id, text, "the Lean model: " + does[:1].lower() + does[1:]))
                    card.map_gaps += 1  # every row of this card is a join the Lean model does not make
    build_wm_limits(cards, add, index, legacy, nodes)
    terms_card = add(Card("wm-terms", "wm", "What the parts hand to each other", legacy.id, "",
                          "Each join carries one or more of these. Every one is a quantity of the theory "
                          "the War Machine follows (active inference), with a name in the Lean model."))
    legacy.contains.append(terms_card.id)
    terms_card.ins = [("read from %s: the terms on its %d wires" % (name, len(wires)), None)]
    registry = read_registry()
    for t in sorted({t for _a, _b, ts, _c in wires for t in ts}, key=str.lower):
        card = add(Card("term-" + t, "term", TERMS[t][:1].upper() + TERMS[t][1:] if t in TERMS else t, "wm-terms", t,
                        "" if t in TERMS else ""))
        terms_card.outs.append((card.title + (" (%s)" % t if t in TERMS else ""), card.id))
        if t not in TERMS:
            card.notes.append(Gap("no plain-words explanation yet"))
        rows = registry.get(t) or []
        stated = False
        lean = [r["lean"] for r in rows if r.get("lean")] or sorted(LEAN_NAMES.get(t) or [])
        if not lean:
            # The registry lists some terms as symbols an equation takes as given, and for those it
            # may say which equation defines the term at the grain the machine runs (:superseded-by).
            via = [(r["superseded-by"], REGISTRY_BY_ID[r["superseded-by"]]) for r in rows
                   if r.get("superseded-by") in REGISTRY_BY_ID and REGISTRY_BY_ID[r["superseded-by"]].get("lean")]
            for eq_id, eq in via:
                lean.append(eq["lean"])
                card.notes.append("The equations registry lists this as a symbol and says the equation %s defines it "
                                  "at the grain the machine runs; the statement below is that equation's." % eq_id)
        given = [r["lean-absent"] for r in rows if r.get("lean-absent")]
        if not lean and given:
            reason, site = given[0]
            stated = True   # not a gap: the registry says the model does not state it
            card.notes.append("The Lean model does not define this. The equations registry records it as %s%s"
                              % (reason.replace("-", " "), ": it appears only in %s." % site if site else "."))
        elif not lean:
            card.notes.append(Gap("the equations registry lists this as a symbol (%s) and names no Lean declaration for it; "
                                  "that is a missing pointer in the registry, not a finding that the Lean model lacks it"
                                  % (rows[0].get("class") or "class not given") if rows else
                                  "neither the equations registry nor the Lean DAG names a declaration for this term"))
        for name in lean:
            found = lean_doc(name)
            if not found:
                card.notes.append(Gap("the Lean declaration %s was not found in the source" % name))
                continue
            doc, where, line, statement = found
            stated = True
            card.notes.append("In the Lean model: %s (%s, line %d)" % (name, where, line))
            card.sections.append(("Its statement, as the Lean source has it (read from the file, not retyped)", [Code(statement)]))
            card.folds.append(("What the Lean source says about it (its own comment, unedited)", doc) if doc
                              else ("What the Lean source says about it", None))
        for row in rows:
            if row.get("formal"):
                card.folds.append(("The formula as the equations registry writes it (typed there, not generated from Lean)", row["formal"]))
            elif row.get("meaning"):
                card.folds.append(("How the equations registry describes it", row["meaning"]))
        if not stated:
            index["maths"].append((card.id, "%s (%s): no Lean declaration is named for it, so it has no statement here" % (card.title, t),
                                   "aif-equations.edn: name the declaration, or say that the model does not state this term"))
        for a, b, ts, _c in sorted(wires):
            if t in ts and a in nodes and b in nodes:
                card.ins.append((nodes[a][2], "part-" + a))
                card.outs.append((nodes[b][2], "part-" + b))
        card.ins = sorted(set(card.ins))
        card.outs = sorted(set(card.outs))
    quiet = add(Card("wm-plumbing", "wm", "Parts that run no equation", WM, "%d of %d" % (len(plumbing), len(nodes)),
                     "These parts schedule, record, check or restrict. No equation of the theory runs in them, "
                     "so the Lean model has no join to make for them; they connect by what they do."))
    wm.contains.append(quiet.id)
    quiet.ins = [("read from aif-equations.edn, the War Machine's registry of equations", None)]
    quiet.outs = [(nodes[n][2], "part-" + n) for n in sorted(plumbing) if n in nodes]
    if standing != "conformant":
        # A green room was being read as overall completion.  Until the current holder is conformant,
        # an empty legacy join class is not rendered as a cleared room.
        for card in cards.values():
            if card.kind == "wm" and card.map_clear:
                card.map_clear = False
                card.notes.append("No item is in this legacy class, but the current authoritative holder is %s; "
                                  "this is not a conformance claim." % standing)


# The organisation layer (third tab). Triangle Cubed's own loop, as the store's placement records place
# it on FUTON's steps. Step names are Triangle Cubed's; each summary is ours, of their about page.
ORG = "org"
ORG_STEPS = [("notice", "Notice"), ("build-together", "Build together"),
             ("prove-the-market", "Prove the market"), ("allocate-and-graduate", "Allocate and graduate")]
BASIS_WORD = {"site": "rests on their words, quoted", "guess": "the line is theirs; the link to this benefit is our reading"}
# Named people do not go on the public page.
PRIVATE = [("Murch's video, not the site", "a video of theirs, not the site")]


def public(text):
    for a, b in PRIVATE:
        text = text.replace(a, b)
    return text


def build_org(cards, add, index):
    """The organisation-layer cards. Reached from FUTON's benefit cards, whose Out is the step of
    Triangle Cubed's loop the benefit is placed on."""
    # Their loop and where each benefit sits in it are attestations in the store, each a line of
    # theirs checked verbatim when it was loaded (2026-11-30; before that a draft file, five of
    # whose eight "their words" anchors were paraphrases). Which FUTON step each of their steps
    # is read as is our reading, and is stored beside their sentence.
    path = "substrate-2"
    their = (CASCADE_POPS.get("the-studio") or {}).get("loop") or {}
    loop = {k: {"site": their.get(k), "stage": their.get(k + "-read-as")} for k, _n in ORG_STEPS if their.get(k)}
    pref = {"site": their.get("motto"), "stage": their.get("motto-read-as")} if their.get("motto") else {}
    benefits = {}
    for cid_, row in CASCADE_CAPS.items():
        pl = row.get("placement")
        if cid_.startswith("B") and pl:
            benefits[cid_] = {"loop": pl.get("their-step"), "basis": "site" if pl.get("basis") == "their words" else "guess",
                              "anchor": "\u201c%s\u201d (%s)" % (pl.get("their-words", ""), pl.get("their-words-from", ""))}
    org = add(Card(ORG, "org", "The organisation layer", ENTRY, "",
                   "Where FUTON meets the organisation using it. FUTON does the work; the organisation "
                   "says what the work is for. Shown here with Triangle Cubed's own loop, as we read "
                   "their about page."))
    cards[ENTRY].contains.append(ORG)
    org.ins = [[(PLAIN["EVALUATE"][0], "step-EVALUATE"), (": benefits delivered, each with the record behind it", None)],
               [(PLAIN["ACT"][0], "step-ACT"), (": a record anyone entitled can take away", None)]]
    org.outs = [[(PLAIN["EVALUATE"][0], "step-EVALUATE"), (": what the work is for, as the benefits it is weighed against", None)]]
    org.notes.append("FUTON has its own stand-in for this layer, used until an organisation fills it in. "
                     "It is not published; an adopter replaces it with their own answers.")

    def step_of(text):
        m = re.match(r"[A-Z]+", str(text or ""))
        return "step-" + m.group(0) if m and "step-" + m.group(0) in cards else None

    def summary(text):
        return "\u201c%s\u201d" % public(str(text)) if text else ""

    for key, name in ORG_STEPS:
        row = loop.get(key) or {}
        card = add(Card("org-" + key, "org", name, ORG, "their step", summary(row.get("site")),
                        G.State("their words", path) if row.get("site") else G.State(G.NOT_MEASURED, None)))
        org.contains.append(card.id)
        target = step_of(row.get("stage"))
        card.outs = [pre("read as FUTON's step", cards[target].title, target)] if target \
            else [Gap("not placed on a FUTON step")]
        if target:
            cards[target].notes.append("Triangle Cubed's step read onto this one: " + name)
    want = add(Card("org-preference", "org", "What the work is for", ORG, "their motto",
                    summary(pref.get("site")), G.State("their words", path) if pref.get("site") else G.State(G.NOT_MEASURED, None)))
    org.contains.append(want.id)
    target = step_of(pref.get("stage"))
    want.ins = [("the organisation's own choice; FUTON does not set it", None)]
    want.outs = [pre("read as FUTON's step", cards[target].title, target)] if target else [Gap("not placed on a FUTON step")]

    for b, row in sorted(benefits.items()):
        ben = cards.get("ben-" + b)
        if not ben:
            continue
        target = "org-" + str(row.get("loop"))
        basis = row.get("basis")
        if target in cards and basis in BASIS_WORD:
            anchor = public(str(row.get("anchor") or ""))
            cards[target].ins.append([(ben.title, ben.id), (" (%s)" % BASIS_WORD[basis], None)])
            ben.outs = [[(cards[target].title, target), (", a step of Triangle Cubed's: %s (%s)" % (anchor, BASIS_WORD[basis]), None)]]
            if basis == "guess":
                index["ask"].append((ben.id, "%s \u2192 %s: %s" % (ben.title, cards[target].title, anchor),
                                     "ask them; then a new placement on the capability in the store, with their answer"))
        else:
            ben.outs = [[(cards[ORG].title, ORG), ("; nothing on Triangle Cubed's site corresponds to it", None)]]
            org.ins.append([(ben.title, ben.id), (": a benefit of FUTON's own, with no counterpart on their site", None)])

    private = add(Card("org-private", "org", "What stays private", ORG, "",
                       "An organisation adopting FUTON decides what to publish and what to keep private, and "
                       "may mix the two. Each of its own clients and users can decide differently again. "
                       "FUTON supports all three."))
    org.contains.append(private.id)
    private.ins = [("the organisation's decision, and each client's", None)]
    private.outs = [("what a public page like this one may show: here, only what Triangle Cubed has itself published", None)]

    # Tentative statements of benefit for Triangle Cubed's own people (Joe, 2026-11-30: "a set of
    # ideas to explore together"). Read from the store; each starts from a line they published.
    for cid_, row in sorted(CASCADE_CAPS.items()):
        if not cid_.startswith("T"):
            continue
        parent = "org-" + str(row.get("their-step"))
        parent = parent if parent in cards else ORG
        title = str(row.get("title") or cid_)
        card = add(Card("tc-" + cid_, "org", title, parent, "tentative", "Our reading, not yet read with them."))
        cards[parent].contains.append(card.id)
        card.ins = [("their words: \u201c%s\u201d (%s)" % (row.get("their-words", ""), row.get("their-words-from", "")), None),
                    ("what in FUTON would enlarge it: " + str(row.get("would-enlarge-it", "")), None)]
        card.outs = [("to ask them: " + str(row.get("to-ask", "")), None)]
        card.sections.append(("On record today", [(str(row.get("on-record-today", "")), None)]))
        card.notes.append(str(row.get("standing", "")))
        index["ask"].append((card.id, "%s: %s" % (title, row.get("to-ask", "")),
                             "ask them; then a reading from them on the capability in the store: recognised, reworded or dropped"))

HISTORY = os.path.join(HOME, "storage/cascade-live/gap-history.tsv")


class Gap:
    """A marked gap: the data records nothing here. Printed, counted, never left blank."""

    def __init__(self, text):
        self.text = text


class TypedHole(Gap):
    """An enumerable gap with enough interface to understand and discharge it."""

    def __init__(self, text, want, have, discharge):
        super().__init__(text)
        self.want, self.have, self.discharge = want, have, discharge


def segments(row):
    """A row is (text, target), or a list of such pairs when its pieces point at different things
    (Joe, 2026-11-30: a wire row's source part, its terms, and its standing in the Lean model
    "are clearly not all the same semantic target")."""
    return row if isinstance(row, list) else [row]


class Code(str):
    """Source text shown exactly as its file has it, in a fixed-width block."""


class Pre(str):
    """Words next to a link that describe the relationship or evidence, rather than naming its
    destination. Shown in italics and never part of the link (Joe, 2026-11-30 and 2026-12-01:
    descriptions beside links are italic, not part of the link text)."""


def pre(words, title, target, tail=""):
    """A row: the relation in italics, then the name of the card as the link, then plain words."""
    return [(Pre(words), None), (title, target)] + ([(tail, None)] if tail else [])


def add_section_row(card, label, row):
    """Append ROW to one named section per card, preserving first-seen order."""
    for existing, rows in card.sections:
        if existing == label:
            rows.append(row)
            return
    card.sections.append((label, [row]))


def link_ids(text, cards):
    """Card text from the store names other capabilities by id ("Foundation for B01, B04").
    Each id that has a card becomes a link whose text is that card's title."""
    def one(m):
        c = m.group(0)
        cid = ("run-" + c[2:]) if c.startswith("R-") else {"B": "ben-", "K": "cap-", "G": "gap-", "T": "tc-"}[c[0]] + c
        return '<a href="#%s">%s</a>' % (cid, html.escape(cards[cid].title)) if cid in cards else c
    return re.sub(r"(?<![\w-])(?:R-K\d+[a-z]?|[BT]\d\d|K\d+[a-z]?|G\d)(?![\w-])", one, html.escape(text, quote=False))


class Card:
    def __init__(self, cid, kind, title, parent=None, tag="", does="", state=None):
        self.id, self.kind, self.title, self.parent = cid, kind, title, parent
        self.tag, self.does, self.state = tag, does, state
        self.ins, self.outs, self.contains, self.notes = [], [], [], []
        self.from_store = False
        self.src_named = self.src_found = 0  # source files a named thing's lexicon entry names / that exist
        self.sections = []  # (label, rows): lists shown in full, e.g. evidence for and against
        self.row_ids = {}  # rendered row text -> stable HTML anchor
        self.named = []  # named-thing cards this card's text mentions
        self.folds = []  # (summary, text or None): detail a reader opens; None is a marked gap
        self.map_rows = []  # (words, is it a gap): rows the map draws as squares of their own (the joins)
        self.map_gaps = 0  # things to fill in that this card lists as ordinary rows (the map counts them)
        self.map_clear = False  # a card that lists one kind of gap and now has none (Joe, 2026-12-01: "a green flag")
        self.improvements = []  # bounded additions underway; amber on the map, never a baseline gap
        self.extra_html = ""  # checked, source-derived interactive material owned by this card
        self.reader_contract = None  # question, significance, completion, current reading, source
        self.aliases = []  # alternate fragment targets, e.g. compact spatial address F2.13

    def links(self):
        """Every card id this card links to."""
        out = [JOIN_ANCHORS.get(t, t) for r in self.ins + self.outs if not isinstance(r, Gap)
               for _text, t in segments(r) if t] \
            + list(self.contains) + list(self.named) + [t for _l, rows in self.sections
                                                        for r in rows if not isinstance(r, Code)
                                                        for _text, t in segments(r) if t]
        out = [JOIN_ANCHORS.get(t, t) for t in out]
        if self.parent:
            out.append(self.parent)
        return out


def _dispatch_row(row):
    """Turn a rendered card row back into small, lossless dispatch data."""
    if isinstance(row, Gap):
        return {"text": row.text, "gap": True}
    if isinstance(row, str):
        return {"text": row}
    pieces = []
    for words, target in segments(row):
        pieces.append({"text": str(words), "target": target} if target else {"text": str(words)})
    return {"text": "".join(piece["text"] for piece in pieces), "pieces": pieces}


def dispatch_manifest(cards, built):
    """The card graph behind the HTML, for non-HTML dispatch surfaces.

    Paths are presentation aliases; card ids remain the stable identity.  `w' is the
    operator-facing alias for the PERCEIVE/Notice step, so the browser can say which current
    page node it denotes rather than silently minting a second concept.
    """
    paths = {"C w": WM, "C f": ENTRY, "C t": ORG,
             "C f w": "step-PERCEIVE", "C f believe": "step-BELIEVE",
             "C f weigh": "step-EVALUATE", "C f choose": "step-SELECT",
             "C f act": "step-ACT", "C f assurance": "band-assurance"}
    nodes = {}
    for cid, card in cards.items():
        rows = (card.ins + card.outs + card.notes
                + [row for _label, section in card.sections for row in section])
        gaps = [_dispatch_row(row) for row in rows if isinstance(row, Gap)]
        evidence = [_dispatch_row(row) for row in rows if not isinstance(row, (Gap, Code))]
        sources = []
        state_source = getattr(card.state, "source", None) if card.state else None
        if state_source:
            sources.append(state_source)
        nodes[cid] = {"id": cid, "title": card.title, "kind": card.kind,
                      "parent": card.parent, "tag": card.tag, "summary": card.does,
                      "children": list(card.contains), "sources": sources,
                      "missions": [], "evidence": evidence, "gaps": gaps}
    # This missing relation is the point of the alignment slice, not a guessed attribution.
    nodes["step-PERCEIVE"]["gaps"].append({
        "text": "No completed-mission relation currently attributes shipped code to this layer.",
        "gap": True, "relation": "mission-built-feature"})
    return {"schema": "cascade-dispatch/v1", "generated_at": built,
            "source": os.path.basename(OUT), "paths": paths, "nodes": nodes,
            "facets": {"m": "missions", "c": "sources", "e": "evidence", "g": "gaps"}}


def write_dispatch_manifest(cards, built):
    tmp = DISPATCH_OUT + ".tmp"
    os.makedirs(os.path.dirname(DISPATCH_OUT), exist_ok=True)
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(dispatch_manifest(cards, built), f, ensure_ascii=False, indent=2)
        f.write("\n")
    os.replace(tmp, DISPATCH_OUT)


# ---------------------------------------------------------------------------------------------
# Reading.

LEAN_ROOT = os.path.join(HOME, "code/mathlib4/DarkTower/WarMachine")
LEAN_FILES_READ = {}  # path -> True, for the source table


def read_registry():
    """{term: [{"lean", "formal", "meaning"}]} from aif-equations.edn: every row that :defines the
    term (G has two), or the exogenous :symbol row. The registry is where each term's Lean declaration is named."""
    try:
        text = open(EQUATIONS, encoding="utf-8").read()
    except OSError:
        return {}
    out = {}
    heads = list(re.finditer(r"\{:(?:id|symbol) :[\w-]+", text))
    for k, h in enumerate(heads):
        chunk = text[h.start(): heads[k + 1].start() if k + 1 < len(heads) else len(text)]
        sym = re.match(r"\{:symbol :([\w-]+)", chunk) or re.search(r":defines :([\w-]+)", chunk)
        if not sym:
            continue
        get = lambda key: (re.search(r':%s "((?:[^"\\]|\\.)*)"' % key, chunk) or [None, None])[1]
        kw = lambda key: (re.search(r":%s :([\w-]+)" % key, chunk) or [None, None])[1]
        row = {"lean": get("lean"), "formal": get("formal"), "meaning": get("meaning"),
               "superseded-by": kw("superseded-by"), "class": kw("class")}
        # a typed absence: the registry says the Lean model does not state this, and where it appears
        absent = re.search(r':lean \{:status :absent :reason :([\w-]+)(?: :site "((?:[^"\\]|\\.)*)")?', chunk)
        if absent:
            row["lean-absent"] = (absent.group(1), absent.group(2))
        out.setdefault(sym.group(1), []).append(row)
        rid = re.match(r"\{:id :([\w-]+)", chunk)
        if rid:
            REGISTRY_BY_ID[rid.group(1)] = row
    return out


REGISTRY_BY_ID = {}  # equation id -> its row, so a symbol row's :superseded-by can be followed


def lean_doc(name):
    """(the declaration's own doc-comment, file under DarkTower/WarMachine, line) read from the Lean
    source at publish time, or None. Nothing is retyped: what the card shows is what the file says."""
    parts = [p for p in name.split(".") if p not in ("DarkTower", "WarMachine")]
    last = re.escape(parts[-1])
    head = re.compile(r"^(?:@\[[^\]]*\]\s*)?(?:private |protected |noncomputable )*(?:def|theorem|lemma|structure|abbrev|inductive|class|instance)\s+(?:[\w.]+\.)?%s(?=[\s({\[:])" % last, re.M)
    guess = os.path.join(LEAN_ROOT, *parts[:-1]) + ".lean" if len(parts) > 1 else None
    paths = [guess] if guess and os.path.exists(guess) else []
    if not paths:
        for root, _dirs, files in os.walk(LEAN_ROOT):
            paths += [os.path.join(root, f) for f in sorted(files) if f.endswith(".lean")]
    for path in sorted(paths):
        try:
            text = open(path, encoding="utf-8").read()
        except OSError:
            continue
        m = head.search(text)
        if not m:
            continue
        before = text[:m.start()].rstrip()
        doc = None
        if before.endswith("-/"):
            start = before.rfind("/--")
            if start >= 0 and "-/" not in before[start:-2]:
                doc = re.sub(r"\s+", " ", before[start + 3:-2]).strip()
        LEAN_FILES_READ[path] = True
        return (doc, os.path.relpath(path, os.path.dirname(os.path.dirname(LEAN_ROOT))), text.count("\n", 0, m.start()) + 1,
                lean_statement(text, m.start()))
    return None


LEAN_SHOWN = 30  # lines of a declaration shown on a card; the rest is counted, not shown


def lean_statement(text, start):
    """The declaration that begins at START, exactly as the file has it: up to the next thing that
    begins in the first column (another declaration, a comment, `end`, `namespace`), or a blank
    line followed by one. Long ones are cut at LEAN_SHOWN lines and say how many lines follow."""
    lines = text[start:].split("\n")
    out = [lines[0]]
    for line in lines[1:]:
        if line and not line[0].isspace():
            break
        out.append(line)
    while out and not out[-1].strip():
        out.pop()
    if len(out) > LEAN_SHOWN:
        out = out[:LEAN_SHOWN] + ["  ... (%d more lines in the file)" % (len(out) - LEAN_SHOWN)]
    return "\n".join(out)


LEAN_NAMES = {}  # term -> the Lean declarations the DAG names for it (filled by read_wires)


def term_segments(terms):
    """The terms of a wire as separate links, each to the term's own card."""
    out = []
    for k, t in enumerate(terms):
        out.append(("%s%s (%s)" % (", " if k else "", TERMS[t], t) if t in TERMS
                    else "%s%s (no gloss yet)" % (", " if k else "", t), "term-" + t))
    return out or [("an unnamed term", None)]


def _edn_vector(text, at):
    """The text of the vector that opens at the first '[' from at, up to its matching ']'
    (strings skipped), so the last edge ends where :edges ends and not after a fixed length.
    Unbalanced text gives everything from at, as before."""
    start = text.find("[", at)
    if at < 0 or start < 0:
        return text[max(at, 0):]
    depth, i, n = 0, start, len(text)
    while i < n:
        ch = text[i]
        if ch == '"':
            i += 1
            while i < n and text[i] != '"':
                i += 2 if text[i] == "\\" else 1
        elif ch == "\\":
            i += 1  # a character literal such as \[
        elif ch == "[":
            depth += 1
        elif ch == "]":
            depth -= 1
            if depth == 0:
                return text[start:i + 1]
        i += 1
    return text[at:]


def read_wires():
    """[(from, to, [terms], lean class)] from the Lean DAG's registry edges."""
    for path in DAG:
        try:
            text = open(path, encoding="utf-8").read()
        except OSError:
            continue
        m = re.search(r":registry-vs-lean\s+\{:counts", text)
        if not m:
            continue
        seg = _edn_vector(text, text.find(":edges", m.start()))
        heads = list(re.finditer(r"\{:from :([\w-]+),\s+:to :([\w-]+),", seg))
        wires = []
        for k, h in enumerate(heads):
            body = seg[h.end(): heads[k + 1].start() if k + 1 < len(heads) else len(seg)]
            classes = re.findall(r":class :([\w-]+)", body)
            names, leans = re.findall(r":term :([\w-]+)", body), re.findall(r':lean-term (?:"([^"]*)"|nil)', body)
            if len(names) == len(leans):
                for t, l in zip(names, leans):
                    if l:
                        LEAN_NAMES.setdefault(t, set()).add(l)
            wires.append((h.group(1), h.group(2), sorted(set(re.findall(r":term :([\w-]+)", body))),
                          classes[-1] if classes else None))
        return wires, path
    return [], None


def read_nodes():
    """{node: (stage, band, label)} from control-stages.edn."""
    out = {}
    try:
        text = open(G.STAGES_EDN, encoding="utf-8").read()
    except OSError:
        return out
    for line in text.splitlines():
        m = re.search(r'\{:node "([^"]+)" :stage "([^"]+)" :band :(\w+)', line)
        if m:
            label = re.search(r':label "([^"]+)"', line)
            out[m.group(1)] = (m.group(2), m.group(3), label.group(1) if label else m.group(1))
    # The one node the harness figure adds itself (cascade_harness_figure.py does the same).
    out.setdefault("SCAN", ("ACT", "assurance", "Scan observation model (learned)"))
    return out


EQUATIONS = os.path.join(HOME, "code/futon2/holes/labs/wm-contract/aif-equations.edn")
PROCESS_EDGES = os.path.join(G.GRAMMAR, "process-edges.json")
CAPABILITY_IMPROVEMENTS = os.path.join(G.GRAMMAR, "capability-improvements.json")


def read_plumbing():
    """Parts the War Machine registry declares as running no equation (:plumbing): the equation
    wires will never give them an input or an output."""
    try:
        m = re.search(r":plumbing \[([^\]]*)\]", open(EQUATIONS, encoding="utf-8").read())
    except OSError:
        return set()
    return set(re.findall(r":([\w-]+)", m.group(1))) if m else set()


def term_words(terms):
    return ", ".join("%s (%s)" % (TERMS[t], t) if t in TERMS else "%s (no gloss yet)" % t
                     for t in terms) or "an unnamed term"


def build():
    """All cards, keyed by id."""
    hmap = G._read_json(os.path.join(G.GRAMMAR, "harness-map.json")) or {}
    rel = G._read_json(os.path.join(G.GRAMMAR, "relation.json")) or {}
    boxes, hwires, ways = hmap.get("boxes") or {}, hmap.get("wires") or {}, hmap.get("ways") or {}
    nodes, (wires, dag_path) = read_nodes(), read_wires()
    authority, workspace = read_wm_authority(), read_wm_hazel_workspace()
    rnodes, redges = rel.get("nodes") or {}, rel.get("edges") or []
    hpath = os.path.join(G.GRAMMAR, "harness-map.json")
    cards = collections.OrderedDict()

    def add(card):
        cards[card.id] = card
        return card

    def place(node):
        """The card id of the step or band a box belongs to."""
        stage, band, _ = nodes[node]
        return "band-assurance" if band == "assurance" else "step-" + stage

    fstates = G.futon_states()
    entry = add(Card(ENTRY, "entry", "FUTON", does="A system for long-running work by people and AI agents, "
                     "built on two claims: what is done is recorded, and no piece of work counts as done on the word "
                     "of whoever did it. Neither holds fully yet. Each is a card under Beliefs, with what it refers to "
                     "and the evidence for and against."))
    entry.ins = [("Requests, hand-offs and results from people and agents", "step-PERCEIVE")]
    entry.outs = [("Benefits to the people the work is for", "step-EVALUATE"),
                  ("A record anyone entitled can take away", "step-ACT")]

    for stage in STAGES:
        name, sentence = PLAIN[stage]
        add(Card("step-" + stage, "step", name, ENTRY, stage.lower(), sentence, fstates[stage]))
        entry.contains.append("step-" + stage)
    name, sentence = PLAIN["assurance"]
    add(Card("band-assurance", "step", name, ENTRY, "assurance", sentence, fstates["assurance"]))
    entry.contains.append("band-assurance")

    # Boxes: the parts of each step.
    for node, (stage, band, label) in nodes.items():
        box = boxes.get(node) or {}
        state = G.State(STATUS_WORD[box["status"]], hpath) if box.get("status") in STATUS_WORD \
            else G.State(G.NOT_MEASURED, None)
        card = add(Card("part-" + node, "part", label, place(node), node,
                        box.get("process") or "", state))
        if not box.get("process"):
            card.notes.append(Gap("what realises this part in our process is not recorded"))
        # A part marked Partly or Not yet has to say what is missing, as a gap the map and the
        # index can show (Joe, 2026-12-01: a step read Partly while every square under it was clear).
        if box.get("status") in ("P", "-"):
            missing = box.get("missing")
            rows = [m.get("what") if isinstance(m, dict) else m
                    for m in (missing if isinstance(missing, list) else [])]
            rows = [r.strip() for r in rows if isinstance(r, str) and r.strip()]
            if rows:
                for r in rows:
                    card.notes.append(Gap("missing: " + r))
            else:
                card.notes.append(Gap("marked %s, and what is still missing is not recorded"
                                      % STATUS_WORD[box["status"]]))
        for way, spec in ways.items():
            if node in (spec.get("on") or []):
                card.notes.append("Way of working on it: " + way.replace("-", " "))
        cards[place(node)].contains.append(card.id)

    # FUTON connections and War Machine correspondences are deliberately separate.
    # The DAG describes the reference subsystem, not FUTON's own specification.  A
    # FUTON row therefore links only FUTON parts and is worded from harness-map.json;
    # the AIF terms and Lean class appear in an explicitly labelled correspondence
    # section.  In particular, a missing Lean join must not mark the FUTON part as a
    # gap (Joe, 2026-11-30).
    between = collections.defaultdict(lambda: collections.defaultdict(list))
    for a, b, terms, cls in wires:
        hw = hwires.get("%s->%s" % (a, b)) or {}
        # "imported" means the receiving part's Lean module imports a module that declares the
        # term (gen_lean_dag.bb, registry join G1). That is a join made in the model, not a theorem
        # about it, so the page does not say "proved".
        proved = ("joined in the Lean model" if cls == "imported" else "taken as given by the Lean model" if cls == "given"
                  else "not yet joined in the Lean model")
        # A wire the War Machine has, with no FUTON relation recorded for it, is not a
        # FUTON input or output: it is shown only in the correspondence section, with
        # the missing FUTON relation said there (Joe, 2026-11-30: a step read as its own
        # input and output because the rows came from the reference subsystem's wires).
        futon_relation = hw.get("process")
        futon_tail = [(": %s" % futon_relation, None)]
        if not futon_relation:
            proved += "; FUTON's own relation between these two is not recorded"
        wm_join = join_anchor(a, b)
        if b in nodes:
            if futon_relation:
                cards["part-" + b].ins.append([((nodes[a][2] if a in nodes else a),
                                                "part-" + a if a in nodes else None)] + futon_tail)
            add_section_row(cards["part-" + b],
                            "War Machine correspondence (reference subsystem; not FUTON's specification)",
                            ("%s → this part: %s; %s" %
                             (nodes[a][2] if a in nodes else a, term_words(terms), proved), wm_join))
        if a in nodes:
            if futon_relation:
                cards["part-" + a].outs.append([((nodes[b][2] if b in nodes else b),
                                                 "part-" + b if b in nodes else None)] + futon_tail)
            add_section_row(cards["part-" + a],
                            "War Machine correspondence (reference subsystem; not FUTON's specification)",
                            ("This part → %s: %s; %s" %
                             (nodes[b][2] if b in nodes else b, term_words(terms), proved), wm_join))
        if futon_relation and a in nodes and b in nodes and place(a) != place(b):
            between[place(a)][place(b)].append(futon_relation)
    # FUTON relations in harness-map.json that the War Machine registry has no wire for.
    # They are FUTON's own, so they are shown as inputs and outputs with no correspondence row.
    wired = {(a, b) for a, b, _terms, _cls in wires}
    for key, hw in sorted(hwires.items()):
        if "->" not in key or not (hw or {}).get("process"):
            continue
        a, b = key.split("->", 1)
        if (a, b) in wired or a not in nodes or b not in nodes:
            continue
        tail = [(": %s" % hw["process"], None)]
        cards["part-" + b].ins.append([(nodes[a][2], "part-" + a)] + tail)
        cards["part-" + a].outs.append([(nodes[b][2], "part-" + b)] + tail)
        if place(a) != place(b):
            between[place(a)][place(b)].append(hw["process"])
    plumbing = read_plumbing()
    for edge in (G._read_json(PROCESS_EDGES) or {}).get("edges") or []:
        a, b, what = edge.get("from"), edge.get("to"), edge.get("what", "")
        if a in nodes and b in nodes:
            # A row is confirmed when it names a source that records it
            # (the fill action the page itself states: "confirm, correct
            # or delete the row").  Confirmed rows are not draft links.
            confirmed = edge.get("confirmed")
            row = ("%s (confirmed %s; source: %s)"
                   % (what, confirmed, edge.get("source", ""))
                   if confirmed else
                   "%s (draft process link, placed by hand; no source records it)" % what)
            cards["part-" + b].ins.append([(nodes[a][2], "part-" + a), (": " + row, None)])
            cards["part-" + a].outs.append([(nodes[b][2], "part-" + b), (": " + row, None)])
    for node in plumbing:
        if "part-" + node in cards:
            cards["part-" + node].notes.append(
                "Runs no equation (the War Machine registry lists it as plumbing), so it has no "
                "equation wires; it connects by what it does.")
    for src, dests in between.items():
        for dst, relations in dests.items():
            words = "; ".join(sorted(set(relations)))
            cards[src].outs.append([(cards[dst].title, dst), (": " + words, None)])
            cards[dst].ins.append([(cards[src].title, src), (": " + words, None)])

    # Capabilities of named things and of populations: read from the store, not from a file
    # (cascade_store.py; the records were written 2026-11-30). A benefit is a capability of a
    # population; a link is drawn only where the store holds one, each with what it rests on.
    S = cascade_store.cascade()
    CASCADE_SEEN.update({k: S[k] for k in ("read-at", "watermark", "counts", "complete", "how")})
    caps, links = S["capabilities"], S["links"]
    CASCADE_CAPS.clear()
    CASCADE_CAPS.update(caps)
    CASCADE_LINKS.clear()
    CASCADE_LINKS.update(links)
    CASCADE_POPS.clear()
    CASCADE_POPS.update(S["populations"])
    stage_of = {str(e[0]).split(":", 1)[1]: e[2] for e in redges
                if e[1] == "sits-in" and str(e[0]).startswith("capability:")}
    builds_n = collections.Counter(l["capability"] for l in links["builds"])
    builds_all = S["complete"].get("cascade/builds")
    improvements = collections.defaultdict(list)
    improvement_data = G._read_json(CAPABILITY_IMPROVEMENTS) or {}
    for improvement in improvement_data.get("improvements") or []:
        if isinstance(improvement, dict) and improvement.get("capability") and improvement.get("state") in ("underway", "complete"):
            improvements[str(improvement["capability"])].append(improvement)
    EXTRA_SOURCES.append(("capability-improvements.json", CAPABILITY_IMPROVEMENTS,
                          "a bounded work declaration",
                          "additions underway without changing whether the capability's baseline contract is met"))

    def card_id(c):
        return ("run-" + c[2:]) if c.startswith("R-") else {"B": "ben-", "K": "cap-", "G": "gap-", "T": "tc-"}.get(c[0], "x-") + c

    def built_by(c):
        n = builds_n[c]
        if not n:
            return ("no open work item is recorded as building this", None)
        more = "" if builds_all else " (at least: the store returned %d of its %s links)" % (
            len(links["builds"]), S["counts"].get("cascade/builds"))
        return ("the store records %d open work items as building this; each is listed below with the line quoted from its document%s" % (n, more), None)

    gaps_card = add(Card("gaps", "group", "What nobody can do yet", ENTRY,
                         does="Capabilities a benefit was said to lack. Nothing holds them yet."))
    entry.contains.append("gaps")
    run_card = add(Card("run", "group", "For the people who run it", ENTRY,
                        does="What the stack can do for someone running it: one statement for each capability, "
                             "each with one recorded instance of it in use. An instance shows it worked once. "
                             "It is not a claim of regular use, nor of benefit to any particular person."))
    entry.contains.append("run")
    run_card.ins = [("each statement and its instance are records in the store", None)]
    run_card.outs = [("the statements, under Inside", None)]
    for c, row in sorted(caps.items()):
        title = str(row.get("title") or c)
        if c[0] not in "BKGR":
            continue        # T..: Triangle Cubed's tentative statements, drawn by build_org; anything else is not drawn
        if c.startswith("R-"):
            short = title.replace("People who run the stack can ", "")
            card = add(Card(card_id(c), "benefit", short[:1].upper() + short[1:], "run", c, title + "."))
            run_card.contains.append(card.id)
            card.outs = [("for the people who run the stack", "run")]
            for w in row.get("witnesses") or []:
                card.sections.append(("One recorded instance (%s)" % w.get("on", "undated"),
                                      [(str(w.get("shows", "")), None), ("the record: " + str(w.get("record", "")), None),
                                       (str(w.get("scope", "")), None), ("read by: " + str(w.get("read-by", "nobody yet")), None)]))
        elif c.startswith("K"):
            stage = stage_of.get(c)
            parent = ("band-assurance" if stage == "stage:assurance" else "step-" + stage.split(":")[1]) \
                if stage and ("step-" + stage.split(":")[1] in cards or stage == "stage:assurance") else ENTRY
            card = add(Card(card_id(c), "capability", title, parent, c, str(row.get("note") or "")))
            cards[parent].contains.append(card.id)
            card.ins = [built_by(c)]
            building_links = sorted((l for l in links["builds"] if l.get("capability") == c),
                                    key=lambda l: str(l.get("item", "")))
            for link in building_links:
                src = link.get("source") or {}
                card.folds.append((str(link.get("item", "unnamed work item")),
                                   "\u201c%s\u201d (%s%s)" % (
                                       src.get("quote", "no quoted line recorded"),
                                       src.get("document", "no document recorded"),
                                       ", commit " + str(src["document-commit"])
                                       if src.get("document-commit") else "")))
            for improvement in improvements.get(c, []):
                underway = improvement.get("state") == "underway"
                if underway:
                    card.improvements.append(str(improvement.get("id", "bounded-improvement")))
                add_section_row(card, "Bounded improvements underway" if underway else "Completed bounded improvements", [
                    (Pre(str(improvement.get("title", "Improvement")) + ":"), None),
                    (" " + str(improvement.get("description", "")), None),
                    (" Exit: " + str(improvement.get("exit", "not recorded")), None),
                    (" Evidence: " + str(improvement.get("evidence", "not recorded")), None),
                ])
            if building_links:
                card.sections.append(("Open work items recorded as building this", [
                    ("%d store records. Expand an item below to see the quoted line, source document and commit behind its link."
                     % len(building_links), None),
                ]))
        elif c.startswith("B"):
            card = add(Card(card_id(c), "benefit", str(row.get("card-title") or title), "step-EVALUATE", c, title + "."))
            cards["step-EVALUATE"].contains.append(card.id)
            if builds_n[c]:
                card.ins.append(built_by(c))
            card.outs = [("The organisation layer", ORG)]  # replaced by build_org
            if row.get("operator-reading"):
                card.notes.append("The operator's reading, " + str(row["operator-reading"]))
            if not row.get("witnesses"):
                card.notes.append("Claimed for this population. No instance of a member doing this is recorded yet.")
        else:
            card = add(Card(card_id(c), "gap", title, "gaps", c, str(row.get("note") or "")))
            gaps_card.contains.append(card.id)
            card.ins = [built_by(c)]
    for l in links["enlarges"]:
        a, b = card_id(l["from"]), card_id(l["to"])
        if a not in cards or b not in cards:
            continue
        src = l.get("source") or {}
        how = "a witness" if str(src.get("basis", "")).startswith("the witness") else "a quoted line" if src.get("quote") else "unsourced"
        verb = "would enlarge" if cards[a].kind == "gap" else "enlarges"
        cards[a].outs.append(pre(verb, cards[b].title, b, " (rests on %s)" % how))
        cards[b].ins.append(pre("lacks" if cards[a].kind == "gap" else "enlarged by", cards[a].title, a))
        if src.get("quote"):
            cards[b].folds.append(("Why %s: the line this rests on" % cards[a].title,
                                   "\u201c%s\u201d (%s%s). %s" % (src["quote"], src.get("document", ""),
                                                                 ", commit " + src["document-commit"] if src.get("document-commit") else "",
                                                                 src.get("why", ""))))
    OF_PENDING.clear()
    OF_PENDING.extend((card_id(l["capability"]), l.get("of"), l.get("of-kind")) for l in links["of"]
                      if l.get("of-kind") == "lexicon/entity" and card_id(l["capability"]) in cards)
    gaps_card.ins = [("the capabilities below", None)]
    gaps_card.outs = [("where a document says which benefit lacks one, the card says so", None)]

    # No blank In or Out anywhere: a marked gap where the data records nothing.
    for card in cards.values():
        if not card.ins:
            card.ins = [Gap("no input recorded")]
        if not card.outs:
            card.outs = [Gap("no output recorded")]

    # The gap index (Joe, 2026-11-30: the gaps "should be indexed somewhere prominent so we can
    # fill them in"). One row per thing to fill: where it is, what is missing, how to fill it.
    index = collections.OrderedDict((k, []) for k in GAP_KINDS)
    for card in cards.values():
        for side, rows in (("input", card.ins), ("output", card.outs)):
            for r in rows:
                if isinstance(r, Gap):
                    how = PLUMBING_FILL if card.tag in plumbing or card.kind != "part" else WIRE_FILL
                    if card.kind == "capability":
                        how = "the store: a builds link from a work item, or an enlarges link to what it enlarges"
                    index["io"].append((card.id, "%s: no %s recorded" % (card.title, side), how))
        if card.kind == "part" and card.state and card.state.label == "Not yet":
            index["notyet"].append((card.id, "%s: nothing in our process realises it" % card.title,
                                    "harness-map.json: the part's process and status, once something does"))
        if card.kind == "gap":
            index["named"].append((card.id, "%s: nobody can do this yet" % card.title,
                                   "a witness: a record of someone doing it, as an attestation on the capability in the store"))
        if card.kind == "benefit" and card.id.startswith("ben-") and not (caps.get(card.tag) or {}).get("witnesses"):
            index["named"].append((card.id, "%s: claimed, no instance recorded" % card.title,
                                   "a witness: a record of a member of the population doing it"))
    build_registry_landing(cards, add, index)
    build_backlog(cards, add, index, redges)
    build_things(cards, add, index)
    for cid_, slug, _kind in OF_PENDING:
        target = "thing-" + str(slug) if "thing-" + str(slug) in cards else None
        name = cards[target].title if target else str(slug)
        cards[cid_].ins.append(pre("a capability of", name, target))
    build_beliefs(cards, add, index, boxes)
    if "part-R1" in cards:
        cards["part-R1"].notes.append(Gap("not yet guaranteed: that this is a current set of beliefs, used when the War Machine runs"))
    build_wm(cards, add, index, wires, nodes, plumbing, dag_path, authority, workspace)
    build_pbloom(cards, add, index)
    build_wm_checklist(cards, add, index)
    build_org(cards, add, index)
    build_r1(cards, add, index)
    for card in list(cards.values()):
        if card.kind in ("org", "wm", "term"):
            for side, rows in (("input", card.ins), ("output", card.outs)):
                if not rows:
                    rows.append(Gap("no %s recorded" % side))
                # Every gap on these cards is indexed here and nowhere else. A builder that
                # also indexed its own (R1 when the War Machine does not answer) counted them
                # twice, and the writing refused.
                index["io"] += [(card.id,) + GAP_INDEX.get(r.text, ("%s: no %s recorded" % (card.title, side), "a record in the store"))
                                for r in rows if isinstance(r, Gap)]
    for edge in (G._read_json(PROCESS_EDGES) or {}).get("edges") or []:
        a, b = edge.get("from"), edge.get("to")
        if a in nodes and b in nodes and not edge.get("confirmed"):
            index["draft"].append(("part-" + a, "%s \u2192 %s: %s" % (nodes[a][2], nodes[b][2], edge.get("what", "")),
                                   "process-edges.json: confirm, correct or delete the row"))
    unglossed = sorted({t for _a, _b, terms, _c in wires for t in terms if t not in TERMS})
    for t in unglossed:
        index["gloss"].append(("term-" + t, "the term %s, carried on a wire, has no plain-words gloss" % t,
                               "cascade_live_page.py TERMS, from the term's Lean declaration"))
    for what, how in UNBUILT:
        index["unbuilt"].append((None, what, how))
    # The traversal guarantee in numbers, on the entry card: how far the farthest card is.
    depth, frontier = {ENTRY: 0}, [ENTRY]
    while frontier:
        nxt = []
        for c in frontier:
            for t in cards[c].links():
                if t in cards and t not in depth:
                    depth[t] = depth[c] + 1
                    nxt.append(t)
        frontier = nxt
    far = max(depth.values())
    cards[ENTRY].notes.append(
        "Getting around: every one of the %d cards on this page is reached from this card by following links; "
        "the farthest is %d links away. Every card has an Up link to its parent, ending at its tab, and the "
        "browser's back button returns you. Each time the page is written, a browser follows every Up link, "
        "every link under Inside and every tab link, and the result is the fourth promise at the foot of the page."
        % (len(cards), far))
    return cards, {"wires": len(wires), "dag": dag_path, "index": index,
                   "wm_authority": authority, "wm_hazel_workspace": workspace}


# ---------------------------------------------------------------------------------------------
# Checks.

def check_links(cards):
    return ["%s links to %s, which is not on the page" % (c.id, t)
            for c in cards.values() for t in c.links()
            if t not in cards and not t.startswith("https://")]  # a public source or a link Emacs reads


def check_reachable(cards):
    seen, todo = set(), [ENTRY]
    while todo:
        cid = todo.pop()
        if cid in seen or cid not in cards:
            continue
        seen.add(cid)
        todo += cards[cid].links()
    return ["%s (%s) cannot be reached from the entry card" % (c.id, c.title)
            for c in cards.values() if c.id not in seen]


def check_io(cards):
    return ["%s has no %s (not even a marked gap)" % (c.id, side)
            for c in cards.values() for side, rows in (("In", c.ins), ("Out", c.outs)) if not rows]


def bad_cases(cards, index):
    caught, missed = [], []

    def expect(found, what):
        (caught if found else missed).append(what + (": " + found[0] if found else " was not caught"))

    c = copy.deepcopy(cards); c["orphan"] = Card("orphan", "part", "A part nothing links to")
    c["orphan"].ins = c["orphan"].outs = [Gap("x")]
    expect(check_reachable(c), "a card no path reaches")
    c = copy.deepcopy(cards); c[ENTRY].contains.append("no-such-card")
    expect(check_links(c), "a link to a card that is not there")
    c = copy.deepcopy(cards); next(iter(c.values())).ins = []
    expect(check_io(c), "a card with a blank In")
    c = copy.deepcopy(cards); c[ENTRY].outs.append(Gap("a gap the index does not list"))
    expect(check_index(c, index), "a marked gap missing from the index")
    return caught, missed


# ---------------------------------------------------------------------------------------------
# Rendering.

KIND_WORD = {"entry": "start here", "step": "step", "part": "part", "capability": "capability",
             "benefit": "benefit", "gap": "gap", "group": "list", "org": "organisation layer", "wm": "War Machine", "term": "term", "thing": "named thing", "belief": "belief"}


def _rows(rows, cards, row_ids=None):
    out = []
    for row in rows:
        if isinstance(row, Gap):
            out.append('<li class="gapmark"%s>[gap: %s]%s</li>' % (
                ' id="%s"' % html.escape(row.anchor) if getattr(row, "anchor", None) else "", html.escape(row.text),
                "".join('<a href="#%s">%s</a>' % (t, html.escape(x)) if t else html.escape(x) for x, t in getattr(row, "where", []))))
        else:
            anchor = (row_ids or {}).get(segments(row)[0][0])
            out.append('<li%s>%s</li>' % ((' id="%s"' % html.escape(anchor)) if anchor else "", "".join(
                '<a class="outlink" href="%s">%s</a>' % (html.escape(target), html.escape(text, quote=False)) if target and target.startswith("https://")
                else '<a href="#%s">%s</a>' % (target, html.escape(text, quote=False)) if target
                else "<i>%s</i> " % html.escape(text, quote=False) if isinstance(text, Pre)
                else html.escape(text, quote=False) for text, target in segments(row))))
    return "<ul>%s</ul>" % "".join(out)


def _crumb(card, cards):
    chain, cur = [], card
    while cur.parent and tab_of(cards[cur.parent]) == tab_of(card):
        cur = cards[cur.parent]
        chain.append('<a href="#%s">%s</a>' % (cur.id, html.escape(cur.title)))
    return " › ".join(reversed(chain))


# ---------------------------------------------------------------------------------------------
# Named things (Joe, 2026-11-30: "the 'lexicon' work ... should be reused here because otherwise we
# describe FUTON in generalities without actually referring to known things like '象' or 'Agency'";
# "it is entirely unclear from the FUTON page that substrate-2 *exists* or what it is").
LEXICON_VOCAB = os.path.join(HOME, "storage/lexicon/lexicon-vocab.json")
CENSUS = os.path.join(HOME, "storage/cascade-live/substrate2-census.json")
ALWAYS_NAMED = ["substrate-2", "xiang-elephant", "agency", "giraffe", "inbox-zero", "evidence-store", "cascade-live", "war-machine"]


EXTRA_SOURCES = []  # (label, path, kind, what) for files found at writing time


def _ago(seconds):
    m = int(seconds // 60)
    return "%d min" % m if m < 120 else "%d h" % (m // 60) if m < 96 * 60 else "%d days" % (m // 1440)


def _http(url, timeout=3):
    import urllib.request
    try:
        with urllib.request.urlopen(url, timeout=timeout) as r:
            return r.read().decode("utf-8", "replace")
    except (OSError, ValueError):
        return None


def _stamp_age(stamp):
    """Seconds since an ISO time such as 2026-11-30T02:22:15.05Z, or None."""
    import calendar
    m = re.match(r"(\d{4})-(\d\d)-(\d\d)T(\d\d):(\d\d):(\d\d)", str(stamp or ""))
    return time.time() - calendar.timegm(tuple(int(x) for x in m.groups()) + (0, 0, 0)) if m else None


def giraffe_runs():
    """[(epoch, directory)] of Giraffe's runs, newest first."""
    import calendar
    root, out = os.path.join(HOME, "storage/giraffe"), []
    try:
        names = os.listdir(root)
    except OSError:
        return out
    for n in names:
        m = re.match(r"(\d{4})(\d\d)(\d\d)T(\d\d)(\d\d)(\d\d)", n)
        if m and os.path.exists(os.path.join(root, n, "priority.edn")):
            out.append((calendar.timegm(tuple(int(x) for x in m.groups()) + (0, 0, 0)), os.path.join(root, n)))
    return sorted(out, reverse=True)


def live_probes():
    """{lexicon slug: what was seen of it when this page was written}. Joe, 2026-11-30: "in order to
    qualify as 'Cascade Live' we need to make it 'live' not a static .json dump". Each probe asks
    the running thing, or reads the newest thing it wrote; a thing with no probe gets none, and
    is listed as missing one."""
    seen = {}
    agents = _http("http://localhost:7070/api/alpha/agents")
    if agents is not None:
        try:
            roster = json.loads(agents)
            roster = roster.get("agents", roster)
            busy = sum(1 for v in roster.values() if isinstance(v, dict) and v.get("status") == "invoking")
            seen["agency"] = "answering; %d agents on its roster, %d at work" % (len(roster), busy)
        except (ValueError, AttributeError):
            seen["agency"] = "answering, but its roster could not be read"
    else:
        seen["agency"] = "NOT answering"
    jobs = _http("http://localhost:7070/api/alpha/invoke/jobs?limit=1")
    age = _stamp_age((re.search(r'"started-at":"([^"]+)"', jobs or "") or [None, None])[1])
    if age is not None:
        seen["invoke-job"] = seen["bell"] = "the newest job in Agency's ledger started %s ago" % _ago(age)
    ev = _http("http://localhost:7073/api/alpha/evidence?limit=1")
    age = _stamp_age((re.search(r':recorded-at "([^"]+)"', ev or "") or [None, None])[1])
    if ev is None:
        seen["evidence-store"] = seen["evidence-landscape"] = "the store is NOT answering"
    elif age is not None:
        seen["evidence-store"] = seen["evidence-landscape"] = "the newest entry was written %s ago" % _ago(age)
    try:
        turns = os.path.join(HOME, ".emacs-graph/session-turn-analysis")
        newest = max(os.path.getmtime(os.path.join(turns, f)) for f in os.listdir(turns))
        seen["xiang-elephant"] = seen["operator-turn"] = "the newest stored reading of an operator turn is %s old" % _ago(time.time() - newest)
    except (OSError, ValueError):
        pass
    runs = giraffe_runs()
    if runs:
        seen["giraffe"] = "its newest run is %s old" % _ago(time.time() - runs[0][0])
    try:
        traces = sorted(f for f in os.listdir(os.path.join(HOME, "code/futon2/data/wm-trace")) if f.startswith("wm-trace-"))
        day = re.search(r"\d{4}-\d\d-\d\d", traces[-1]).group(0)
        seen["war-machine"] = seen["wm-trace"] = "its newest trace file is dated %s (%s ago)" % (day, _ago(_stamp_age(day + "T00:00:00")))
    except (OSError, IndexError, AttributeError):
        pass
    try:
        env = open(os.path.join(HOME, "code/futon3c/scripts/dev-zone-env"), encoding="utf-8").read()
        m = re.search(r'FUTON3C_INBOX_ZERO_ENABLED="\$\{FUTON3C_INBOX_ZERO_ENABLED:-(\w+)\}"', env)
        if m:
            seen["inbox-zero"] = "the server's start-up file turns its sweeper %s by default (the running setting was not asked)" % (
                "on" if m.group(1) == "true" else "OFF")
    except OSError:
        pass
    census = census_now()
    age = _stamp_age(census.get("read-at"))
    if census.get("status") == "ok" and age is not None:
        seen["substrate-2"] = "answering; counted %s ago, at its record number %s" % (_ago(age), format(census.get("watermark", 0), ","))
    seen["cascade-live"] = "this page; written just now, and rewritten every five minutes"
    return seen


_CENSUS = {}


def census_now():
    """The count of what substrate-2 holds, asked of the store at this writing (about 0.1 s) and
    kept in memory. It is NOT written to the shared census file: this generator rewrote that file
    at each run, so anything checking the published page between runs saw a source that had
    changed under it (claude-14, 2026-11-30). When the store does not answer, the stored count
    is shown with its own, older, read time."""
    if not _CENSUS:
        try:
            import datetime
            import substrate2_census as sc
            with open(sc.REGISTRY, encoding="utf-8") as f:
                declared = sc.declared_types(f.read())
            now = datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds")
            _CENSUS.update(sc.summarise(sc.fetch_census(timeout=5), declared, now))
            _CENSUS["asked-now"] = True
        except Exception:  # noqa: BLE001 - any failure falls back to the stored count
            _CENSUS.update(G._read_json(CENSUS) or {"status": "unreadable"})
            EXTRA_SOURCES.append(("substrate2-census.json", CENSUS, "a count stored earlier (the store did not answer now)", "what substrate-2 holds"))
    return _CENSUS


def edn_read(text):
    """A small EDN reader, enough for the store's answers: maps, vectors, strings, keywords,
    numbers, booleans, nil. Keywords come back as strings without the colon. None when the text
    is not such a value."""
    toks = re.findall(r'"(?:[^"\\]|\\.)*"|[{}\[\]]|[^\s{}\[\],]+', text or "")
    pos = [0]

    def rd():
        t = toks[pos[0]]
        pos[0] += 1
        if t == "{":
            m = {}
            while toks[pos[0]] != "}":
                k = rd()
                m[tuple(k) if isinstance(k, list) else k] = rd()
            pos[0] += 1
            return m
        if t == "[":
            v = []
            while toks[pos[0]] != "]":
                v.append(rd())
            pos[0] += 1
            return v
        if t.startswith('"'):
            return json.loads(t)
        if t.startswith(":"):
            return t[1:]
        if t in ("nil", "true", "false"):
            return {"nil": None, "true": True, "false": False}[t]
        try:
            return int(t)
        except ValueError:
            return t
    try:
        return rd()
    except (IndexError, ValueError):
        return None


CASCADE_LINKS = {}  # of, enlarges, builds, as cascade_store read them
CASCADE_POPS = {}  # population id -> its card content
CASCADE_CAPS = {}  # capability id -> its card content, as cascade_store read it
CASCADE_SEEN = {}  # what cascade_store.cascade() said: read-at, watermark, counts, complete, how
OF_PENDING = []  # (card id, lexicon slug, kind): of-links drawn once the named-thing cards exist
STORE_SEEN = {}  # what the store said when asked: {"watermark": n, "asked": k, "answered": k}


def store_ask(edn, retries=4):
    """One read-only query; a stale index is asked again after half a second (the attestation
    index is rebuilt behind writes). None when the store does not give a usable answer."""
    STORE_SEEN["asked"] = STORE_SEEN.get("asked", 0) + 1
    for _ in range(retries):
        data = edn_read(store_query(edn))
        if isinstance(data, dict) and data.get("status") == "stale-index":
            time.sleep(0.5)
            continue
        if isinstance(data, dict) and data.get("status") == "ok":
            STORE_SEEN["answered"] = STORE_SEEN.get("answered", 0) + 1
            STORE_SEEN["watermark"] = max(STORE_SEEN.get("watermark", 0), data.get("watermark") or data.get("watermark/after") or 0)
            return data
        return None
    return None


LEXICON_CACHE = os.path.join(HOME, "storage/cascade-live/cache/lexicon-entries.json")
LEXICON_MAX_AGE = 1800
_LEX = {}


def store_lexicon_entry(slug):
    """The lexicon entry for a slug, from the store, kept for reuse. Each entry costs three
    questions (about a second), and entries change rarely, so an answer is kept in one file and
    asked for again only when it is over 30 minutes old (Joe, 2026-11-30: "use a system of
    caching so that it is efficient to load"). The outside checker does not use this cache: it
    asks the store itself, so an entry that changed inside the 30 minutes shows as a failure."""
    if not _LEX:
        try:
            _LEX.update(json.load(open(LEXICON_CACHE, encoding="utf-8")))
        except (OSError, ValueError):
            pass
        _LEX.setdefault("entries", {})
    hit = _LEX["entries"].get(slug)
    if hit and time.time() - hit.get("at", 0) < LEXICON_MAX_AGE and hit.get("content"):
        STORE_SEEN["reused"] = STORE_SEEN.get("reused", 0) + 1
        return hit["content"]
    content = _store_lexicon_entry(slug)
    if content:
        _LEX["entries"][slug] = {"at": time.time(), "content": content}
        try:
            os.makedirs(os.path.dirname(LEXICON_CACHE), exist_ok=True)
            tmp = "%s.%d" % (LEXICON_CACHE, os.getpid())
            json.dump(_LEX, open(tmp, "w", encoding="utf-8"), ensure_ascii=False)
            os.replace(tmp, LEXICON_CACHE)
        except OSError:
            pass
    return content


def _store_lexicon_entry(slug):
    """A lexicon entry as the store holds it now: the entity record by its slug, the attestations
    about it, and the content of the lexicon's own attestation (read path found by kimi-1,
    E-kimi-task-470, and checked against futon1b_server.clj). None when any step fails."""
    r = store_ask('{:query/type :records-by-field :type-revision [:lexicon/entity 1] :field :entity/slug :value "%s" :limit 2}' % slug)
    recs = (r or {}).get("records") or []
    if len(recs) != 1:
        return None
    r = store_ask('{:query/type :attestations :subject-id "%s" :limit 5}' % recs[0]["id"])
    ids = (r or {}).get("attestation-ids") or []
    if not ids:
        return None
    r = store_ask("{:query/type :records-by-ids :record-ids [%s]}" % " ".join('"%s"' % a for a in ids))
    for x in (r or {}).get("results") or []:
        rec = x.get("record") or {}
        if x.get("status") == "ok" and (rec.get("method") or {}).get("id") == "lexicon/entity-survey":
            return rec.get("content") or None
    return None


_FORM_PATTERNS = {}


def _form_pattern(form):
    """The form as a whole word, any case; compiled once."""
    pat = _FORM_PATTERNS.get(form)
    if pat is None:
        pat = _FORM_PATTERNS[form] = re.compile(r"(?<![\w-])%s(?![\w-])" % re.escape(form), flags=re.I)
    return pat


def build_things(cards, add, index):
    """A card for each lexicon entity the page's own text mentions, plus the few a reader of FUTON
    must meet. What each is, where it lives and how alive it is are the lexicon's, not retyped."""
    vocab = G._read_json(LEXICON_VOCAB) or {}
    entities, levels = vocab.get("entities") or {}, vocab.get("levels") or {}
    group = add(Card("things", "group", "What FUTON is made of: the named things", ENTRY, "",
                     "The systems and records this page refers to, by the names the people and agents "
                     "working on FUTON use. Each entry is the project lexicon's."))
    cards[ENTRY].contains.append("things")
    group.ins = [("each entry is read from the store (substrate-2), and an answer is kept for at most 30 minutes", "thing-substrate-2"),
                 ("which words on this page count as names is still decided from the lexicon's export file (%s), "
                  "because the store cannot list more than 200 of its entries" % str(vocab.get("generated", "undated"))[:10], None)]
    group.outs = [("each named thing, under Inside", None)]
    if not entities:
        group.outs = [Gap("the lexicon could not be read")]
        index["io"].append(("things", "the named things: the lexicon could not be read", "scripts/lexicon_vocab.py"))
        return
    forms = collections.defaultdict(list)
    for f in vocab.get("forms") or []:
        e = entities.get(f.get("entity")) or {}
        if e.get("level") is not None and not f.get("common") and len(f.get("form", "")) >= 3 or f.get("form") == "\u8c61":
            forms[f["entity"]].append(f["form"])
    used = collections.OrderedDict((slug, []) for slug in ALWAYS_NAMED if slug in entities)
    for card in list(cards.values()):
        if card.kind not in ("part", "capability", "step", "entry"):
            continue
        text = " ".join([card.title, card.does] + [n for n in card.notes if isinstance(n, str)])
        low = text.lower()
        for slug, fs in forms.items():
            # A plain-letter form can only match where it occurs as a substring, so the
            # word-boundary search runs for those alone (2026-12-05: 65,000 searches a
            # writing, 8 of its 9 CPU seconds, almost all of them certain misses).
            if any(_form_pattern(f).search(text) for f in fs if not f.isascii() or f.lower() in low):
                used.setdefault(slug, []).append(card.id)
    # A thing a capability on this page belongs to gets a card too, so that every "a capability
    # of" row is a link (Joe, 2026-11-30: futon1b had no link where substrate-2 had one).
    for cid_, slug, _kind in OF_PENDING:
        if slug in entities and cid_ not in used.setdefault(slug, []):
            used[slug].append(cid_)
    census = census_now()
    seen = live_probes()
    for slug, where in used.items():
        e = entities[slug]
        level = (levels.get(str(e.get("level"))) or {}).get("label")
        live = store_lexicon_entry(slug)
        if live and live.get("name") and live.get("what"):
            # The entry as the store holds it at this writing; nothing is taken from the export.
            words = " \u00b7 ".join(w for w in (live.get("status"), live.get("live")) if w)
            card = add(Card("thing-" + slug, "thing", live["name"], "things", "", public(live["what"]),
                            G.State(words, "substrate-2") if words else G.State(G.NOT_MEASURED, None)))
            card.from_store = True
            e = dict(e, path=live.get("where"))
        else:
            card = add(Card("thing-" + slug, "thing", e.get("name") or slug, "things", "", public(e.get("what") or ""),
                            G.State(level, LEXICON_VOCAB) if level else G.State(G.NOT_MEASURED, None)))
            card.notes.append(Gap("the store did not give this entry when the page was written; shown from the lexicon's export of %s" % str(vocab.get("generated"))[:10]))
            index["probe"].append((card.id, "%s: entry not read from the store" % card.title, "the store (futon1b :7073)"))
        group.contains.append(card.id)
        if seen.get(slug):
            card.notes.append("Seen when this page was written: " + seen[slug])
        else:
            card.notes.append(Gap("nothing asks this thing whether it is running; its state above is the lexicon's, last judged 2026-11-08"))
            index["probe"].append((card.id, "%s: no live probe" % card.title, "cascade_live_page.py live_probes: ask it, or read the newest thing it wrote"))
        if e.get("path"):
            card.folds.append(("Where it lives", e["path"]))
            # a path may be a file, or a directory followed by a pattern ({a,b}.clj, *.clj)
            names = [re.sub(r"/[^/]*[{*].*$", "", n) for n in
                     re.findall(r"(?<![\w/.-])((?:futon\w*|p4ng|minus40)/[\w./{},*-]+)", e["path"])]
            names = [n.rstrip(".,") for n in names if "/" in n]
            card.src_named, card.src_found = len(names), sum(1 for n in names if os.path.exists(os.path.join(HOME, "code", n)))
        if slug == "substrate-2" and census.get("stored"):
            card.folds.append(("What is stored in it (counted %s)" % census.get("read-at"),
                               "\n".join("%s  %s" % (format(x.get("count", 0), ","), x.get("text", "")) for x in census["stored"])))
        card.ins = [pre("named on", cards[w].title, w) for w in where] or [("named here because a reader of FUTON meets it at once", None)]
        card.outs = [("its full entry is in the project lexicon (futon-lexicon.html), under " + slug, None)]
        for w in where:
            cards[w].named.append(card.id)


# ---------------------------------------------------------------------------------------------
# Beliefs (Joe, 2026-11-30: "I imagined that Cascade Live would provide a clear and up to date
# summary of *valid* beliefs about FUTON. But e.g. the first meaningful click-through ... doesn't
# necessarily tell me a clearly articulated belief. What does this even mean? 'Work with AI agents
# that leaves a record, and cannot mark its own homework.'").  A belief card states one claim in a
# full sentence, says what in FUTON it refers to, and lists the evidence for and against, each row
# from something read or measured when the page is written, or marked as one person's observation.
STORE = "http://localhost:7073/api/alpha/arxana/query"
MISSION_BENEFIT_INVARIANT = (
    "http://localhost:7070/api/alpha/cascade-live/invariants/missions-reach-benefits")
MISSION_BENEFIT_SEEN = {}
REVIEWS = os.path.join(HOME, "storage/cascade-live/page-reviews.json")
WR0 = os.path.join(HOME, "code/futon3/library/war-room/wr-0-organise-without-apparatus.flexiarg")


def store_query(edn):
    """The store's answer as text, or None when it does not answer in three seconds."""
    import urllib.request
    try:
        req = urllib.request.Request(STORE, data=edn.encode(), headers={
            "Content-Type": "application/edn", "x-arxana-principal": "arxana-service"})
        with urllib.request.urlopen(req, timeout=3) as r:
            return r.read().decode("utf-8", "replace")
    except (OSError, ValueError):
        return None


def mission_benefit_certificate():
    """The JVM-owned invariant certificate, or None. This reader validates
    its presentation contract; it does not recalculate domain reachability."""
    import urllib.request
    try:
        with urllib.request.urlopen(MISSION_BENEFIT_INVARIANT, timeout=90) as r:
            cert = json.loads(r.read().decode("utf-8"))
    except (OSError, ValueError):
        return None
    if not isinstance(cert, dict) or cert.get("certificate/type") != "futon/invariant" \
            or cert.get("invariant/id") != "missions-reach-benefits":
        return None
    counts = cert.get("counts") or {}
    required = ("total", "direct", "through-one-hop", "reached", "unreached")
    if any(not isinstance(counts.get(k), int) or counts[k] < 0 for k in required):
        return None
    if counts["direct"] + counts["through-one-hop"] != counts["reached"] \
            or counts["reached"] + counts["unreached"] != counts["total"]:
        return None
    if len(cert.get("counterexamples") or []) != counts["unreached"]:
        return None
    MISSION_BENEFIT_SEEN.clear()
    MISSION_BENEFIT_SEEN.update(cert)
    return cert


def signed_commits(days=7):
    """(signed by an agent, not signed) among futon3c commits of the last days, or None."""
    import subprocess
    try:
        out = subprocess.run(["git", "-C", os.path.join(HOME, "code/futon3c"), "log", "--since=%d.days" % days,
                              "--format=%H|%(trailers:key=Agent-Id,valueonly,separator=%x20)"],
                             capture_output=True, text=True, timeout=20)
    except (OSError, subprocess.SubprocessError):
        return None
    if out.returncode:
        return None
    rows = [l.split("|", 1) for l in out.stdout.splitlines() if "|" in l]
    signed = sum(1 for _h, who in rows if who.strip())
    return signed, len(rows) - signed


def build_beliefs(cards, add, index, boxes):
    import subprocess
    group = add(Card("beliefs", "group", "What we believe about FUTON, and the evidence", ENTRY, "",
                     "Each card states one claim in a full sentence, says what in FUTON it refers to, and "
                     "lists the evidence for and against. A row of evidence is a count or reading taken when "
                     "this page is written, or a line quoted from a dated document. A label someone typed, a "
                     "description of how things are meant to work, and a conclusion are not evidence and are "
                     "not listed as such. A claim's state is worked out from its rows: Working when there is "
                     "evidence for and none against, Partly when there is both, Not yet when there is none for."))
    cards[ENTRY].contains.insert(0, "beliefs")
    group.ins = [("each row of evidence is counted or read when the page is written, or quoted from a dated document", None)]
    group.outs = [("every row of evidence against is listed under what is missing", None)]
    hpath = os.path.join(G.GRAMMAR, "harness-map.json")
    census = census_now()
    stored = {x.get("what"): x.get("count") for x in census.get("stored") or []}

    def status(node):
        return STATUS_WORD.get((boxes.get(node) or {}).get("status"))

    def state(nodes_):
        marks = [status(n) for n in nodes_]
        if not all(marks):
            return G.State(G.NOT_MEASURED, None)
        return G.State("Working" if all(m == "Working" for m in marks) else "Not yet" if all(m == "Not yet" for m in marks) else "Partly", hpath)

    def link(cid):
        return cid if cid in cards else None

    def belief(key, claim, means, source, refers, rows_for, rows_against, shows, reported=()):
        # The state is worked out from the rows, never read from a label (Joe, 2026-11-30: "it is
        # marked Partly, not Working" is not evidence "outside of Wonderland").
        word = "Not yet" if not rows_for else "Partly" if rows_against else "Working"
        card = add(Card("belief-" + key, "belief", claim, "beliefs", "", means, G.State(word, source)))
        group.contains.append(card.id)
        card.sections = [("Evidence for", [(t, link(c)) for t, c in rows_for] or [("none measured", None)]),
                         ("Evidence against", [(t, link(c)) for t, c in rows_against] or [("none measured", None)])]
        if reported:
            card.sections.append(("Reported, not checked (not counted as evidence)", [(t, link(c)) for t, c in reported]))
        card.ins = [pre("refers to", cards[c].title if c in cards else c, link(c)) for c in refers]
        card.outs = [r if isinstance(r, list) else (r[0], link(r[1])) for r in shows]
        for t, _c in rows_against:
            index["against"].append((card.id, "%s \u2014 against: %s" % (claim, t), "fix what the row describes, or correct the claim"))
        return card

    # 1. "leaves a record"
    commits = signed_commits()
    for_rows = []
    if stored.get("attestations"):
        for_rows.append(("substrate-2 held %s attestations and %s mentions of work items in operator turns when last counted (%s)" % (
            format(stored["attestations"], ","), format(stored.get("operator-turn mentions", 0), ","), census.get("read-at")), "thing-substrate-2"))
    against = []
    reported = [("a turn an agent starts inside its own session, not from a bell, is not in Agency's job ledger "
                 "(claude-27, 2026-11-30; no count has been made)", "thing-invoke-job")]
    if commits:
        for_rows.append(("%d of the %d commits to futon3c in the last 7 days name the agent and job that made them" % (
            commits[0], sum(commits)), None))
        if commits[1]:
            against.append(("%d commits to futon3c in the last 7 days name no agent (commits made by a person at a terminal are unsigned by design)" % commits[1], None))
    belief("record", "What people and agents do in FUTON is recorded.",
           "This is what \u201cleaves a record\u201d means. A request to an agent is a job in Agency's ledger; what an "
           "agent did and why goes to the evidence store; each operator turn is read and stored by \u8c61; code "
           "changes are git commits that name the agent and job; and substrate-2 holds the items, benefits and the "
           "links between them.",
           "substrate-2", ["thing-invoke-job", "thing-evidence-store", "thing-xiang-elephant", "thing-substrate-2", "part-TRACE", "part-R2"],
           for_rows, against, [pre("the step it belongs to", "Notice", "step-PERCEIVE"), pre("the step that writes the record", "Act", "step-ACT")],
           reported=reported)

    # 2. "cannot mark its own homework"
    reviews = (G._read_json(REVIEWS) or {}).get("reviews") or []
    try:
        wr0 = open(WR0, encoding="utf-8").read()
    except OSError:
        wr0 = ""
    against = []
    # This page's own generator: commits to it since someone other than its author last read it.
    EXTRA_SOURCES.append(("page-reviews.json", REVIEWS, "written by the reader after each outside read",
                          "who read this page's programs, at which commit, under which Agency job"))
    gen_reads = [r for r in reviews if r.get("commit") and
                 (str(r.get("read", "")).startswith("cascade-live.html") or "cascade_live_page.py" in str(r.get("read", "")))]
    if gen_reads:
        last = gen_reads[-1]
        try:
            n_since = int(subprocess.run(["git", "-C", os.path.join(HOME, "code/futon3c"), "rev-list", "--count",
                                          "%s..HEAD" % last["commit"], "--", "scripts/cascade_live_page.py"],
                                         capture_output=True, text=True, timeout=20).stdout.strip() or 0)
        except (OSError, ValueError, subprocess.SubprocessError):
            n_since = 0
        if n_since:
            against.append(("the program that writes this page has had %d commit%s since someone other than its author last read it "
                            "(%s, at commit %s, %s); what those commits put on the page is on its author's word"
                            % (n_since, "" if n_since == 1 else "s", last.get("by"), last["commit"], last.get("at")), None))
    if "lost property (c) in four places at once" in re.sub(r"\s+", " ", wr0):
        against.append(("a dated document says it has failed before: the ruling that states this property (WR-0, recorded 2026-08-22) "
                        "says it was written down only after the stack \u201chad already lost property (c) in four places at once\u201d", None))
    belief("outside", "No piece of work counts as done on the word of whoever did it.",
           "This is what \u201ccannot mark its own homework\u201d means. It is about every result, not only missions: "
           "code is reviewed by an agent that did not write it, a test run is kept as a warrant anyone can check, "
           "and a claim is checked by a different method from the one that produced it.",
           REVIEWS, ["part-R9", "cap-K4", "band-assurance"],
           [("%d reads of this page or its programs by someone other than their author are on file, each with the Agency job "
             "that ran it; the page's checking programs count only from the commit such a read covered" % len(reviews), None)] if reviews else [],
           against, [pre("the promise it stands behind", "No marking its own work", "band-assurance")])

    # 3. the lexicon
    vocab = G._read_json(LEXICON_VOCAB) or {}
    things = [c for c in cards.values() if c.kind == "thing"]
    listing = store_query("{:query/type :records-by-type :type-revision [:lexicon/entity 1] :limit 400}")
    found = [c for c in things if c.from_store] if listing is not None else None
    n_store = sum(1 for c in things if c.from_store)
    for_rows0 = [("%d of the %d named-thing cards show the entry as the store held it when this page was written (name, description, where it lives, status)"
                  % (n_store, len(things)), "things")]
    for_rows = for_rows0 + [("all %d named things on this page are entries in the lexicon's export (%d entries, generated %s)" % (
        len(things), sum(1 for k in (vocab.get("entities") or {}) if not k.startswith("pending:")), vocab.get("generated")), "things")]
    for_rows = for_rows if n_store else for_rows[1:]
    against = [("the lexicon's export is from %s, and its liveness levels are from a graph drawn on 2026-11-08" % str(vocab.get("generated"))[:10], "things")]
    if found is None:
        against.append(("the store did not answer when this page was written, so whether it holds these entries was not checked", None))
    else:
        for_rows.append(("%d of %d are found in the store when asked for by name" % (len(found), len(things)), "thing-substrate-2"))
        missing = [c.title for c in things if c not in found]
        if missing:
            against.append(("not found in the store by name: " + ", ".join(missing), None))
        n_list, n_census = listing.count(":entity/slug"), (census.get("raw") or {}).get("lexicon/entity 1")
        if ":truncated? true" in listing:
            against.append(("asked to list all its lexicon entries, the store returns %d and says the list is cut short; "
                            "a lookup that works from that list misses the rest" % n_list, "thing-substrate-2"))
    named, there = sum(c.src_named for c in things), sum(c.src_found for c in things)
    no_src = [c.title for c in things if not c.src_named]
    if named:
        for_rows.append(("their entries name %d source files by path, and %d of those files exist" % (named, there), "things"))
        if there < named:
            against.append(("%d source files named by lexicon entries do not exist at the path given" % (named - there), "things"))
    if no_src:
        against.append(("no source file is named by the entry for: " + ", ".join(no_src), "things"))
    against.append(("the entries point at source files only as text; none is a link, and nothing shows the definition itself", "things"))
    belief("lexicon", "substrate-2 defines FUTON's key features in an easy-to-read lexicon, and links each to the source code that defines it in full.",
           "Joe's wording of the invariant, 2026-11-30. Every named thing on this page should have one lexicon entry saying "
           "what it is, findable in the store, and leading to the code that gives its full definition.",
           LEXICON_VOCAB, ["things", "thing-substrate-2"],
           for_rows, against, [("the list of named things", "things")])
    build_priorities(cards, add, index, boxes, belief)


def build_priorities(cards, add, index, boxes, belief_card):
    """What Giraffe says should be worked on, and whether that is current. Joe, 2026-11-30: there is
    no "obvious reading of priority from Giraffe nor any obvious guarantee 'priorities are always
    and continuously up to date' (which is something I keep insisting on even though I keep seeing
    reports of a 30 minute cron job)"."""
    runs = giraffe_runs()
    backlog = cards.get("backlog")
    if not runs or not backlog:
        if backlog:
            backlog.notes.append(Gap("Giraffe's order of work could not be read"))
        return
    when, path = runs[0]
    ppath = os.path.join(path, "priority.edn")
    EXTRA_SOURCES.append(("priority.edn (Giraffe's newest run)", ppath, "generated by Giraffe", "the order of work and its focus bands"))
    text = open(ppath, encoding="utf-8").read()
    rows = [(int(r), band, target) for r, band, target in
            re.findall(r":pass-rank (\d+),\s*:priority-band :([\w-]+),.*?:target :([^\s}]+)\}", text, flags=re.S)]
    bands = collections.Counter(b for _r, b, _t in rows)
    focus = [t for _r, b, t in rows if b == "focus"]
    nxt = [t for _r, _b, t in sorted(rows)[:5]]
    backlog.sections.append(("Priority, as Giraffe's newest run gives it (%s ago)" % _ago(time.time() - when), [
        ("in focus: " + (", ".join(focus) or "nothing"), None),
        ("first by Giraffe's order (ready, then by what each unblocks): " + ", ".join(nxt), None),
        ("%d of %d items have no priority band, because nothing relates them to the focus" % (bands.get("unknown", 0), len(rows)), None)]))
    import glob
    changed = [p for pat in ("holes/missions/*.md", "holes/excursions/*.md", "holes/*.md", "holes/tickets/*.md")
               for p in glob.glob(os.path.join(HOME, "code/futon*", pat)) if os.path.getmtime(p) > when]
    gaps = [runs[k][0] - runs[k + 1][0] for k in range(min(len(runs) - 1, 8))]
    last_day = sum(1 for t, _p in runs if time.time() - t < 86400)
    for_rows = [("Giraffe ran %d times in the last 24 hours; its newest run is %s old and ranks %d items" % (last_day, _ago(time.time() - when), len(rows)), "thing-giraffe")]
    if not changed:
        for_rows.append(("no mission, excursion or ticket file has changed since that run", "thing-giraffe"))
    against = [("%d mission, excursion or ticket files have changed since its newest run, %s ago" % (len(changed), _ago(time.time() - when)), "thing-giraffe") if changed else None,
               ("its last %d runs were between %s and %s apart" % (len(gaps) + 1, _ago(min(gaps)), _ago(max(gaps))), "thing-giraffe") if gaps else None,
               ("%d of %d items have no priority band" % (bands.get("unknown", 0), len(rows)), "backlog")]
    belief_card("priority", "Priorities are always and continuously up to date.",
                "Joe's wording, 2026-11-30. The order in which work should be taken up is Giraffe's: it reads every mission, "
                "excursion and ticket, works out which are ready, and ranks them. The claim is that this order reflects the "
                "items as they are now, not as they were at some earlier run.",
                ppath, ["thing-giraffe", "backlog", "part-R10"],
                for_rows, [a for a in against if a], [pre("the step it serves", "Choose", "step-SELECT")])


R1_URL = "http://localhost:7070/api/alpha/cascade-live/r1"
# How the gap index words a gap that is not the plain "nothing recorded": gap text -> (what, how to fill).
GAP_INDEX = {t: ("R1: the War Machine did not answer", "GET /api/alpha/cascade-live/r1 on Agency")
             for t in ("the War Machine did not answer when asked for R1", "so no belief is shown")}
R1_SEEN = {}  # what the War Machine's R1 answered at this writing
R1_WAIT = 3  # seconds a writing waits for R1
R1_KEPT = os.path.expanduser("~/storage/cascade-live/cache/r1-answer.json")


def build_r1(cards, add, index):
    """What the War Machine believes about each capability of a population, read from its own
    answer (R1) and not recomputed here. Joe, 2026-11-30: the War Machine tab is a
    'pre-registration' of our beliefs about it, 'assuming that R1 = cascade-live'. The numbers
    come from a likelihood table whose rows are all placeholders, and the card says so."""
    card = add(Card("wm-r1", "wm", "What it believes the work is for (R1)", WM, "R1",
                    "The War Machine's own account, asked for when this page was written: for each thing a "
                    "population could do, how likely it holds that this is already so. It reads the same "
                    "records this page is written from. When it picks work, an item counts for more if "
                    "something it serves is probably not yet so."))
    cards[WM].contains.append(card.id)
    # The War Machine keeps its R1 answer and works it out again when its records change, which
    # took 12 to 13 s on 2026-12-05. A writing waits R1_WAIT for it; past that it shows the last
    # answer it was given and says when that was. A kept answer is never shown without its time.
    text = _http(R1_URL, timeout=R1_WAIT)
    try:
        d = json.loads(text) if text else None
    except ValueError:
        d = None
    kept_at = None
    if d and d.get("status") == "ok" and isinstance(d.get("benefits"), dict):
        try:
            os.makedirs(os.path.dirname(R1_KEPT), exist_ok=True)
            tmp = "%s.%d" % (R1_KEPT, os.getpid())
            json.dump({"at": time.strftime("%Y-%m-%dT%H:%MZ", time.gmtime()), "answer": d}, open(tmp, "w"))
            os.replace(tmp, R1_KEPT)
        except OSError:
            pass
    else:
        try:
            kept = json.load(open(R1_KEPT))
            if isinstance((kept.get("answer") or {}).get("benefits"), dict) and kept.get("at"):
                d, kept_at = kept["answer"], kept["at"]
        except (OSError, ValueError):
            pass
    if kept_at:
        card.notes.append("The War Machine was still working out its answer when this page was written (it was given "
                          "%d seconds). What is shown is the answer it gave at %s." % (R1_WAIT, kept_at))
    if not d or d.get("status") != "ok" or not isinstance(d.get("benefits"), dict):
        card.ins = [Gap("the War Machine did not answer when asked for R1")]
        card.outs = [Gap("so no belief is shown")]
        return
    R1_SEEN.update({"targets": len(d["benefits"]), "from": d.get("targets-from"), "hash": str(d.get("log-hash", ""))[:12]})
    card.ins = [("asked of the War Machine's own code (Agency, /api/alpha/cascade-live/r1); it read its links and "
                 "witnesses from the %s" % ("store" if d.get("targets-from") == "store" else "files"), "thing-agency" if "thing-agency" in cards else None)]
    card.outs = [[(PLAIN["SELECT"][0], "step-SELECT"), (": its choice of the next work", None)]]
    card.notes.append("Every number here comes from a table of how much each kind of record should count, and every row of "
                      "that table is a placeholder nobody has yet measured. Read the numbers as the shape of the belief, not its size.")
    card.notes.append("The War Machine's loop has been stopped since 2026-11-07, and no choice has yet been made with these beliefs.")
    rows_run, rows_ben, rows_tc = [], [], []
    for cid_, b in sorted(d["benefits"].items()):
        target = ("run-" + cid_[2:]) if cid_.startswith("R-") else ("tc-" if cid_.startswith("T") else "ben-") + cid_
        if target not in cards:
            continue
        m = b.get("marginals") or {}
        cap = ((m.get("avail") or {}).get("capability") or {}).get("ratio", "?")
        habit = ((m.get("habit") or {}).get("true") or {}).get("ratio", "?")
        reach = m.get("reach") or {}
        n = len(b.get("used") or [])
        evidence = ": already so with chance %s, from %s" % (
            cap, "%d record%s" % (n, "" if n == 1 else "s") if n else "no records")
        line = [(cards[target].title, target), (Pre(evidence), None)]
        (rows_run if cid_.startswith("R-") else rows_tc if cid_.startswith("T") else rows_ben).append(line)
        cards[target].sections.append(("What the War Machine believes about this (R1)", [
            ("that it is already so: %s; that it is in regular use: %s; that it has reached someone: seen once %s, realised %s"
             % (cap, habit, (reach.get("witness") or {}).get("ratio", "?"), (reach.get("realised") or {}).get("ratio", "?")), "wm-r1"),
            ("from %s; the weights behind these numbers are placeholders" % ("%d record%s it read" % (n, "" if n == 1 else "s") if n else "no records: this is where it starts before any evidence"), None)]))
    card.sections.append(("For the people who run the stack", rows_run))
    card.sections.append(("For the populations the work is meant for", rows_ben))
    if rows_tc:
        card.sections.append(("For Triangle Cubed's people (tentative statements)", rows_tc))


def build_backlog(cards, add, index, redges):
    """Does every open work item reach something a population could do? (Joe, 2026-11-30: "'every
    part of the backlog is linked to an identified benefit' isn't yet clear to me".) The links are
    the store's: an item reaches a capability of a population when a builds link goes straight to
    one, or to a capability that enlarges one (one step, plus links only: the same rule the War
    Machine's R1 uses). Which items are open, and the reason recorded for an item nobody linked,
    still come from relation.json."""
    cert = mission_benefit_certificate()
    if not cert:
        card = add(Card("backlog", "group", "The backlog", "step-SELECT", "",
                        "The work that could be chosen next. The JVM invariant certificate could not be read, "
                        "so this page does not guess whether missions reach benefits.",
                        G.State(G.NOT_MEASURED, None)))
        cards["step-SELECT"].contains.append("backlog")
        card.ins = [("the JVM invariant certificate was unavailable or malformed", None)]
        gap = Gap("mission-to-benefit status unavailable")
        card.outs = [gap]
        index["io"].append((card.id, gap.text, "restore the serving JVM certificate endpoint"))
        index["backlog"].append(("backlog", "the mission-to-benefit invariant could not be read",
                                 "restore the serving JVM certificate endpoint"))
        return
    counts = cert["counts"]
    total, n_none = counts["total"], counts["unreached"]
    label = {"satisfied": "Satisfied", "partial": "Partial", "unsatisfied": "Unsatisfied",
             "unknown": "Unknown"}.get(cert.get("invariant/status"), "Unknown")
    source = MISSION_BENEFIT_INVARIANT
    card = add(Card("backlog", "group", "The backlog: %d open work items" % total, "step-SELECT", "",
                    "The work that could be chosen next. The JVM checks whether every item reaches something a "
                    "population could do: %d of %d currently do." % (counts["reached"], total),
                    G.State("%s: %d/%d" % (label, counts["reached"], total), source)))
    cards["step-SELECT"].contains.append("backlog")
    card.ins = [("one JVM invariant certificate: %s" % cert.get("certificate/id"), None),
                ("the JVM reads the store links and the declared open-item population", None)]
    card.outs = [("%d build something a population could do, directly" % counts["direct"], "step-EVALUATE"),
                 ("%d build a capability that enlarges one" % counts["through-one-hop"], None),
                 ("%d reach none; each is listed below with the reason" % n_none, None)]
    none = collections.defaultdict(list)
    for row in cert.get("counterexamples") or []:
        absence = row.get("absence") or {}
        why = (("builds %s, which is not recorded as enlarging a population capability" %
                ", ".join(absence.get("capabilities") or []))
               if absence.get("reason") == "capability-without-population"
               else "no builds link")
        none[why].append(str(row.get("item/id")))
    for why, names in sorted(none.items(), key=lambda kv: -len(kv[1])):
        card.folds.append(("%d: %s" % (len(names), why), ", ".join(names)))
        index["backlog"].append(("backlog", "%d open items: %s" % (len(names), why),
                                 "a builds link in the store that reaches a population capability; or retire the item"))


TAB_NAME = {"wm": "War Machine", "futon": "FUTON", "tc": "Triangle Cubed"}


def tab_of(card):
    return "wm" if card.kind in ("wm", "term") else "tc" if card.kind == "org" else "futon"


def render_card(card, cards):
    state = G._state(card.state, False) if card.state else ""
    tag = ' <span class="tag">%s</span>' % html.escape(card.tag) if card.tag else ""
    # Up never leaves the tab: the top card of a tab goes up to the tab's own top screen. (Found by
    # the browser walk: the War Machine's top card went up to FUTON, so going up from any War
    # Machine card ended on another tab.)
    up = cards[card.parent] if card.parent and tab_of(cards[card.parent]) == tab_of(card) else None
    way = ('<a class="up" href="#%s">\u2191 Up: %s</a>' % (up.id, html.escape(up.title)) if up
           else '<a class="up" href="#p-%s">\u2191 Up: the %s tab</a>' % (tab_of(card), html.escape(TAB_NAME[tab_of(card)])))
    # Siblings: cards with the same parent on the same tab, in the page's own order. Prev and Next
    # let you walk one room (the terms, the parts of a step) without going Up and down again.
    sibs = [c for c in cards.values() if c.parent == card.parent and tab_of(c) == tab_of(card)]
    here = next((i for i, c in enumerate(sibs) if c.id == card.id), None)
    if here is not None and len(sibs) > 1:
        prevl = ('<a class="pn" href="#%s">\u2190 %s</a>' % (sibs[here - 1].id, html.escape(sibs[here - 1].title))) if here > 0 else ""
        nextl = ('<a class="pn" href="#%s">%s \u2192</a>' % (sibs[here + 1].id, html.escape(sibs[here + 1].title))) if here < len(sibs) - 1 else ""
        way += ' <span class="siblings">%s%s%s</span>' % (prevl, " \u00b7 " if prevl and nextl else "", nextl)
    parts = ['<article class="card k-%s" id="%s">%s' % (
                 card.kind, card.id,
                 "".join('<span class="address-alias" id="%s"></span>' % html.escape(alias, quote=True)
                         for alias in card.aliases)),
             '<p class="way">%s <span class="hint">Back: your browser\'s back button.%s</span></p>' % (
                 way, " Down: the links under Inside." if card.contains else ""),
             '<p class="crumb">%s <span class="kind">%s</span></p>' % (_crumb(card, cards), KIND_WORD[card.kind]),
             "<h3>%s%s%s</h3>" % (html.escape(card.title), tag, state)]
    if card.does:
        parts.append('<p class="does">%s</p>' % link_ids(card.does, cards))
    if card.reader_contract:
        rc = card.reader_contract
        parts.append('<dl class="reader-contract" data-reader-contract="wm-hazel-room">%s</dl>' % "".join(
            '<div data-reader-field="%s"><dt>%s</dt><dd>%s</dd></div>' %
            (key, label, html.escape(rc[key])) for key, label in (
                ("question", "Question"), ("significance", "Why it matters"),
                ("completion", "Complete when"), ("current", "Current reading"),
                ("source", "Source identity"))))
    for note in card.notes:
        if isinstance(note, TypedHole):
            parts.append('<dl class="typed-hole" data-typed-hole><div data-hole-field="want"><dt>What is missing</dt><dd>%s</dd></div>'
                         '<div data-hole-field="have"><dt>What we have</dt><dd>%s</dd></div>'
                         '<div data-hole-field="discharge"><dt>Resolved when</dt><dd>%s</dd></div></dl>' %
                         tuple(html.escape(x) for x in (note.want, note.have, note.discharge)))
        elif isinstance(note, Gap):
            parts.append('<p class="gapmark">[gap: %s]</p>' % html.escape(note.text))
        else:
            parts.append('<p class="noteline">%s</p>' % html.escape(note))
    for label, rows in card.sections:
        if rows and all(isinstance(r, Code) for r in rows):
            parts.append('<div class="ev"><b>%s</b>%s</div>' % (html.escape(label), "".join(
                '<pre class="lean">%s</pre>' % html.escape(r, quote=False) for r in rows)))
            continue
        parts.append('<div class="ev"><b>%s</b>%s</div>' % (html.escape(label), _rows(rows, cards, card.row_ids)))
    if card.extra_html:
        parts.append(card.extra_html)
    for summary, text in card.folds:
        parts.append('<details class="fold"><summary>%s</summary><p>%s</p></details>' % (
            html.escape(summary), html.escape(text, quote=False) if text
            else '<span class="gapmark">[gap: the declaration has no comment]</span>'))
    parts.append('<div class="io"><div><b>In</b>%s</div><div><b>Out</b>%s</div></div>'
                 % (_rows(card.ins, cards, card.row_ids), _rows(card.outs, cards, card.row_ids)))
    if card.contains:
        parts.append('<p class="contains"><b>Inside</b> %s</p>' % " · ".join(
            '<a href="#%s">%s</a>' % (cid, html.escape(cards[cid].title)) for cid in card.contains))
    if card.named:
        parts.append('<p class="named"><b>Named things here</b> %s</p>' % " \u00b7 ".join(
            '<a href="#%s">%s</a>' % (cid, html.escape(cards[cid].title)) for cid in card.named))
    parts.append("</article>")
    return "".join(parts)


CSS = """
main { max-width:52rem; }
.detail { margin-top:2.2rem; border-top:1px solid var(--line); padding-top:.6rem; }
.detail h2 { font:600 1.05rem/1.3 system-ui, sans-serif; margin:1.6rem 0 .3rem; }
.detail .lead { color:var(--dim); font-size:.95rem; }
.card { border:1px solid var(--line); border-radius:6px; background:#fff; padding:.5rem .8rem .6rem; margin:.6rem 0; scroll-margin-top:6rem; }
.card:target { border-color:var(--accent); box-shadow:0 0 0 2px #f1dcc0; }
.card h3 { font-size:1.08rem; margin:.1rem 0 .25rem; }
.crumb { font:12px/1.3 system-ui, sans-serif; color:var(--dim); margin:0; }
.crumb a { color:var(--dim); } .kind { float:right; text-transform:uppercase; letter-spacing:.06em; font-size:11px; }
.tag { font:11px/1 ui-monospace, monospace; color:#999; margin-left:.3rem; }
.does { margin:.1rem 0 .35rem; } .noteline { font-size:.9rem; color:var(--dim); margin:.1rem 0; }
.reader-contract { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:.55rem .8rem; margin:.65rem 0; }
.reader-contract div { border-left:3px solid #d5c4aa; padding:.15rem .5rem; }
.reader-contract div[data-reader-field="current"] { border-left-color:#a33; background:#fff8f5; }
.reader-contract dt { font:600 11px/1.2 system-ui,sans-serif; letter-spacing:.07em; text-transform:uppercase; color:var(--accent); }
.reader-contract dd { margin:.15rem 0 0; font-size:.92rem; }
.reader-contract dd, .io li { overflow-wrap:anywhere; }
.typed-hole { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:.45rem; margin:.65rem 0; padding:.55rem; border:1px solid #d9b46a; background:#fffaf0; }
.typed-hole div { padding:0 .35rem; }
.typed-hole dt { font:600 11px/1.2 system-ui,sans-serif; letter-spacing:.07em; text-transform:uppercase; color:#795400; }
.typed-hole dd { margin:.15rem 0 0; font-size:.88rem; overflow-wrap:anywhere; }
.io { display:grid; grid-template-columns:1fr 1fr; gap:.2rem 1.2rem; font-size:.92rem; }
.io b, .contains b { font:600 11px/1.2 system-ui, sans-serif; letter-spacing:.07em; text-transform:uppercase; color:var(--accent); }
.io ul { margin:.1rem 0 .2rem; padding-left:1.05rem; } .io li { margin:.1rem 0; }
.contains { font-size:.92rem; margin:.35rem 0 0; }
.gapmark { color:#a33; font-style:italic; }
.capacity-herd { border:1px solid var(--line); border-radius:8px; padding:.5rem .7rem; margin:.6rem 0; background:#fbfcff; }
.capacity-herd h4 { margin:.1rem 0 .4rem; }.herd-controls { display:flex; flex-wrap:wrap; gap:.3rem; }
.herd-controls button { border:1px solid #778; border-radius:1rem; background:white; padding:.2rem .65rem; cursor:pointer; }
.herd-controls button[aria-pressed="true"] { background:#243b64; color:white; }.herd-lanes { display:grid; grid-template-columns:repeat(4,1fr); gap:.25rem; font-size:.78rem; text-align:center; margin:.45rem 0; }
.herd-lanes span { border:1px solid #bbc3d2; border-radius:4px; padding:.2rem; }.herd-story { list-style:none; padding:0; margin:.2rem 0; }
.herd-edge { display:flex; gap:.55rem; margin:.3rem 0; align-items:flex-start; }.herd-edge .edge-mark { font-weight:700; min-width:2rem; }
.herd-edge[hidden] { display:none !important; }
.herd-edge.prospective { border-left:2px dotted #555; padding-left:.4rem; }.herd-edge small { display:block; color:var(--dim); }
.herd-join { border:2px double #526b94; padding:.35rem; }.herd-summary { font-size:.88rem; }
.pagepromises { margin-top:2rem; border:1px solid var(--line); border-radius:8px; background:#f6f8fb; padding:.3rem .9rem .5rem; font-size:.92rem; }
.pagepromises ol { margin:.2rem 0 .3rem; padding-left:1.3rem; } .pagepromises li { margin:.1rem 0; }
.pagepromises table { border-collapse:collapse; font-size:.85rem; width:100%; } .pagepromises td, .pagepromises th { border-top:1px solid var(--line); padding:.15rem .4rem; text-align:left; vertical-align:top; }
.pagepromises summary { cursor:pointer; font:600 13px/1.6 system-ui, sans-serif; }
.state.kept { color:#1d6b2f; border-color:#9ccba6; } .state.partly { color:#8a5a00; border-color:#e3c770; } .state.broken, .bad { color:#b00020; border-color:#e0a0a8; font-weight:600; }
.gapindex { margin-top:1.6rem; border:2px solid #d9b46a; border-radius:8px; background:#fffaf0; padding:.5rem .9rem .7rem; }
.gapindex h2 { font:600 1.15rem/1.3 system-ui, sans-serif; margin:.2rem 0; }
.gapindex .lead { color:var(--dim); font-size:.92rem; margin:.1rem 0 .5rem; }
.tiles { display:grid; grid-template-columns:repeat(3, 1fr); gap:.4rem; margin-bottom:.5rem; }
.tile { display:block; border:1px solid var(--line); border-radius:6px; background:#fff; padding:.3rem .5rem; font:12px/1.3 system-ui, sans-serif; color:var(--fg); text-decoration:none; }
.tile b { display:block; font-size:1.25rem; color:#a33; }
.gapindex details { margin:.25rem 0; } .gapindex summary { cursor:pointer; font:600 14px/1.5 system-ui, sans-serif; }
.gapindex table { border-collapse:collapse; font-size:.88rem; margin:.2rem 0 .4rem; width:100%; }
.gapindex td, .gapindex th { border-top:1px solid var(--line); padding:.2rem .4rem; text-align:left; vertical-align:top; }
.gapindex td:last-child { color:var(--dim); width:42%; }
.card a { color:#234a7a; } .k-entry { border-width:2px; }
.cascade-overview { margin:1.6rem 0 2rem; padding:1rem; border:1px solid var(--line); border-radius:10px; background:#f7f8f4; }
.cascade-overview h2 { margin:.1rem 0 .35rem; font:650 1.35rem/1.2 system-ui,sans-serif; }.cascade-overview .eyebrow { margin:0; color:#48633e; font:600 11px/1.3 system-ui,sans-serif; text-transform:uppercase; letter-spacing:.09em; }
.cascade-overview-plot { overflow:hidden; margin:.8rem 0 .25rem; }.cascade-overview svg { display:block; width:100%; height:auto; }
.cascade-edge { fill:none; stroke:#8b927e; stroke-width:2; opacity:.72; }.cascade-edge:hover { stroke:#315f6b; stroke-width:3; opacity:1; }.cascade-overview marker path { fill:#8b927e; }
.cascade-node rect { fill:#fffdf7; stroke:#394c42; stroke-width:2; }.cascade-node:hover rect,.cascade-node:focus rect { fill:#eef6e9; stroke:#1f5663; stroke-width:3; }.cascade-node text { fill:#17221c; font:600 14px/1.2 system-ui,sans-serif; text-anchor:middle; pointer-events:none; }.cascade-node.fit-tentative rect { stroke-dasharray:6 4; }.cascade-node.fit-partial rect { stroke:#8a6500; }.cascade-node.fit-unmapped rect { fill:#f3f1ec; stroke:#9a3e3e; stroke-dasharray:3 4; }.cascade-node.fit-unmapped text { fill:#714040; }
.cascade-overview-key { font-size:.84rem; color:var(--dim); }.cascade-overview-key > span { display:inline-block; width:2.4rem; border-top:2px solid #8b927e; margin:0 .25rem .2rem 0; }.cascade-relation-ledger,.cascade-ui-ledger { font-size:.86rem; }.cascade-relation-ledger summary,.cascade-ui-ledger summary { cursor:pointer; font:600 13px/1.5 system-ui,sans-serif; }.cascade-relation-ledger li,.cascade-ui-ledger li { margin:.25rem 0; }.cascade-relation-ledger code,.cascade-ui-ledger code { color:#4d5e43; }
.cascade-fit { margin:1.6rem 0 2rem; padding:1rem; border:1px solid var(--line); border-radius:10px; background:#fbfaf6; }
.cascade-fit h2 { margin:.1rem 0 .35rem; font:650 1.35rem/1.2 system-ui,sans-serif; }
.cascade-fit .eyebrow { margin:0; color:var(--accent); font:600 11px/1.3 system-ui,sans-serif; text-transform:uppercase; letter-spacing:.09em; }
.cascade-fit .lead { max-width:46rem; }.double-square { position:relative; min-height:35rem; margin:1.2rem 0 .8rem; }
.square-layer { position:absolute; width:min(35rem,calc(100% - 2.4rem)); border:2px solid #26384a; background:#fff; box-shadow:0 3px 12px #25394c20; }
.square-layer h3 { margin:0; padding:.45rem .65rem; font:650 .88rem/1.2 system-ui,sans-serif; letter-spacing:.04em; text-transform:uppercase; }
.fit-square { top:0; left:0; border-color:#8b6c3e; background:#fffaf0; }.act-square { top:17rem; right:0; border-color:#345d71; background:#f6fbfd; }
.square-corners { display:grid; grid-template-columns:1fr 1fr; }.square-corners > div { min-height:6.2rem; padding:.65rem; border-top:1px solid currentColor; }
.square-corners > div:nth-child(odd) { border-right:1px solid currentColor; }.square-corners b { display:block; font:650 12px/1.2 system-ui,sans-serif; text-transform:uppercase; letter-spacing:.08em; }
.square-corners span { display:block; margin-top:.3rem; font-size:.92rem; line-height:1.35; }.fit-rows { display:grid; grid-template-columns:1fr 1fr; gap:.3rem .8rem; padding:0; list-style:none; }
.fit-rows li { margin:0; }.fit-rows a { display:block; padding:.4rem .5rem; border-left:3px solid #b69a69; background:#fff; text-decoration:none; }
.fit-rows b { display:block; font:650 11px/1.2 ui-monospace,monospace; color:#5f4825; }.fit-rows span { display:block; margin-top:.12rem; color:var(--fg); font-size:.88rem; }
.source-pin,.causal-boundary { font-size:.82rem; color:var(--dim); overflow-wrap:anywhere; }.source-pin code { font-size:.78rem; }
@media(max-width:700px) { .double-square { min-height:auto; }.square-layer { position:relative; inset:auto; width:auto; margin:.7rem 0; }.square-corners { grid-template-columns:1fr; }.square-corners > div:nth-child(odd) { border-right:0; }.fit-rows { grid-template-columns:1fr; } }
/* One thing at a time. A tab is shown when it, or something in it, is what the address points at;
   FUTON when the address points at nothing. Inside a tab: its top screen (and FUTON's index) by
   default; one card alone when a card is pointed at; the index alone when the index is. */
nav a { padding:.45rem .8rem; color:var(--dim); border:1px solid transparent; border-bottom:none; border-radius:5px 5px 0 0; text-decoration:none; }
section:target, section:has(:target) { display:block; }
main:not(:has(section:target)):not(:has(section :target)) #p-futon { display:block; }
main:has(#p-wm:target, #p-wm :target) nav a[href="#p-wm"], main:has(#p-tc:target, #p-tc :target) nav a[href="#p-tc"],
main:has(#p-futon:target, #p-futon :target) nav a[href="#p-futon"],
main:has(#cascade-live:target, #cascade-live :target) nav a[href="#cascade-live"],
main:not(:has(section:target)):not(:has(section :target)) nav a[href="#p-futon"]
  { color:var(--fg); border-color:var(--line); background:#fff; font-weight:600; }
.detail { display:none; margin-top:.8rem; border-top:none; padding-top:0; }
section:has(.detail :target) .detail { display:block; }
section:has(.detail :target) .top, section:has(.detail :target) .gapindex { display:none; }
section:has(.gapindex:target) .top, section:has(.gapindex :target) .top { display:none; }
.detail .card { display:none; } .detail .card:target, .detail .card:has(:target) { display:block; }
.way { font:13px/1.4 system-ui, sans-serif; margin:.1rem 0 .4rem; } .way .up { font-weight:600; text-decoration:none; }
.way .siblings { margin-left:.6rem; } .way .pn { color:var(--dim); text-decoration:none; } .way .pn:hover { color:var(--accent); }
.way .hint { color:var(--dim); margin-left:.6rem; }
.contains a { display:inline-block; }
.ev { font-size:.92rem; margin:.3rem 0; } .ev b { font:600 11px/1.2 system-ui, sans-serif; letter-spacing:.07em; text-transform:uppercase; color:var(--accent); }
.ev ul { margin:.1rem 0 .2rem; padding-left:1.05rem; } .ev li { margin:.15rem 0; } .k-belief h3 { font-size:1.15rem; }
.named { font-size:.92rem; margin:.35rem 0 0; } .named b { font:600 11px/1.2 system-ui, sans-serif; letter-spacing:.07em; text-transform:uppercase; color:var(--accent); }
/* The index is one line until it is what the address points at; then it is shown whole. */
.gapindex > * { display:none; } .gapindex > .gapline { display:block; margin:0; font:600 14px/1.5 system-ui, sans-serif; }
.gapindex:target > *, .gapindex:has(:target) > * { display:block; } .gapindex:target > .tiles, .gapindex:has(:target) > .tiles { display:grid; }
.gapindex:target > .gapline, .gapindex:has(:target) > .gapline { display:none; }
.gapindex { padding:.35rem .9rem; margin-top:1rem; }
.pagepromises > details > summary { font:13px/1.6 system-ui, sans-serif; } .pagepromises > details > summary b { font-weight:600; }
.pagepromises { margin-top:.7rem; padding:.2rem .9rem; }
/* The top screens are meant to fit one laptop screen (1366 x 768) with the two lines under them. */
main > header { margin-bottom:.1rem; } main > footer { margin-top:.9rem; } .top h1 { font-size:1.4rem; margin:.25rem 0 .35rem; }
.top p, .top ol { margin-top:.2rem; margin-bottom:.3rem; } .top .label { margin:.45rem 0 0; } .top li { margin:0; line-height:1.5; }
.top .promises p { margin:.05rem 0; } .top .links { margin-top:.4rem; } .top { line-height:1.5; } .gapindex:not(:target):not(:has(:target)) { margin-top:.6rem; }
.lean { font:12.5px/1.45 ui-monospace, 'DejaVu Sans Mono', monospace; background:#f6f4ee; border:1px solid var(--line); border-radius:4px; padding:.4rem .6rem; margin:.2rem 0 .4rem; overflow-x:auto; white-space:pre; }
.fold { font-size:.92rem; margin:.2rem 0; } .fold summary { cursor:pointer; color:#234a7a; } .fold p { margin:.2rem 0 .3rem 1rem; white-space:pre-wrap; }
@media (max-width:640px) { .io, .reader-contract, .typed-hole { grid-template-columns:1fr; } }
/* The map sits beside the text when the screen is wide enough for both; otherwise it is not shown. */
#map { display:none; }
#map:target { display:block; position:static; max-height:none; padding:1rem; outline:4px solid #d59a35; outline-offset:-4px; background:#fff8e9; }
#map-key:target,#page-promises:target,.card:target { outline:4px solid #d59a35; outline-offset:3px; scroll-margin-top:2rem; }
@media (min-width:1300px) {
  body { display:grid; grid-template-columns:minmax(0, 22rem) minmax(0, 54.4rem); justify-content:center; align-items:start; }
  main { margin:0; }
  #map { display:block; position:sticky; top:0; max-height:100vh; overflow:auto; box-sizing:border-box; padding:1.2rem 0 1rem 1.2rem;
         font:11px/1.25 system-ui, sans-serif; color:var(--dim); }
}
#map p { margin:0; } .mhead { font-weight:600; letter-spacing:.07em; text-transform:uppercase; color:var(--accent); margin-bottom:.3rem; }
#map-here { text-transform:none; letter-spacing:0; color:var(--fg); margin-left:.4rem; }
.mregion { border:1px solid var(--line); border-radius:6px; background:#fff; padding:.2rem .35rem .25rem; margin:.25rem 0; display:flex; flex-wrap:wrap; gap:.25rem; }
.mregion.here { border-color:var(--accent); }
.mtab { flex:0 0 100%; } .mtab a { color:var(--dim); text-decoration:none; } .mtab > a:first-child { font-weight:600; color:var(--fg); margin-right:.4rem; }
.mroom { border:1px solid var(--line); border-radius:4px; padding:.15rem .25rem .25rem; width:5.6rem; background:var(--bg); }
.mroom.here { border-color:var(--accent); background:#fbf1e2; }
.mroom.registry-branch .mcells { display:none; }
.mroom.registry-branch.here .mcells { display:flex; }
.mr { display:block; color:var(--fg); text-decoration:none; overflow:hidden; }
.mcells { display:flex; flex-wrap:wrap; gap:3px; margin-top:.15rem; }
.mc { display:inline-block; width:10px; height:10px; border:1px solid #b9b3a6; border-radius:2px; background:#fff; box-sizing:border-box; }
a.mc:hover, a.mr:hover, a.mroot:hover { outline:2px solid var(--accent); }
.mc.hasgap { border-color:#a33; background:linear-gradient(135deg, #fff 50%, #d98a8a 50%); }
.mr.hasgap::after, .mroot.hasgap::after { content:" \\25E2"; color:#a33; }
.mc.improving:not(.hasgap) { border-color:#a87800; background:linear-gradient(135deg, #fff 50%, #e8c65c 50%); }
.mr.improving:not(.hasgap)::after, .mroot.improving:not(.hasgap)::after { content:" \\25C6"; color:#a87800; }
.mc.clear { border-color:#2a7a3b; background:linear-gradient(135deg, #fff 50%, #8fc79b 50%); }
.mr.clear::after, .mroot.clear::after { content:" \\25E2"; color:#2a7a3b; }
.mc.here { background:var(--accent); border-color:var(--accent); }
.mc.hot { outline:3px solid #1f6feb; outline-offset:1px; background:#1f6feb; } .mr.hot, .mroot.hot { color:#1f6feb; text-decoration:underline; }
.mroom.hot, .mregion.hot { border-color:#1f6feb; }
.mr.here, .mroot.here { font-weight:700; color:var(--accent); }
.mkey { margin-top:.3rem; } .mkey .mc { vertical-align:-1px; margin:0 .15rem 0 .5rem; } .mkey .mc:first-child { margin-left:0; }
"""

SECTIONS = [("Beliefs", "belief"), ("Named things", "thing"), ("The steps", "step"), ("The parts of each step", "part"), ("What each step must be able to do", "capability"),
            ("The benefits the work is weighed against", "benefit"), ("What is not built", "group"), ("", "gap")]


def gap_history(index):
    """Append today's counts when they differ from the last row; return the rows (newest last)."""
    counts = [str(len(index[k])) for k in GAP_KINDS]
    rows = []
    try:
        rows = [line.rstrip("\n").split("\t") for line in open(HISTORY, encoding="utf-8")][1:]
    except OSError:
        pass
    if not rows or rows[-1][1:] != counts:
        rows.append([time.strftime("%Y-%m-%d %H:%M", time.gmtime())] + counts)
        os.makedirs(os.path.dirname(HISTORY), exist_ok=True)
        with open(HISTORY, "w", encoding="utf-8") as f:
            f.write("\t".join(["at"] + list(GAP_KINDS)) + "\n")
            f.writelines("\t".join(r) + "\n" for r in rows)
    return rows


def render_index(cards, index, history):
    total = sum(len(v) for v in index.values())
    out = ['<div class="gapindex" id="gap-index">',
           '<p class="gapline"><a href="#gap-index">What is missing, unconfirmed or not built: %d things, '
           "each with where it is and how to fill it \u25b8</a></p>" % total,
           "<h2>To fill in: %d</h2>" % total,
           '<p class="lead">Everything on this page that is missing, unconfirmed or not built, '
           "with where it is and how to fill it. Filling one removes its row.</p>",
           '<div class="tiles">%s</div>' % "".join(
               '<a class="tile" href="#gi-%s"><b>%d</b>%s</a>' % (k, len(index[k]), html.escape(GAP_KINDS[k]))
               for k in GAP_KINDS)]
    for k, rows in index.items():
        out.append('<details id="gi-%s"><summary>%s \u00b7 %d</summary><table>' % (k, html.escape(GAP_KINDS[k]), len(rows)))
        for target, what, how in rows:
            w = html.escape(what, quote=False)
            out.append("<tr><td>%s</td><td>%s</td></tr>" % (
                '<a href="#%s">%s</a>' % (target, w) if target else w, html.escape(how, quote=False)))
        out.append("</table></details>")
    if len(history) > 1:
        out.append('<details><summary>Counts over time</summary><table><tr><th>at (UTC)</th>%s</tr>%s</table></details>' % (
            "".join("<th>%s</th>" % html.escape(GAP_KINDS[k]) for k in GAP_KINDS),
            "".join("<tr>%s</tr>" % "".join("<td>%s</td>" % html.escape(c) for c in r) for r in history[-12:])))
    out.append("</div>")
    return "".join(out)


def check_index(cards, index):
    """Every marked gap on a card is in the index, and every index link lands on a card."""
    fails = ["the index links to %s, which is not on the page" % t
             for rows in index.values() for t, _w, _h in rows if t and t not in cards]
    on_cards = sum(1 for c in cards.values() for r in c.ins + c.outs if isinstance(r, Gap))
    if on_cards != len(index["io"]):
        fails.append("%d marked gaps on cards but %d in the index" % (on_cards, len(index["io"])))
    return fails


def render_wm(cards):
    return '<div class="detail">%s</div>' % "".join(render_card(c, cards) for c in cards.values() if c.kind in ("wm", "term"))


def render_org(cards):
    return '<div class="detail">%s</div>' % "".join(render_card(c, cards) for c in cards.values() if c.kind == "org")


def render_detail(cards, facts):
    """Every FUTON card. Only the one a link points at is shown (see CSS): a reader sees one card,
    its way up, and its links down."""
    order = [cards[ENTRY]] + [c for _title, kind in SECTIONS for c in cards.values() if c.kind == kind]
    return '<div class="detail">%s</div>' % "".join(render_card(c, cards) for c in order)


def cascade_fit_authority():
    """The declared pattern composition and its sources, pinned by content."""
    with open(CASCADE_COMPOSITION, encoding="utf-8") as source_file:
        composition = json.load(source_file)
    if composition.get("schema") != "cascade-live/pattern-composition-v1":
        raise ValueError("unexpected Cascade Live composition schema")
    nodes = composition.get("nodes") or []
    edges = composition.get("edges") or []
    ids = {node.get("id") for node in nodes}
    if len(ids) != len(nodes) or composition.get("entry") not in ids:
        raise ValueError("Cascade Live composition has duplicate nodes or no declared entry")
    if any(edge.get("from") not in ids or edge.get("to") not in ids or
           not edge.get("relation") or not edge.get("because") for edge in edges):
        raise ValueError("Cascade Live composition has an untyped or dangling edge")
    layers = {node["id"]: node.get("layer") for node in nodes}
    if any(layers[edge["from"]] >= layers[edge["to"]] for edge in edges):
        raise ValueError("Cascade Live composition is not ordered by its declared layers")
    sources = []
    for node in nodes:
        path = os.path.join(CASCADE_PATTERN_DIR, node.get("source", ""))
        with open(path, "rb") as source_file:
            raw = source_file.read()
        text = raw.decode("utf-8")
        identity = re.search(r"^@flexiarg\s+(\S+)\s*$", text, flags=re.M)
        if not identity or identity.group(1) != node["id"]:
            raise ValueError("Cascade Live composition node differs from its source identity: " + path)
        sources.append({"path": path, "id": identity.group(1),
                        "sha256": hashlib.sha256(raw).hexdigest()})
    with open(CASCADE_CAMPUS_PATTERN, encoding="utf-8") as source_file:
        campus = source_file.read()
    transformations = re.findall(r"^\s+\d+\.\s+([A-Z][A-Z-]+)\s+—", campus, flags=re.M)
    expected = [row[0] for row in CASCADE_FIT_ROWS]
    if transformations != expected:
        raise ValueError("Cascade Live fit transformations differ from the declared pattern: %r" % transformations)
    with open(CASCADE_COMPOSITION, "rb") as source_file:
        composition_sha = hashlib.sha256(source_file.read()).hexdigest()
    return {"sources": sources, "transformations": transformations,
            "composition": composition, "composition_sha256": composition_sha}


CASCADE_NODE_POSITIONS = {
    "cascade-live/generate-the-campus-with-a-small-cascade": (245, 20),
    "cascade-live/record-at-the-act": (245, 130),
    "cascade-live/no-work-done-on-its-authors-word": (55, 240),
    "cascade-live/unattended-work-waits-at-a-named-point": (435, 240),
    "cascade-live/every-claim-points-at-a-source": (55, 350),
    "cascade-live/derive-priorities-from-the-record": (55, 480),
    "cascade-live/declare-the-causal-reading-separately": (435, 480),
}


def _cascade_label_lines(label):
    words, lines = label.split(), []
    for word in words:
        if not lines or len(lines[-1]) + len(word) + 1 > 24:
            lines.append(word)
        else:
            lines[-1] += " " + word
    return lines[:2]


def _cascade_edge_path(source, target):
    sx, sy = CASCADE_NODE_POSITIONS[source]
    tx, ty = CASCADE_NODE_POSITIONS[target]
    sx, sy, tx, ty = sx + 105, sy + 58, tx + 105, ty
    special = {
        ("cascade-live/generate-the-campus-with-a-small-cascade",
         "cascade-live/every-claim-points-at-a-source"):
            "M %d %d C 20 95, 20 345, %d %d" % (sx, sy, tx, ty),
        ("cascade-live/generate-the-campus-with-a-small-cascade",
         "cascade-live/declare-the-causal-reading-separately"):
            "M %d %d C 680 95, 680 475, %d %d" % (sx, sy, tx, ty),
        ("cascade-live/record-at-the-act",
         "cascade-live/derive-priorities-from-the-record"):
            "M %d %d C 295 275, 250 440, %d %d" % (sx, sy, tx, ty),
    }
    if (source, target) in special:
        return special[(source, target)]
    mid = (sy + ty) / 2
    return "M %d %d C %d %.1f, %d %.1f, %d %d" % (sx, sy, sx, mid, tx, mid, tx, ty)


def render_cascade_overview(cards, authority):
    """The small Alexander-style cascade; its dense details remain in drill-down views."""
    composition = authority["composition"]
    missing_positions = {node["id"] for node in composition["nodes"]} - set(CASCADE_NODE_POSITIONS)
    panel_targets = {"map", "map-key", "page-promises"}
    fits = {node["id"]: node.get("ui_fit") or {} for node in composition["nodes"]}
    fit_fields = set((composition.get("ui_fit_contract") or {}).get("fields") or [])
    allowed_standings = set((composition.get("ui_fit_contract") or {}).get("standing_vocabulary") or [])
    bad_fits = [node_id for node_id, fit in fits.items()
                if fit_fields != {"target", "relation", "standing", "because"} or
                fit.get("standing") not in allowed_standings or not fit.get("relation") or not fit.get("because") or
                ((fit.get("standing") == "unmapped") != (fit.get("target") is None))]
    missing_targets = [fit.get("target") for fit in fits.values()
                       if fit.get("target") and fit.get("target") not in panel_targets and fit.get("target") not in cards]
    if missing_positions or missing_targets or bad_fits:
        raise ValueError("Cascade overview has missing layout, page target, or typed UI fit: %r %r %r" %
                         (sorted(missing_positions), missing_targets, bad_fits))
    edges = []
    for edge in composition["edges"]:
        title = "%s — %s" % (edge["relation"], edge["because"])
        edges.append('<path class="cascade-edge" data-relation="%s" d="%s" marker-end="url(#cascade-arrow)">'
                     '<title>%s</title></path>' %
                     (html.escape(edge["relation"]), _cascade_edge_path(edge["from"], edge["to"]),
                      html.escape(title)))
    nodes = []
    source_by_id = {source["id"]: source for source in authority["sources"]}
    for node in composition["nodes"]:
        x, y = CASCADE_NODE_POSITIONS[node["id"]]
        lines = _cascade_label_lines(node["short"])
        text = "".join('<tspan x="%d" dy="%s">%s</tspan>' %
                       (x + 105, "0" if i == 0 else "1.15em", html.escape(line))
                       for i, line in enumerate(lines))
        source = source_by_id[node["id"]]
        fit = fits[node["id"]]
        title = "%s · %s · %s · %s · source %s" % (
            node["id"], fit["standing"], fit["relation"], fit["because"], source["sha256"][:12])
        shape = ('<title>%s</title><rect x="%d" y="%d" width="210" height="58" rx="29"/>'
                 '<text x="%d" y="%d">%s</text>' %
                 (html.escape(title), x, y, x + 105, y + (29 if len(lines) == 1 else 22), text))
        if fit["target"]:
            nodes.append('<a href="#%s" class="cascade-node fit-%s" data-pattern-id="%s" '
                         'data-ui-relation="%s" data-ui-standing="%s">%s</a>' %
                         (fit["target"], fit["standing"], html.escape(node["id"]),
                          html.escape(fit["relation"]), fit["standing"], shape))
        else:
            nodes.append('<g class="cascade-node fit-unmapped" tabindex="0" role="link" aria-disabled="true" '
                         'data-pattern-id="%s" data-ui-relation="%s" data-ui-standing="unmapped">%s</g>' %
                         (html.escape(node["id"]), html.escape(fit["relation"]), shape))
    relations = "".join('<li><code>%s</code> — %s</li>' %
                        (html.escape(edge["relation"]), html.escape(edge["because"]))
                        for edge in composition["edges"])
    ui_fits = "".join('<li data-ui-standing="%s"><b>%s</b> → %s: <code>%s</code> — %s</li>' %
                      (fit["standing"], html.escape(node["short"]),
                       ('<a href="#%s">#%s</a>' % (fit["target"], fit["target"]))
                       if fit["target"] else '<span class="gapmark">no interface target</span>',
                       html.escape(fit["relation"]), html.escape(fit["because"]))
                      for node in composition["nodes"] for fit in [fits[node["id"]]])
    return '''<div class="cascade-overview" id="cascade-pattern-overview"
      data-node-count="%d" data-edge-count="%d" data-composition-sha="%s">
      <p class="eyebrow">The pattern language · overview</p>
      <h2>How the Cascade Live patterns fit together</h2>
      <p class="lead">A small generative cascade establishes the whole, branches into recording,
      review and bounded autonomy, then reconverges in priority-setting and separately declared causal
      interpretation. Select a pattern to inspect the part of FUTON where it is presently fitted.</p>
      <div class="cascade-overview-plot"><svg viewBox="0 0 700 558" role="img"
        aria-label="Seven Cascade Live patterns joined by ten typed composition relations">
        <defs><marker id="cascade-arrow" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0 0 L8 4 L0 8 z"/></marker></defs>
        <g class="cascade-edges">%s</g><g class="cascade-nodes">%s</g>
      </svg></div>
      <p class="cascade-overview-key"><span></span> typed composition, not a causal arrow ·
      <a href="#cascade-pattern-fit">open the governing pattern’s fitted double square</a></p>
      <details class="cascade-relation-ledger"><summary>Why these ten connections are drawn</summary><ol>%s</ol></details>
      <details class="cascade-ui-ledger"><summary>How these patterns fit the current interface</summary><ol>%s</ol></details>
      <p class="source-pin"><b>Composition pin</b> <code>%s</code> · standing %s</p>
    </div>''' % (len(composition["nodes"]), len(composition["edges"]), authority["composition_sha256"],
                  "".join(edges), "".join(nodes), relations, ui_fits, authority["composition_sha256"][:12],
                  html.escape(composition.get("standing", "unrecorded")))


def check_cascade_overview(panel):
    flat = re.sub(r"\s+", " ", panel)
    required = ['id="cascade-pattern-overview"', 'data-node-count="7"', 'data-edge-count="10"',
                "How the Cascade Live patterns fit together", "typed composition, not a causal arrow",
                "Why these ten connections are drawn", "How these patterns fit the current interface",
                'data-ui-standing="unmapped"', "no interface target"]
    required += ['data-pattern-id="%s"' % node for node in CASCADE_NODE_POSITIONS]
    return ["pattern cascade overview is missing: " + token for token in required if token not in flat]


def render_cascade_fit_square(cards, registry=None, authority=None):
    """The pattern language fitted to the current FUTON registry, as a double square."""
    registry = read_cascade_registry() if registry is None else registry
    authority = cascade_fit_authority() if authority is None else authority
    missing = [anchor for _move, _reading, anchor in CASCADE_FIT_ROWS
               if anchor != "gap-index" and anchor not in cards]
    if missing:
        raise ValueError("Cascade Live fit points to missing page cards: " + ", ".join(missing))
    nodes = registry.get("nodes") or {}
    halls = sum(node.get("node_kind") == "hall" for node in nodes.values())
    rooms = sum(node.get("node_kind") == "room" for node in nodes.values())
    events = len(registry.get("rows") or [])
    patterns = sorted(name for name in os.listdir(CASCADE_PATTERN_DIR) if name.endswith(".flexiarg"))
    pins = " · ".join('%s <code>%s</code>' % (
        html.escape(source["id"]), source["sha256"][:12]) for source in authority["sources"])
    rows = "".join(
        '<li><a href="#%s"><b>%s</b><span>%s</span></a></li>' %
        (anchor, html.escape(move), html.escape(reading))
        for move, reading, anchor in CASCADE_FIT_ROWS)
    return '''<div class="cascade-fit" id="cascade-pattern-fit"
      data-theory-count="%d" data-transformation-count="%d" data-registry-events="%d">
      <p class="eyebrow">A double square · theory fitted to data</p>
      <h2>Cascade Live patterns fitted to building a FUTON system</h2>
      <p class="lead">The rear square fits the Cascade Live pattern language to the running FUTON record.
      The front square uses that fitted reading to generate a navigable campus. This is a structural
      interpretation, not evidence that a predicted benefit occurred.</p>
      <div class="double-square" role="img" aria-label="A rear fit square maps the Cascade Live pattern
      language and the current FUTON registry through a declared reading. A front action square uses the
      fitted reading as the ground for generating halls, rooms, circulation and repair.">
        <div class="fit-square square-layer">
          <h3>Rear square · fit</h3>
          <div class="square-corners">
            <div><b>Theory</b><span>%d Cascade Live patterns; eight ordered transformations</span></div>
            <div><b>Reality-data</b><span>%d immutable events · %d halls · %d rooms in the current FUTON registry</span></div>
            <div><b>Reading</b><span>Each transformation is matched to a named, inspectable part of this page</span></div>
            <div><b>Fitted result</b><span>The patterns as they presently stand in FUTON, including holes and refusals</span></div>
          </div>
        </div>
        <div class="act-square square-layer">
          <h3>Front square · act</h3>
          <div class="square-corners">
            <div><b>IF</b><span>FUTON needs one readable, navigable account of its work</span></div>
            <div><b>HOWEVER</b><span>Promoting every event to a design node makes the whole illegible</span></div>
            <div><b>BECAUSE</b><span>The fitted reading identifies a small sequence that generates the larger structure</span></div>
            <div><b>THEN</b><span>Use the cascade to generate halls, rooms, circulation and continuous repair</span></div>
          </div>
        </div>
      </div>
      <ol class="fit-rows">%s</ol>
      <p class="source-pin"><b>Pattern pins</b> %s · registry <code>%s</code></p>
      <p class="causal-boundary"><a href="#cascade-registry">Open the fitted registry</a>. A causal
      projection is a later, separately declared DiagramProver interpretation; structural fit alone does
      not license a causal arrow.</p>
    </div>''' % (len(patterns), len(authority["transformations"]), events,
                     len(patterns), events, halls, rooms, rows, pins,
                     html.escape(AUTHORITY_LEDGER.replace(HOME, "~")))


def check_cascade_fit_square(panel):
    flat = re.sub(r"\s+", " ", panel)
    required = [
        'id="cascade-pattern-fit"', "Cascade Live patterns fitted to building a FUTON system",
        "Rear square · fit", "Front square · act", "Theory", "Reality-data", "Reading",
        "Fitted result", "structural interpretation, not evidence that a predicted benefit occurred",
        "does not license a causal arrow", 'data-transformation-count="8"',
    ] + [move for move, _reading, _anchor in CASCADE_FIT_ROWS] + [
        'href="#%s"' % anchor for _move, _reading, anchor in CASCADE_FIT_ROWS]
    return ["fitted double square is missing: " + token for token in required if token not in flat]


def gap_count(card):
    """Marked gaps on one card: in its rows, its notes, and its folds."""
    return (sum(1 for r in card.ins + card.outs + card.notes if isinstance(r, Gap))
            + sum(1 for _s, text in card.folds if not text))


def render_map(tab_list, cards, index):
    """The map beside the text (Joe, 2026-11-30: the two wide margins "would add up to enough
    space to display a 'game map' that would show where we are in a global map of the pages ...
    which nodes have gaps"). Every card is one square: a tab is a region, a card directly under
    the tab's top card is a room, and the cards under that are the squares in the room. A card is
    placed by its parent, which is also where its Up link goes. The script marks the square the
    address points at. Shown only on a screen wide enough to hold it beside the text."""
    kids = collections.defaultdict(list)
    roots = {}
    for c in cards.values():
        if c.parent and tab_of(cards[c.parent]) == tab_of(c):
            kids[c.parent].append(c)
        else:
            roots[tab_of(c)] = c

    # A card is marked when anything on it is to be filled in: a gap marked on the card, a row
    # the index of things to fill in gives for it, or (the join cards) the joins it lists
    # (Joe, 2026-11-30: the joins the Lean model does not have were "not marked as gaps in the map").
    listed = collections.Counter(row[0] for rows in index.values() for row in rows)

    def cell(c, cls):
        n = max(gap_count(c), listed.get(c.id, 0)) + c.map_gaps
        return '<a class="%s%s" href="#%s" title="%s%s" aria-label="%s"%s>%s</a>' % (
            cls, (" hasgap" if n else " clear" if c.map_clear else "") +
            (" improving" if c.improvements else ""), c.id, html.escape(c.title),
            " \u2014 %d thing%s to fill in" % (n, "" if n == 1 else "s") if n else
            " \u2014 none left of this kind" if c.map_clear else
            " \u2014 bounded improvement underway" if c.improvements else "",
            html.escape(c.title),
            ' data-t="%s"' % html.escape(c.title), html.escape(c.title) if cls != "mc" else "")

    def below(c):
        """Every card under c, at any depth, in the order the cards list them."""
        out = []
        for k in kids.get(c.id, []):
            out.append(k)
            out.extend(below(k))
        return out

    def registry_rooms(root):
        """Draw the registry at its recorded hierarchy instead of one flattened room."""
        nonlocal placed
        children = kids.get(root.id, [])
        branches = [c for c in children if kids.get(c.id)]
        leaves = [c for c in children if not kids.get(c.id)]
        placed += 1 + len(leaves)
        out = '<div class="mroom registry-branch">%s<div class="mcells">%s</div></div>' % (
            cell(root, "mr"), "".join(cell(c, "mc") for c in leaves))
        return out + "".join(registry_rooms(branch) for branch in branches)

    regions, placed = "", 0
    for t in tab_list:
        root = roots.get(t["key"])
        if root is None:
            continue
        rooms = ""
        for room in kids.get(root.id, []):
            if room.id == "cascade-registry":
                rooms += registry_rooms(room)
                continue
            inside = below(room)
            placed += 1 + len(inside)
            rooms += '<div class="mroom">%s<div class="mcells">%s</div></div>' % (
                cell(room, "mr"), "".join(cell(c, "mc") for c in inside) + "".join(
                    # a join is a row of its card, not a card: its square leads to that card
                    '<a class="mc mj%s" href="#%s" data-join="%s" title="%s%s" aria-label="%s"></a>' % (
                        " hasgap" if gap else "", anchor, anchor, html.escape(words),
                        " \u2014 the Lean model does not make this join" if gap else
                        " \u2014 an input the Lean model takes as given" if room.id == "wm-given" else " \u2014 made in the Lean model",
                        html.escape(words)) for words, gap, anchor in room.map_rows))
        placed += 1
        regions += '<div class="mregion" data-tab="p-%s"><p class="mtab"><a href="#p-%s">%s</a> %s</p>%s</div>' % (
            t["key"], t["key"], html.escape(t["tab"]), cell(root, "mroot"), rooms)
    if placed != len(cards):
        raise SystemExit("the map places %d cards but the page has %d" % (placed, len(cards)))
    return ('<aside id="map" aria-label="Map of this page"><p class="mhead">Map <span id="map-here"></span></p>%s'
            '<p class="mkey" id="map-key"><span class="mc here"></span> where you are <span class="mc hasgap"></span> '
            'has something missing, unconfirmed or not built <span class="mc improving"></span> baseline exists; a bounded improvement is underway '
            '<span class="mc clear"></span> a kind of gap with none left. Each square is one card or, in the join rooms of the War Machine, one join; point at one for its name. Point at a link in the text and the square it leads to turns blue.</p></aside>' % regions)


def render_page(tab_list, cards, facts):
    radios = ""
    nav = "<nav>%s<a href=\"#cascade-live\">Cascade Live patterns</a></nav>" % "".join(
        '<a href="#p-%s">%s</a>' % (t["key"], html.escape(t["tab"])) for t in tab_list)
    ids = G.detail_ids()
    panels = ""
    for t in tab_list:
        body = '<div class="top">%s</div>' % G.render_tab(t, detail_ids=ids)
        if t["key"] == "futon":
            body += render_index(cards, facts["index"], facts["history"]) + render_detail(cards, facts)
        elif t["key"] == "tc":
            body += render_org(cards)
        elif t["key"] == "wm":
            body += render_wm(cards)
        panels += '<section id="p-%s">%s</section>' % (t["key"], body)
    panels += ('<section id="cascade-live"><div class="cascade-language-top">'
               '<h1>Cascade Live pattern language</h1><p>The patterns describe how the interface '
               'organises the running FUTON record. Select a pattern to highlight the part of the '
               'interface it currently describes; return here with the browser Back button.</p></div>%s%s</section>' %
               (facts["cascade_overview"], facts["cascade_fit_panel"]))
    built = int(time.time())
    stamp = time.strftime("%Y-%m-%d %H:%M UTC", time.gmtime(built))
    return ("<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">"
            "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
            "<title>Cascade Live: a guide to FUTON</title><style>%s%s</style></head><body>%s<main>"
            "<header>Cascade Live · a guide to FUTON · <a href=\"paperprinter-live.html\">PaperPrinter reconstruction</a></header>%s%s%s%s"
            "<footer>Generated %s by futon3c/scripts/cascade_live_page.py from the project's own "
            "data (%d cards, %d wires). State labels and every In and Out row are read at that "
            "time. Quoted Triangle Cubed sentences are from trianglecubed.co.</footer>"
            "</main><script>%s</script></body></html>\n" % (
                G.CSS, CSS, render_map(tab_list, cards, facts["index"]), radios, nav, panels, render_promises(facts, built), stamp, len(cards),
                facts["wires"], SCRIPT))


def load_capacity_catalogue():
    """Read the serving snapshot and its named relation authority at publication time."""
    url = os.environ.get("CASCADE_REAL_GRAPH_URL", "http://localhost:7070/api/alpha/cascade-real/graph")
    with urllib.request.urlopen(url, timeout=10) as response:
        graph = json.load(response)
    analytics = graph.get("benefit-analytics")
    if not isinstance(analytics, dict):
        raise RuntimeError("cascade-real graph has no benefit-analytics section")
    provenance = analytics.get("provenance") or {}
    relation_path = provenance.get("relation/path")
    if not relation_path or not os.path.isfile(relation_path):
        raise RuntimeError("benefit-analytics relation authority is missing: %r" % relation_path)
    relation_bytes = open(relation_path, "rb").read()
    relation = json.loads(relation_bytes)
    nodes = relation.get("nodes") or {}
    rows = list(analytics.get("paths") or []) + list(analytics.get("gaps") or [])
    rows.sort(key=lambda row: row.get("item/id", ""))
    return {
        "schema": "capacity-herd/catalogue-v1",
        "status": analytics.get("projection/status", "refused"),
        "as_of_ms": analytics.get("as-of-ms", graph.get("as-of-ms")),
        "evaluated_at": analytics.get("evaluated-at") or provenance.get("evaluated-at"),
        "certificate_id": (analytics.get("certificate") or {}).get("certificate/id"),
        "relation_path": relation_path,
        "relation_sha256": hashlib.sha256(relation_bytes).hexdigest(),
        "counts": analytics.get("counts") or {},
        "items": rows,
        "benefits": {key.split(":", 1)[1]: value for key, value in nodes.items()
                     if key.startswith("benefit:")},
    }


def catalogue_path(row, benefit_id):
    if row.get("result") == "direct":
        return "%s directly builds %s" % (row.get("item/id"), benefit_id)
    if row.get("result") == "through-one-hop":
        edge = next((e for e in row.get("path/edges", [])
                     if (e.get("to") or "").split(":")[-1] == benefit_id), None)
        if edge:
            capability = (edge.get("target") or "missing capability").split(":")[-1]
            return "%s builds %s; %s enlarges %s" % (row.get("item/id"), capability, capability, benefit_id)
    return "%s has missing path metadata for %s" % (row.get("item/id"), benefit_id)


def catalogue_adjacent(catalogue, selected_id):
    rows = {r.get("item/id"): r for r in catalogue["items"]}
    selected = rows.get(selected_id)
    if not selected:
        return []
    hop = lambda row: 1 if row.get("result") == "direct" else 2
    found = []
    for candidate in catalogue["items"]:
        if candidate.get("item/id") == selected_id:
            continue
        shared = sorted(set(selected.get("benefits") or []) & set(candidate.get("benefits") or []))
        if shared:
            found.append({"row": candidate, "shared": shared,
                          "combined_hops": hop(selected) + hop(candidate)})
    found.sort(key=lambda x: (-len(x["shared"]), x["combined_hops"], x["row"].get("item/id", "")))
    return found[:5]


def render_capacity_catalogue(catalogue):
    paths = [r for r in catalogue["items"] if r.get("result") in ("direct", "through-one-hop")]
    gaps = [r for r in catalogue["items"] if r.get("result") == "unreached"]
    benefit_ids = sorted({b for row in paths for b in row.get("benefits", [])})
    default_benefit = "B08" if "B08" in benefit_ids else (benefit_ids[0] if benefit_ids else "")
    aligned = [r for r in paths if default_benefit in r.get("benefits", [])]
    direct = sorted((r for r in aligned if r.get("result") == "direct"), key=lambda r: r["item/id"])
    one_hop = sorted((r for r in aligned if r.get("result") == "through-one-hop"), key=lambda r: r["item/id"])
    default_item = "E-daily-loop-burn-in" if any(r["item/id"] == "E-daily-loop-burn-in" for r in aligned) else (aligned[0]["item/id"] if aligned else "")
    by_id = {r.get("item/id"): r for r in paths}
    selected = by_id.get(default_item, {})
    benefit_options = "".join('<option value="%s"%s>%s — %s</option>' %
                              (html.escape(b), ' selected' if b == default_benefit else '', html.escape(b),
                               html.escape((catalogue["benefits"].get(b) or {}).get("title", "[missing benefit metadata]")))
                              for b in benefit_ids)
    item_options = "".join('<option value="%s"%s>%s</option>' %
                           (html.escape(r["item/id"]), ' selected' if r["item/id"] == default_item else '', html.escape(r["item/id"]))
                           for r in sorted(aligned, key=lambda r: r["item/id"]))
    def aligned_row(row):
        return ('<li data-item-id="%s"><strong>%s</strong><br><span class="relation-path">%s</span></li>' %
                tuple(html.escape(x) for x in [row["item/id"], row["item/id"], catalogue_path(row, default_benefit)]))
    direct_html = "".join(aligned_row(r) for r in direct) or "<li>No direct work item is recorded.</li>"
    one_hop_html = "".join(aligned_row(r) for r in one_hop) or "<li>No one-hop work item is recorded.</li>"
    metadata = catalogue["benefits"].get(default_benefit) or {}
    related = catalogue_adjacent(catalogue, default_item)
    def related_card(entry):
        candidate = entry["row"]
        return ('<article class="alignment-card" data-item-id="%s"><h3>%s</h3><p><strong>Reason:</strong> serves the same recorded benefit.</p>'
                '<p>Selected path: %s</p><p>Candidate path: %s</p><p>Candidate standing: %s · combined relation hops: %s</p></article>' %
                tuple(html.escape(x) for x in [candidate["item/id"], candidate["item/id"], catalogue_path(selected, default_benefit),
                                               catalogue_path(candidate, default_benefit), candidate.get("result", "missing"),
                                               str(entry["combined_hops"])]))
    related_html = "".join(related_card(x) for x in related if default_benefit in x["shared"])
    if not related_html:
        related_html = '<p class="catalogue-empty">No adjacent item shares this recorded benefit.</p>'
    gap_rows = "".join('<li><strong>%s</strong> — %s%s</li>' %
                       (html.escape(g.get("item/id", "missing item")),
                        html.escape((g.get("absence") or {}).get("reason", "missing absence reason")),
                        html.escape("; capabilities: " + ", ".join(g.get("capabilities", []))) if g.get("capabilities") else "")
                       for g in gaps)
    source = ('<details class="sideroom evidence-sideroom" id="catalogue-evidence"><summary>Enter the evidence room: snapshot and certificate pins</summary>'
              '<p>These bytes let a reader audit currentness. They are kept off the main explanatory path.</p>'
              '<dl class="catalogue-pin"><dt>Snapshot status</dt><dd>%s</dd><dt>As-of ms</dt><dd>%s</dd>'
              '<dt>Evaluated at</dt><dd>%s</dd><dt>Certificate</dt><dd>%s</dd>'
              '<dt>Relation authority</dt><dd>%s</dd><dt>Relation SHA-256</dt><dd>%s</dd></dl></details>' %
              tuple(html.escape(str(x)) for x in [catalogue["status"], catalogue["as_of_ms"],
                    catalogue["evaluated_at"], catalogue["certificate_id"], catalogue["relation_path"],
                    catalogue["relation_sha256"]]))
    data = json.dumps(catalogue, sort_keys=True, separators=(",", ":")).replace("<", "\\u003c")
    return ('<section id="benefit-catalogue" aria-labelledby="catalogue-title"><h2 id="catalogue-title">A custom-shop catalogue of possible benefit capabilities</h2>'
            '<p>Choose a recorded benefit to inspect the capabilities or features the shop could build. This is comparison, not ranking: it does not imply sale, completion, realised benefit, or requester demand.</p>'
            '<label for="benefit-select">Choose a recorded benefit</label> <select id="benefit-select">%s</select>'
            '<div id="benefit-metadata" role="status" aria-live="polite"><h3>%s — %s</h3><p><strong>Beneficiary:</strong> %s</p><p><strong>Gain:</strong> %s</p></div>%s'
            '<details class="sideroom operation-sideroom" id="catalogue-operation" open><summary>Follow one operation: how does work reach this benefit?</summary>'
            '<p><strong>Input:</strong> <code>E-daily-loop-burn-in</code>. <strong>Recorded relation:</strong> the pinned relation authority says it directly builds <code>B08</code>. '
            '<strong>Output:</strong> it appears in the Direct group. If that edge is replaced by “builds <code>K10</code>” and “<code>K10</code> enlarges <code>B08</code>”, the same item moves to One hop; if the relation is removed, it disappears from both groups. The page checker runs both counterfactuals.</p>'
            '<p>This operation establishes recorded alignment, not benefit magnitude, priority, demand, or realised benefit.</p></details>'
            '<div class="catalogue-wheels" aria-label="Three scrollable capability views">'
            '<section class="catalogue-wheel"><h3>Direct <span id="direct-count">(%d)</span></h3><p>Work recorded as building this benefit directly.</p><ul class="wheel-scroll" id="direct-items" tabindex="0" aria-label="Direct work items">%s</ul></section>'
            '<section class="catalogue-wheel"><h3>One hop <span id="one-hop-count">(%d)</span></h3><p>Work connected through one intermediate capability.</p><ul class="wheel-scroll" id="one-hop-items" tabindex="0" aria-label="One-hop work items">%s</ul></section>'
            '<section class="catalogue-wheel" aria-labelledby="related-title"><h3 id="related-title">Related recorded <span aria-hidden="true">(≤5)</span></h3><p>Closest structural comparisons, not a benefit ranking.</p>'
            '<label for="catalogue-select">Starting item</label> <select id="catalogue-select">%s</select><div class="wheel-scroll" id="catalogue-cards" tabindex="0" aria-label="Related recorded work">%s</div></section></div>'
            '<details id="typed-gaps"><summary>Typed gaps: <span id="gap-count">%d</span> unreached work items</summary><p>These are missing relation paths, not low-benefit items.</p><ul>%s</ul></details>'
            '<p class="source-boundary"><strong>No recorded requester cohort.</strong> v1 has no requester/co-request relation. Unavailable here: benefit magnitude, harm review, effort or urgency, and realised benefit. Partial, refused, stale, and missing metadata remain visible rather than being inferred.</p>'
            '<script type="application/json" id="catalogue-data">%s</script></section>' %
            (benefit_options, html.escape(default_benefit), html.escape(metadata.get("title", "[missing benefit metadata]")),
             html.escape(metadata.get("beneficiary", "[missing beneficiary metadata]")),
             html.escape(metadata.get("gain", "[missing gain metadata]")), source,
             len(direct), direct_html, len(one_hop), one_hop_html, item_options, related_html,
             len(gaps), gap_rows, data))


def render_mashup_examples():
    """Speculative team compositions: useful as typed examples, never participant claims."""
    profiles = [
        ("Leila", "Education", "community learning producer"),
        ("Oren", "Design", "immersive systems builder"),
        ("Marisol", "Incubation", "multidisciplinary artist-organiser"),
        ("Theo", "Capital Deployment", "mission-aligned capital steward"),
        ("Amina", "Research", "accessibility and community-consent producer"),
    ]
    profile_html = "".join(
        '<li><span>%s</span><strong>%s</strong><small>%s</small></li>' %
        tuple(html.escape(x) for x in profile)
        for profile in profiles)
    cases = [
        ("common-light", "Common Light", "public immersive-learning studio",
         "Leila · Oren · Marisol", "Amina",
         ["accessibility + consent", "maintenance owner", "budget authority", "independent evaluation"],
         "pilot-reviewable", "Adding Amina closes accessibility + consent only; maintenance, budget, and independent evaluation remain open.",
         "maintenance owner not yet named",
         [("Leila + Oren + Marisol", "recorded-input"), ("Amina adds consent practice", "candidate-input"),
          ("accessible studio pilot", "reviewable-output"), ("durable community learning", "prospective-benefit")]),
        ("civic-future-room", "Civic Future Room", "participatory foresight installation",
         "Marisol · Oren · Theo", "domain steward",
         ["domain authority", "community mandate", "post-installation steward"],
         "blocked-missing-input", "No domain steward is named, so the composition refuses to imply civic legitimacy.",
         "domain and post-installation stewards not yet named",
         [("Marisol + Oren + Theo", "recorded-input"), ("domain steward missing", "blocked-input"),
          ("legitimate civic room", "refused-output"), ("community foresight capacity", "prospective-benefit")]),
        ("evidence-to-experience", "Evidence to Experience", "research translated into a public encounter",
         "Leila · Oren · Amina", "source authority",
         ["source authority", "independent review", "rights clearance", "learning test"],
         "concept-reviewable", "The team can prototype the encounter; it cannot certify the translation or its learning effect.",
         "source authority and independent evaluator not yet named",
         [("Leila + Oren + Amina", "recorded-input"), ("public encounter prototype", "reviewable-output"),
          ("independent review missing", "blocked-input"), ("tested public learning", "prospective-benefit")]),
    ]
    decision_specs = {
        "common-light": (
            "community learners retain the ability to design and deliver accessible immersive learning",
            "fund a maintenance owner and independent evaluator",
            "run the pilot without funded care or independent evaluation",
            "reusable accessibility practice, evaluation instruments, and maintained studio infrastructure"),
        "civic-future-room": (
            "participating communities retain a legitimate, reusable foresight practice",
            "require a domain steward and community mandate before admission",
            "admit the installation without those authorities—or refuse and wait",
            "a tested admission rule and stewardship capacity reusable by later civic projects"),
        "evidence-to-experience": (
            "public participants retain a tested understanding of the source research",
            "fund source-authority review, rights clearance, and a learning test",
            "prototype the encounter without certification or outcome measurement",
            "shared translation, rights, and measurement capacity for the other compositions"),
    }
    case_html = []
    for case_id, title, purpose, team, addition, gaps, standing, consequence, stewardship, cascade in cases:
        population_outcome, decision_lever, alternative, spillover = decision_specs[case_id]
        gap_html = "".join("<li>%s</li>" % html.escape(gap) for gap in gaps)
        cascade_html = "".join(
            '<li class="cascade-node %s"><span>%s</span><small>%s</small></li>' %
            (html.escape(status), html.escape(label), html.escape(status.replace("-", " ")))
            for label, status in cascade)
        card = (
            '<article class="mashup-card" data-case-id="%s" data-standing="%s">'
            '<p class="case-kicker">Fictional composition</p><h3>%s</h3><p class="case-purpose">%s</p>'
            '<dl><div><dt>Starting capabilities</dt><dd>%s</dd></div>'
            '<div><dt>Candidate addition</dt><dd>%s</dd></div>'
            '<div><dt>Output standing</dt><dd><span class="standing">%s</span></dd></div>'
            '<div class="stewardship"><dt>Care loop</dt><dd>%s</dd></div>'
            '<div class="population-outcome"><dt>Population outcome</dt><dd>%s</dd></div>'
            '<div class="decision-lever"><dt>Decision lever</dt><dd>%s</dd></div>'
            '<div class="explicit-alternative"><dt>Explicit alternative</dt><dd>%s</dd></div>'
            '<div class="possible-spillover"><dt>Possible spillover</dt><dd>%s</dd></div></dl>'
            '<div class="mini-cascade" aria-label="%s benefit cascade"><h4>Benefit cascade</h4><ol>%s</ol></div>'
            '<div class="open-ports"><h4>Initial open capability ports</h4><ul>%s</ul></div>'
            '<p class="case-consequence">%s</p></article>' %
            tuple(html.escape(x) if i not in (13, 14) else x for i, x in enumerate(
                [case_id, standing, title, purpose, team, addition, standing, stewardship,
                 population_outcome, decision_lever, alternative, spillover,
                 title, cascade_html, gap_html, consequence])))
        if case_id == "common-light":
            card = (card.replace('<p class="case-consequence">',
                    '<aside class="selection-account"><strong>How this candidate was produced:</strong> '
                    'Amina is an author-defined fictional candidate whose declared accessibility and consent practice matches one named open port. '
                    'The page records that match; it does not yet search a live participant population or prove that Amina is the best candidate.</aside>'
                    '<p class="case-consequence">'))
            case_html.append(card)
        else:
            case_html.append('<details class="sideroom composition-sideroom"><summary>Compare another composition: %s</summary>%s</details>' %
                             (html.escape(title), card))
    return (
        '<section id="speculative-mashups" aria-labelledby="mashup-title" data-example-standing="fictional-demo">'
        '<header class="mashup-header"><p class="section-number">Part 3 · Prospective composition</p>'
        '<h2 id="mashup-title">How can representations of capacity reveal new possibilities for collaboration?</h2>'
        '<p class="mashup-dek">These invented profiles show how FUTON could expose a promising team-up and, equally importantly, the capability still missing from it. They are not Apollo Commons members, endorsements, forecasts, or measured outcomes.</p></header>'
        '<blockquote cite="https://www.theapollocommons.com/whitepaper#gap">'
        '<p>“This is not a talent gap. It is a coordination gap and a capital-architecture gap.”</p>'
        '<cite><a href="https://www.theapollocommons.com/whitepaper#gap">Apollo Commons whitepaper · The Gap</a></cite></blockquote>'
        '<div class="profile-strip" aria-label="Five fictional capability profiles"><p>Illustrative profiles across five pillars</p><ul>%s</ul></div>'
        '<div class="mashup-grid">%s</div>'
        '</section>' % (profile_html, "".join(case_html)))


def render_flyaway(number):
    """One spoken transition, placed where its idea enters the scrollytelling sequence."""
    copy = {
        1: ("Why benefit needs an information system",
            "Benefit can emerge across several interactions, people, artifacts, and moments in time. No participant’s memory or private AI conversation contains the whole route. To understand propagation rather than merely notice an outcome, a group needs a shared representation of who interacted, which capacities appeared, what evidence supports each link, and which effects remain only possible."),
        2: ("Reverse the machinery, then run it forwards",
            "Dallas and Santa Fe reverse-engineer value creation: begin with reported outcomes and reconstruct the interactions and capacities that made them possible. Once those capacities have names and relations, the same machinery can run forwards. It can ask which untried combination of people and capabilities might produce a useful next interaction—and which missing input would prevent it."),
        3: ("A possibility is not yet a collective decision",
            "A promising composition becomes actionable only when a community can compare it with alternatives, name who may decide and commit resources, expose maintenance and harm obligations, and state what evidence would count as success. Discovery proposes where benefit might emerge; governance decides whether to create those conditions and later tests whether benefit did emerge."),
    }
    title, text = copy[number]
    return ('<aside class="flyaway" data-transition="%d" aria-labelledby="flyaway-%d-title">'
            '<p class="flyaway-label">Presenter transition · %d of 3</p><h2 id="flyaway-%d-title">%s</h2>'
            '<p>%s</p></aside>' % (number, number, number, number, html.escape(title), html.escape(text)))


def render_catalogue_bridge():
    return (
        '<aside id="catalogue-bridge" aria-labelledby="catalogue-bridge-title">'
        '<p class="flyaway-label">Part 2 hinge · from episode to reusable representation</p>'
        '<h2 id="catalogue-bridge-title">Why does an interaction history become a capability catalogue?</h2>'
        '<p>The network records particular episodes: Joe and Rob made reusable IR machinery; Joe and Murch developed organisational understanding and a fellowship case. FUTON abstracts those effects into named capacities and relations. The catalogue is the resulting inventory: not a shop window or ranking, but a way to ask which recorded work builds a desired capacity directly, which reaches it through another capability, and where no path is yet known.</p>'
        '<p>That abstraction is what makes one history useful beyond its original participants. It turns “what happened here?” into “what kinds of capacity exist, and what else could they enable?”</p></aside>')


def render_gap_closing():
    """Separate demonstrated coordination affordances from the proposed capital extension."""
    return (
        '<section id="gap-closing" aria-labelledby="gap-closing-title"><header>'
        '<p class="section-number">Part 4 · Collective decision and evaluation</p>'
        '<h2 id="gap-closing-title">How can a community decide which possibilities merit investment—and determine whether they delivered benefit?</h2>'
        '<p class="decision-dek">FUTON sits between explaining how value emerged and deliberately creating conditions for value to emerge. A proposed collaboration therefore needs both a decision process and a later comparison between its predicted and observed consequences.</p></header>'
        '<section class="formal-model" aria-labelledby="claim-title"><header><p class="section-number">Formal benefit model</p>'
        '<h3 id="claim-title">A better composition is a causal hypothesis before it is a result</h3>'
        '<p>The model does not ask whether a project happened. It asks whether choosing an intervention changed the probability that a named population acquired a specific capability that still holds at a declared horizon.</p>'
        '<p class="estimand">Δ<sub>bloom</sub>(P,K,T,I;E) = Pr(K persists at T | do(I=1), E) − Pr(K persists at T | do(I=0), E)</p></header>'
        '<dl class="estimand-key"><div><dt>P · population</dt><dd>Who must hold the capability—not merely one exceptional participant.</dd></div>'
        '<div><dt>K · capability</dt><dd>The durable ability being tested, not attendance, activity, or an artifact.</dd></div>'
        '<div><dt>T · horizon</dt><dd>When persistence is checked after the intervention ends.</dd></div>'
        '<div><dt>I · intervention</dt><dd>The bounded collaboration or policy choice being compared with an explicit alternative.</dd></div>'
        '<div><dt>E · evidence boundary</dt><dd>Baseline context, observations, exclusions, provenance, and known uncertainty.</dd></div></dl>'
        '<article class="worked-estimand" data-case="common-light"><header><p class="section-number">Worked specification · fictional, not estimated</p>'
        '<h4>Common Light as a testable p(bloom) component</h4></header>'
        '<dl><div><dt>P</dt><dd>a named pilot cohort of community learners</dd></div>'
        '<div><dt>K</dt><dd>independently plan and complete an accessible immersive-learning activity</dd></div>'
        '<div><dt>T</dt><dd>a declared follow-up after the studio pilot, fixed before observation</dd></div>'
        '<div><dt>I</dt><dd>the Common Light composition with Amina’s accessibility and consent practice</dd></div>'
        '<div><dt>E</dt><dd>prior experience, selection into the pilot, resources, consent, exclusions, maintenance conditions, and evidence provenance</dd></div></dl>'
        '<div class="counterfactual"><section data-arm="intervention"><h5>do(I=1) · chosen composition</h5><p>Run the bounded pilot with the named roles, accessibility/consent practice, and observation plan.</p></section>'
        '<section data-arm="alternative"><h5>do(I=0) · explicit alternative</h5><p>Observe the same capability under the preregistered alternative: no pilot or a named alternative use of the same time and resources.</p></section></div>'
        '<p class="contrast-output"><strong>Output:</strong> the difference between two estimated probabilities—not a satisfaction score and not “the project shipped.” <span>Numerical result: unavailable.</span></p></article>'
        '<section class="estimation-readiness" aria-labelledby="readiness-title"><header><p class="section-number">Estimation readiness</p>'
        '<h4 id="readiness-title">What must change before Common Light can yield an estimate</h4>'
        '<p>These statuses describe the demo record, not a live study. A row advances only when its named artifact or observation exists with provenance.</p></header>'
        '<div class="readiness-scroll"><table><thead><tr><th scope="col">Required input</th><th scope="col">Status</th><th scope="col">Present record</th><th scope="col">Next evidence</th></tr></thead><tbody>'
        '<tr><th scope="row">Population and recruitment</th><td><span data-readiness="provisional">provisional</span></td><td>“community learners”; no recruited cohort</td><td>Named, consented cohort; inclusion, exclusion, and recruitment record</td></tr>'
        '<tr><th scope="row">Capability outcome</th><td><span data-readiness="specified">specified</span></td><td>Independent accessible immersive-learning activity</td><td>Observable performance rubric with a declared pass rule</td></tr>'
        '<tr><th scope="row">Time horizon</th><td><span data-readiness="provisional">provisional</span></td><td>Follow-up required; interval unset</td><td>Fix baseline, post-pilot, and persistence dates before collection</td></tr>'
        '<tr><th scope="row">Intervention fidelity</th><td><span data-readiness="provisional">provisional</span></td><td>Roles and accessibility/consent practice named</td><td>Protocol and record of what each participant actually received</td></tr>'
        '<tr><th scope="row">Comparison condition</th><td><span data-readiness="specified">specified</span></td><td>No pilot or a named equivalent alternative</td><td>Choose one alternative and preregister assignment and analysis</td></tr>'
        '<tr><th scope="row">Baseline and outcome instruments</th><td><span data-readiness="missing">missing</span></td><td>No measurements</td><td>Instrument, baseline observation, outcome observation, and missing-data rule</td></tr>'
        '<tr><th scope="row">Independent assessment</th><td><span data-readiness="missing">missing</span></td><td>No evaluator or blinding plan</td><td>Name an evaluator independent of proposal and delivery; bind scored records</td></tr>'
        '<tr><th scope="row">Harms and provenance</th><td><span data-readiness="missing">missing</span></td><td>Harm kinds named; no observations</td><td>Consent, exclusion, burden, displacement, maintenance, and source records</td></tr>'
        '</tbody></table></div><p class="readiness-boundary"><strong>Current readiness:</strong> 2 specified · 3 provisional · 3 missing · 0 collecting · 0 observed · 0 independently verified.</p></section>'
        '<div class="causal-route"><h4>What must be observed along the route</h4><ol>'
        '<li><strong>Context and selection</strong><span>baseline ability, prior relationships, task difficulty, and resources</span></li>'
        '<li><strong>Intervention and mechanisms</strong><span>the collaboration occurred; participants gained abilities or changed practice</span></li>'
        '<li><strong>Downstream use</strong><span>the project capability was exercised by the named cohort</span></li>'
        '<li><strong>Capability outcome</strong><span>before/after performance and later transfer or persistence at T</span></li>'
        '<li><strong>Separate harm outcomes</strong><span>exclusion, displaced work, consent failures, maintenance burden, or other costs</span></li></ol></div>'
        '<p class="vector-boundary"><strong>No single global p(bloom).</strong> Different populations, capabilities, horizons, and harms remain separate components. Combining them requires an explicit value judgment; positive capability evidence never silently cancels a harm.</p>'
        '<div class="evidence-ladder"><h4>How the claim can advance</h4><ol>'
        '<li class="current"><strong>Formalised</strong><span>typed cases and estimand</span></li>'
        '<li><strong>Structurally identifiable</strong><span>comparison and evidence plan</span></li>'
        '<li><strong>Pilot-estimated</strong><span>independent observations</span></li>'
        '<li><strong>Repeated</strong><span>replication across contexts</span></li>'
        '<li><strong>Scale-supported</strong><span>transport and harm evidence</span></li></ol></div>'
        '<p class="claim-boundary"><strong>Standing now: formalised, not estimated.</strong> The Common Light record names the causal question and missing observations; it supplies no measured probabilities and does not demonstrate improved chances of success at scale.</p></section>'
        '<section class="ecosystem-decisions" aria-labelledby="ecosystem-title"><header><p class="section-number">Population and ecosystem view</p>'
        '<h3 id="ecosystem-title">Which decisions could change several p(bloom) components?</h3>'
        '<p>Each column remains a distinct population–capability–horizon claim. The rows are intervention hypotheses: they show where one decision might affect a focal composition and spill into others. They are neither effect estimates nor a licence to add unlike outcomes together.</p></header>'
        '<div class="ecosystem-scroll"><table><thead><tr><th scope="col">Decision intervention</th><th scope="col">Common Light</th><th scope="col">Civic Future Room</th><th scope="col">Evidence to Experience</th><th scope="col">Ecosystem observation</th></tr></thead><tbody>'
        '<tr data-decision="shared-evaluation"><th scope="row">Fund shared independent evaluation</th><td data-effect="direct">direct · makes learning gain estimable</td><td data-effect="spillover">spillover · reusable legitimacy evidence</td><td data-effect="direct">direct · tests public understanding</td><td>instrument reuse, evaluator independence, and forecast error across projects</td></tr>'
        '<tr data-decision="keeper-capacity"><th scope="row">Fund stewardship and maintenance capacity</th><td data-effect="direct">direct · tests persistence at T</td><td data-effect="direct">direct · names post-installation care</td><td data-effect="spillover">spillover · preserves the encounter and its sources</td><td>capability persistence, maintenance burden, and survival after project funding</td></tr>'
        '<tr data-decision="admission-rule"><th scope="row">Require authority and mandate before admission</th><td data-effect="limited">limited · consent authority already in scope</td><td data-effect="direct">direct · refuses unsupported civic legitimacy</td><td data-effect="direct">direct · requires source authority</td><td>refusals, later admissions, contested decisions, and harm observations</td></tr>'
        '<tr data-decision="pooled-substrate"><th scope="row">Build shared accessible venue and measurement substrate</th><td data-effect="direct">direct · lowers repeated delivery cost</td><td data-effect="spillover">spillover · reusable installation capacity</td><td data-effect="direct">direct · reusable public-learning infrastructure</td><td>reuse by a second population, concentration risk, reach, and displaced alternatives</td></tr>'
        '</tbody></table></div>'
        '<div class="ecosystem-boundary"><p><strong>Portfolio state is a vector, not a score:</strong> three population outcomes + shared evaluator, stewardship, venue, and measurement capacity + separate harms and unmet needs.</p>'
        '<p><strong>Learning criterion:</strong> record each prediction before the decision, observe local and spillover outcomes afterward, and ask whether prediction error falls across successive compositions despite turnover.</p></div></section>'
        '<h3 class="two-gaps-title">Two institutional gaps, at two different evidence standings</h3>'
        '<div class="gap-columns"><article data-gap="coordination"><h3>Coordination gap</h3>'
        '<p><strong>Demonstrated here as a software affordance.</strong> The page joins capabilities, work, people, evidence, missing roles, and prospective benefits in one inspectable route. A group can see why a team-up was proposed, which input is absent, who would need to care for the result, and what observation could move the claim.</p>'
        '<ul><li>shared capability vocabulary</li><li>typed missing inputs and refusals</li><li>visible stewardship and care loops</li><li>benefit claims linked to evidence standing</li></ul></article>'
        '<article data-gap="capital"><h3>Capital-architecture gap</h3>'
        '<p><strong>Proposed mechanism; not demonstrated financing.</strong> FUTON could make budget authority, maintenance obligations, consent costs, evaluation, and capital stewardship visible before funds move. Theo’s role and Common Light’s missing budget authority illustrate the interface, but this page neither allocates money nor establishes that a financing arrangement is fair or effective.</p>'
        '<ul><li>name who may commit funds</li><li>bind funding to milestones and care obligations</li><li>keep consent, harm, and evaluation costs in view</li><li>record decisions without replacing community governance</li></ul></article></div>'
        '<p class="gap-next"><strong>Testable next step:</strong> run a pilot in which a real group records one proposed team, its maintenance owner, budget authority, decision rights, and expected benefit; compare the prediction with independent observations after the decision.</p>'
        '</section>')


def render_outcome_space():
    """A checked synthetic scenario catalogue plus a progressively enhanced viewer."""
    catalogue = outcome_model.scenario_catalogue()
    data = json.dumps(catalogue, sort_keys=True, separators=(",", ":")).replace("<", "\\u003c")
    default = catalogue["rows"]["100|50|evidence|35"]
    probs = default["probabilities"]
    adverse_moderate = catalogue["rows"]["500|50|evidence|35"]
    adverse_saturated = catalogue["rows"]["500|100|evidence|35"]
    need_headers = "".join("<th scope=\"col\">%s</th>" % html.escape(n.title())
                           for n in catalogue["needs"])
    holder_rows = "".join(
        '<tr><th scope="row">%s</th>%s</tr>' % (
            html.escape(holder.title()),
            "".join('<td data-level="%d">%.0f%%</td>' % (round(v * 4), v * 100)
                    for v in default["means"][hi]))
        for hi, holder in enumerate(catalogue["holders"]))
    histogram = "".join('<span style="--n:%d" title="%d samples"></span>' % (n, n)
                        for n in default["floor_histogram"])
    return (
        '<section id="outcome-space" aria-labelledby="outcome-title" data-model-standing="synthetic-prior-predictive">'
        '<header><p class="section-number">Interactive summary · prior-predictive teaching model</p>'
        '<h2 id="outcome-title">How could collective capacity change the distribution of outcomes?</h2>'
        '<p>This finite model places a collective between individual capability and population outcomes. '
        'It combines Max-Neef-style non-substitutable needs with nested coordination: no need, holder, or harm '
        'is silently netted against another. Its coefficients are declared assumptions, not observations or forecasts.</p></header>'
        '<div class="outcome-controls" aria-label="Synthetic scenario controls">'
        '<label>Population size <select id="model-population"><option>25</option><option selected>100</option><option>250</option><option>500</option></select></label>'
        '<label>Coordination investment <input id="model-coordination" type="range" min="0" max="100" step="25" value="50"><output for="model-coordination">50%%</output></label>'
        '<label>Technical configuration <select id="model-technology"><option value="baseline">No FUTON support</option><option value="trace">Traceable handoffs · B11</option><option value="evidence" selected>Trace + public evidence · B11/B16</option><option value="stewarded">Trace + evidence + funded care</option></select></label>'
        '<label>Adverse shock <input id="model-shock" type="range" min="0" max="70" step="35" value="35"><output for="model-shock">35%%</output></label>'
        '<label>Decision target for p(bloom) <input id="model-target" type="range" min="50" max="95" step="5" value="95" list="model-targets"><output for="model-target">95%%</output><datalist id="model-targets"><option value="50"><option value="70"><option value="85"><option value="95"></datalist></label>'
        '</div><p id="model-standing"><strong>Synthetic scenario:</strong> 160 deterministic prior-predictive draws. '
        'Adjusting a control selects another precomputed scenario; it does not query measured people or projects.</p>'
        '<div class="outcome-probabilities" aria-label="Probability mass across three disjoint outcome regions">'
        '<div class="probability-bar"><span data-region="bloom" style="width:%.2f%%"></span><span data-region="mixed" style="width:%.2f%%"></span><span data-region="doom" style="width:%.2f%%"></span></div>'
        '<dl><div><dt>p(bloom)</dt><dd id="prob-bloom">%.1f%%</dd></div><div><dt>mixed / unresolved</dt><dd id="prob-mixed">%.1f%%</dd></div><div><dt>p(doom)</dt><dd id="prob-doom">%.1f%%</dd></div></dl>'
        '<p id="target-verdict" class="target-verdict"></p></div>'
        '<div class="distribution-grid"><figure><figcaption>Distribution of the weakest need–holder coordinate</figcaption><div id="floor-histogram" class="floor-histogram" aria-label="Ten-bin histogram">%s</div><div class="axis"><span>0</span><span>need floor</span><span>1</span></div></figure>'
        '<figure><figcaption>Mean satisfaction by holder and need</figcaption><div class="matrix-scroll"><table id="needs-matrix"><thead><tr><th>Holder</th>%s</tr></thead><tbody>%s</tbody></table></div></figure></div>'
        '<aside class="model-boundary"><strong>What the formalism permits:</strong> coordination can pool capacity but can also overload a larger collective; technical choices alter named assumed parameters; shock can move mass into doom. '
        '<strong>What it does not permit:</strong> p(doom) = 1 − p(bloom), compensation between needs, or a graph relation masquerading as a measured effect.</aside>'
        '<section class="adverse-case" aria-labelledby="adverse-case-title"><h3 id="adverse-case-title">Constructed adverse case · coordination overload</h3>'
        '<p>Holding population (500), technical configuration (B11/B16), and shock (35%%) fixed, raising coordination investment from 50%% to 100%% lowers assumed collective capacity from %.1f%% to %.1f%% and moves p(bloom) from %.1f%% to %.1f%%. This is a falsification fixture for any interface that accidentally makes “more coordination” automatically better.</p></section>'
        '<dl class="typed-inputs"><div><dt>Population · integer</dt><dd>25, 100, 250, or 500 people; changes scale benefit, coordination load, and variance.</dd></div><div><dt>Coordination · bounded proportion</dt><dd>0–100%%; pools capacity and also creates population-sensitive overload.</dd></div><div><dt>Technical configuration · enum</dt><dd>baseline, trace (B11), public evidence (B11/B16), or funded care; changes declared assumed parameters only.</dd></div><div><dt>Adverse shock · bounded proportion</dt><dd>0%%, 35%%, or 70%%; reduces capacity and maintenance.</dd></div><div><dt>Decision target · probability</dt><dd>50–95%%; judges p(bloom) but never changes the generated distribution.</dd></div></dl>'
        '<details><summary>Model interface and region rules</summary><dl class="model-interface"><div><dt>Inputs</dt><dd>population, coordination, technical configuration, adverse shock, and a decision target.</dd></div><div><dt>Intermediate carrier</dt><dd>collective capacity: feasible, maintainable ability after scale, coordination load, technical support, and shock.</dd></div><div><dt>Outputs</dt><dd>separate holder × need distributions and probability mass in bloom, mixed, and doom regions.</dd></div><div><dt>Bloom</dt><dd>every need–holder coordinate clears the declared floor and maintenance persists.</dd></div><div><dt>Doom</dt><dd>a critical subsistence/protection or maintenance boundary is crossed. Ordinary failure and missing evidence remain mixed.</dd></div></dl></details>'
        '<script id="outcome-model-data" type="application/json">%s</script></section>' %
        (probs["bloom"] * 100, probs["mixed"] * 100, probs["doom"] * 100,
         probs["bloom"] * 100, probs["mixed"] * 100, probs["doom"] * 100,
         histogram, need_headers, holder_rows,
         adverse_moderate["capacity"] * 100, adverse_saturated["capacity"] * 100,
         adverse_moderate["probabilities"]["bloom"] * 100,
         adverse_saturated["probabilities"]["bloom"] * 100, data))


def render_static_outcome_space():
    """Render fixed teaching distributions with typed inputs and an adverse case."""
    specs = [
        ("explicit-alternative", "Explicit alternative", (100, 25, "baseline", 35)),
        ("coordinated", "Coordinated configuration", (500, 50, "evidence", 35)),
        ("adverse-overload", "Adverse case: coordination overload", (500, 100, "evidence", 35)),
    ]
    articles = []
    for scenario_id, title, inputs in specs:
        population, coordination, technology, shock = inputs
        result = outcome_model.scenario(*inputs)
        probabilities = result["probabilities"]
        masses = "".join(
            '<span class="mass %s" data-region="%s" data-probability="%.4f" '
            'style="width:%.2f%%"><b>%s</b> %.1f%%</span>' %
            (region, region, probabilities[region], probabilities[region] * 100,
             region, probabilities[region] * 100)
            for region in ("bloom", "mixed", "doom"))
        articles.append(
            '<article class="outcome-scenario" data-scenario="%s" data-population="%d" '
            'data-coordination="%d" data-technology="%s" data-shock="%d">'
            '<h3>%s</h3><dl class="typed-inputs">'
            '<div><dt>population <code>integer</code></dt><dd>%d people</dd></div>'
            '<div><dt>coordination <code>proportion</code></dt><dd>%d%%</dd></div>'
            '<div><dt>technology <code>enum</code></dt><dd>%s</dd></div>'
            '<div><dt>adverse shock <code>proportion</code></dt><dd>%d%%</dd></div>'
            '</dl><div class="static-distribution" aria-label="%s outcome distribution">%s</div></article>' %
            (scenario_id, population, coordination, technology, shock, html.escape(title),
             population, coordination, html.escape(outcome_model.TECHNOLOGIES[technology]["label"]),
             shock, html.escape(title), masses))
    return (
        '<section id="outcome-space" aria-labelledby="outcome-title" '
        'data-model-standing="synthetic-prior-predictive" data-fixture-id="common-light-synthetic-v1">'
        '<header><p class="section-number">Static summary · prior-predictive teaching fixture</p>'
        '<h2 id="outcome-title">How could collective capacity change the distribution of outcomes?</h2>'
        '<p>This finite model places collective capacity between individual capability and population outcomes. '
        '<strong>Synthetic prior-predictive teaching fixture — not an empirical estimate or forecast.</strong> '
        'Its coefficients and typed inputs are declared assumptions.</p></header>'
        '<div class="outcome-scenarios">%s</div>'
        '<aside class="model-boundary"><strong>Adverse case:</strong> at population 500, increasing coordination '
        'from 50%% to 100%% lowers synthetic bloom mass and raises doom mass because coordination load outruns '
        'maintenance. More coordination is therefore not assumed to be beneficial. <strong>Decision rule:</strong> '
        'Pr(B) &gt;= 0.95 is a selected threshold; none of these scenarios reaches it. p(doom) is not 1 − p(bloom), '
        'because mixed / unresolved mass is represented separately.</aside>'
        '</section>' % "".join(articles))


def render_evolution_wrapup():
    """Close the essay with checked synthetic search results and its missing port."""
    experiment = evolution_model.experiment(generations=5, survivors=4)
    rows = []
    for environment_id in ("small-pilot", "working-collective", "federated-network"):
        run = experiment["runs"][environment_id]
        best = run["history"][-1]["selected"][0]
        probabilities = best["probabilities"]
        rows.append(
            '<tr data-environment="%s"><th scope="row">%s</th><td>%s</td>'
            '<td>%.2f%%</td><td>%.2f%%</td><td>%.2f%%</td></tr>' %
            (environment_id, environment_id.replace("-", " ").title(),
             html.escape(best["genome/id"]), probabilities["bloom"] * 100,
             probabilities["mixed"] * 100, probabilities["doom"] * 100))
    current = outcome_model.scenario(100, 50, "evidence", 35)
    causes = current["doom_diagnostics"]["exclusive_causes"]
    with open(RIGHT_ACTION_RECEIPT, encoding="utf-8") as receipt_file:
        action_receipt = json.load(receipt_file)
    if action_receipt.get("standing") != "fixture-replayed-not-live-benefit-authority":
        raise ValueError("unexpected right-action Hazel receipt standing")
    with open(RIGHT_ACTION_RECEIPT, "rb") as receipt_bytes:
        receipt_sha = hashlib.sha256(receipt_bytes.read()).hexdigest()
    buildout = (
        '<figure id="action-buildout-diagram" aria-labelledby="action-buildout-title">'
        '<figcaption><span class="section-number">Typed construction diagram</span>'
        '<strong id="action-buildout-title">Which typed construction produces the 93.75%% synthetic result?</strong>'
        '<span>Synthesis runs left to right; checking the expected benefit runs right to left and returns residuals.</span></figcaption>'
        '<div class="action-derivation-scroll"><svg class="action-derivation" viewBox="0 0 1240 650" role="img" aria-label="Bidirectional right-action derivation from actions to an expected benefit and its residuals">'
        '<defs><marker id="action-arrow" markerWidth="8" markerHeight="8" refX="7" refY="4" orient="auto"><path d="M0 0L8 4L0 8Z"/></marker><marker id="action-check-arrow" markerWidth="8" markerHeight="8" refX="1" refY="4" orient="auto"><path d="M8 0L0 4L8 8Z"/></marker></defs>'
        '<text x="24" y="32" class="action-axis">SYNTHESIZE — what the construction provides →</text>'
        '<g class="action-term" data-term-id="work-events"><rect x="25" y="70" width="155" height="70"/><text x="102" y="98">work events</text><text x="102" y="121" class="action-type">Action</text></g>'
        '<g class="action-term" data-term-id="handoff"><rect x="225" y="70" width="170" height="70"/><text x="310" y="98">recorded handoff</text><text x="310" y="121" class="action-type">Action</text></g><path class="action-wire" data-combiner="sequence" d="M180 105H225"/><text x="202" y="91" class="action-op">sequence</text>'
        '<g class="action-term" data-term-id="trace"><rect x="440" y="70" width="165" height="70"/><text x="522" y="98">traceable work</text><text x="522" y="121" class="action-type">Claim</text></g><path class="action-wire" data-combiner="evidence" d="M395 105H440"/><text x="417" y="91" class="action-op">evidence</text>'
        '<g class="action-term" data-term-id="public-evidence"><rect x="650" y="70" width="175" height="70"/><text x="737" y="98">public evidence</text><text x="737" y="121" class="action-type">SupportedClaim</text></g><path class="action-wire" data-combiner="evidence" d="M605 105H650"/>'
        '<g class="action-term action-open" data-term-id="authority"><rect x="650" y="190" width="175" height="70"/><text x="737" y="218">◇ authority</text><text x="737" y="241" class="action-type">AuthorityResidual</text></g>'
        '<g class="action-term" data-term-id="funded-care"><rect x="870" y="190" width="160" height="70"/><text x="950" y="218">funded care</text><text x="950" y="241" class="action-type">Maintained</text></g><path class="action-wire action-prospective" data-combiner="contain" d="M825 225H870"/><text x="847" y="211" class="action-op">contain</text>'
        '<g class="action-term action-result" data-term-id="stewarded-capability"><rect x="870" y="70" width="185" height="70"/><text x="962" y="98">stewarded capacity</text><text x="962" y="121" class="action-type">Capability</text></g><path class="action-wire" data-combiner="parallel" d="M825 105H870"/><path class="action-wire" data-combiner="parallel" d="M950 190V140"/><text x="847" y="91" class="action-op">parallel</text>'
        '<g class="action-focus" data-term-id="benefit-for"><rect x="1090" y="70" width="125" height="70"/><text x="1152" y="98">BenefitFor</text><text x="1152" y="121" class="action-type">expected type</text></g><path class="action-wire" data-combiner="benefitPath" d="M1055 105H1090"/><text x="1072" y="91" class="action-op">benefitPath</text>'
        '<text x="24" y="325" class="action-axis">ANALYZE — what BenefitFor(holder) still requires ←</text><path class="action-check" d="M1152 150V360H962"/><text x="1055" y="348" class="action-op">check</text>'
        '<g class="action-residual"><path d="M780 385h250v78H780"/><text x="800" y="410">[ confirmation ]</text><text x="800" y="435">[ persistence · harm review ]</text></g><path class="action-check" d="M962 360V385"/>'
        '<g class="action-scenario"><rect x="25" y="505" width="525" height="105"/><text x="47" y="535">real model case · same context</text><text x="47" y="563">sequence + evidence · no funded care</text><text x="47" y="590">evidence@coord-50 → 60%% bloom · 38.75%% mixed · 1.25%% doom</text></g>'
        '<path class="action-delta" d="M550 557H682"/><text x="616" y="542" class="action-op">+ funded care assumption</text>'
        '<g class="action-scenario action-selected"><rect x="682" y="505" width="533" height="105"/><text x="704" y="535">constructed neighbour · same context</text><text x="704" y="563">parallel(evidence, funded care) = stewarded</text><text x="704" y="590">stewarded@coord-50 → 93.75%% bloom · 6.25%% mixed · 0%% doom</text></g></svg></div>'
        '<dl class="action-proof-key"><div><dt>Hazel checked</dt><dd><code>benefitPath</code> fixture '
        '(<code>fixture-replayed-not-live-benefit-authority</code>): residuals '
        'path observation, participant confirmation, and harm review; certification only when all are empty. '
        'Receipt <code>%s</code>.</dd></div>'
        '<div><dt>Exploratory construction</dt><dd>The nested action-language build and its concretizations are generated '
        'by the Emacs v0 workbench; they are not yet a Hazel-checked module.</dd></div>'
        '<div><dt>Synthetic outcome</dt><dd>The 93.75%% distribution comes from 160 deterministic prior-predictive draws '
        'for population 25, coordination 50%%, stewarded technology, and shock 35%%.</dd></div>'
        '<div><dt>Still open</dt><dd>The <code>sequence</code>, <code>evidence</code>, <code>contain</code>, and <code>parallel</code> derivation is a grammar projection, not yet executable Hazel. Community authority, user/contributor composition, observed capability persistence, '
        'participant confirmation, independent assessment, and harm observations.</dd></div></dl></figure>' % receipt_sha)
    return (
        '<section id="evolution-wrapup" aria-labelledby="evolution-wrapup-title" '
        'data-standing="synthetic-evolutionary-exploration-not-forecast">'
        '<header><p class="section-number">Wrap-up · construction search</p>'
        '<h2 id="evolution-wrapup-title">What did the synthetic search teach us—and what remains missing?</h2>'
        '<p>Five deterministic generations recombined adjacent technical configurations and coordination levels. '
        'The ordering favours higher synthetic bloom, then lower doom and mixed mass; it is an exploratory ordering, '
        'not a social-value score, empirical estimate, or recommendation.</p></header>'
        '<div class="evolution-scroll"><table><thead><tr><th>Fixed environment</th><th>Leading construction</th>'
        '<th>Bloom</th><th>Mixed</th><th>Doom</th></tr></thead><tbody>%s</tbody></table></div>'
        '%s<div class="wrapup-findings"><p><strong>Current 43.75%% construction:</strong> its 10 doomed draws are '
        '%d critical-need-only, %d maintenance-only, and %d compound. In this fixture, avoiding doom means examining '
        'the weakest holder–need boundary, not merely raising average capacity.</p>'
        '<p><strong>Missing population model:</strong> user/contributor composition → outcome parameters remains a '
        'typed missing port. Population size changes the synthetic result; contributor roles do not yet do so.</p></div>'
        '<p class="wrapup-boundary"><strong>Stop condition for this chapter:</strong> the page now demonstrates the '
        'benefit question, evidence boundary, construction comparison, adverse case, and an inspectable search. '
        'Real population effects require a preregistered pilot and independent observations; further synthetic '
        'elaboration is not evidence.</p></section>' %
        ("".join(rows), buildout, causes["critical-need-only"]["samples"],
         causes["maintenance-only"]["samples"], causes["compound"]["samples"]))


def render_capacity_herd(cards):
    """Tufte-informed small multiples derived from the checked typed edge lists."""
    exhibit = cards["pbloom-collaboration-exhibit"]
    catalogue = load_capacity_catalogue()
    edges = exhibit.capacity_edges
    def words(x):
        return x.replace("-possible", " enablement").replace("-", " ")
    def panel(story, title, subtitle, y0):
        es = edges[story]; x0 = 180
        nodes = []
        for src, dst, _, _ in es:
            if src not in nodes: nodes.append(src)
            if dst not in nodes: nodes.append(dst)
        dx = (1320 - x0) / (len(nodes) - 1)
        node_x = {node: int(x0 + i*dx) for i, node in enumerate(nodes)}
        title_y, note_y = ((20, 40) if story == "dallas" else (y0, y0 + 20))
        out = ['<g class="panel %s" aria-label="%s"><text class="panel-title" x="25" y="%d">%s</text>' %
               (story, html.escape(title), title_y, html.escape(title)),
               '<text class="panel-note" x="25" y="%d">%s</text>' % (note_y, html.escape(subtitle))]
        y = y0 + 100
        # A common four-lane geometry lets the reader recover the network topology across events.
        lanes = [("Rob", y-45), ("Joe", y-15), ("Murch", y+15), ("readers / communities", y+45)]
        lane_y = {name: ly for name, ly in lanes}
        for name, ly in lanes:
            out.append('<line class="lane" x1="25" y1="%d" x2="1360" y2="%d"/><text class="lane-label" x="25" y="%d">%s</text>' %
                       (ly, ly, ly-4, html.escape(name)))
        def node_y(node):
            if node in ("rob-transcription-problem",): return lane_y["Rob"]
            if node in ("murch-encouragement",): return lane_y["Murch"]
            if node in ("readable-ai-proofs", "fellowship-method-example", "later-community-benefits"):
                return lane_y["readers / communities"]
            if node in ("dallas-collaboration",): return (lane_y["Rob"] + lane_y["Joe"]) // 2
            if node in ("working-relationship-before-visit", "paid-joint-work", "santa-fe-information-exchange"):
                return (lane_y["Joe"] + lane_y["Murch"]) // 2
            if node == "murch-self-assessed-ability-plus-5-percent": return 610
            if node == "futon-tc-case": return (lane_y["Joe"] + lane_y["readers / communities"]) // 2
            return lane_y["Joe"]
        for i, (src, dst, status, beneficiaries) in enumerate(es):
            x1, x2 = node_x[src], node_x[dst]
            y1, y2 = node_y(src), node_y(dst)
            prospective = status == "prospective"
            out.append('<line class="semantic-edge causal %s" data-axis="time" data-edge-role="causal-progression" data-story="%s" data-step="%d" data-source="%s-%s" data-target="%s-%s" marker-end="url(#arrow)" x1="%d" y1="%d" x2="%d" y2="%d">'
                       '<title>%s: %s to %s</title></line>' %
                       ("prospective" if prospective else "realised", story, i+1, story, src, story, dst, x1, y1, x2, y2,
                        "prospective — not accomplished" if prospective else "realised/reported", words(src), words(dst)))
            # A pairing/handoff joins the relevant lanes at the event rather than enclosing it.
            if dst == "dallas-collaboration":
                out.append('<line class="pairing" data-axis="relation" data-edge-role="pairing" x1="%d" y1="%d" x2="%d" y2="%d"><title>Joe + Rob interact</title></line>' % (x2, lane_y["Rob"], x2, lane_y["Joe"]))
            if dst in ("working-relationship-before-visit", "santa-fe-information-exchange"):
                out.append('<line class="pairing" data-axis="relation" data-edge-role="pairing" x1="%d" y1="%d" x2="%d" y2="%d"><title>Joe + Murch interact</title></line>' % (x2, lane_y["Joe"], x2, lane_y["Murch"]))
        for i, node in enumerate(nodes):
            x = node_x[node]
            ny = node_y(node)
            last = i == len(nodes)-1
            label_y = ny + (30 if i % 2 else -18)
            label_x = x
            if story == "dallas":
                dallas_label_y = {
                    "rob-transcription-problem": 68,
                    "mfuton-ir-contribution": 190,
                    "paperprinter-possible": 240,
                }
                label_y = dallas_label_y.get(node, label_y)
                dallas_label_x = {"paperprinter-possible": 1160}
                label_x = dallas_label_x.get(node, x)
            if story == "santa":
                santa_label_y = {
                    "murch-encouragement": 477,
                    "proposal-quick-turnaround": 540,
                    "working-relationship-before-visit": 420,
                    "santa-fe-information-exchange": 600,
                    "paid-joint-work": 477,
                    "murch-self-assessed-ability-plus-5-percent": 650,
                    "futon-tc-case": 495,
                    "fellowship-method-example": 620,
                    "later-community-benefits": 525,
                }
                label_y = santa_label_y.get(node, label_y)
                santa_label_x = {
                    "working-relationship-before-visit": 800,
                    "fellowship-method-example": x - 77,
                }
                label_x = santa_label_x.get(node, x)
            if node in ("proposal-quick-turnaround", "working-relationship-before-visit"):
                label_y = santa_label_y.get(node, ny - 18) if story == "santa" else ny - 18
            if story != "santa" and node in ("paid-joint-work", "later-community-benefits"):
                label_y = ny + 30
            if story != "santa" and node == "futon-tc-case":
                label_y = ny - 18
            display = "Murch: self-assessed ability +5 percent" if node == "murch-self-assessed-ability-plus-5-percent" else words(node)
            label_words = display.split()
            if len(" ".join(label_words)) > 22:
                cut = max(1, len(label_words) // 2)
                lines = [" ".join(label_words[:cut]), " ".join(label_words[cut:])]
            else:
                lines = [" ".join(label_words)]
            tx = label_x
            tspans = "".join('<tspan x="%d"%s>%s</tspan>' %
                             (tx, ' dy="18"' if j else "", html.escape(line))
                             for j, line in enumerate(lines))
            node_id = "%s-%s" % (story, node)
            out.append('<circle class="semantic-node event" data-node-id="%s" cx="%d" cy="%d" r="3"/><text class="event-label" data-label-for="%s" x="%d" y="%d">%s</text>' %
                       (node_id, x, ny, node_id, tx, label_y, tspans))
        if story == "dallas":
            sx, sy, tx, ty = node_x["mfuton-ir-contribution"], node_y("mfuton-ir-contribution"), 1250, lane_y["Rob"]
            out.append('<path class="semantic-edge reported-effect realised" data-axis="time" data-edge-role="reported-outcome" data-source="dallas-mfuton-ir-contribution" data-target="dallas-rob-refactoring" marker-end="url(#arrow)" d="M %d %d Q 1050 105 %d %d"><title>Rob confirmed that the shared IR let him refactor a complex proof more effectively with Python.</title></path>' % (sx, sy, tx, ty))
            out.append('<circle class="semantic-node event" data-node-id="dallas-rob-refactoring" cx="%d" cy="%d" r="3"/><text class="effect-label" data-label-for="dallas-rob-refactoring" x="%d" y="70"><tspan x="%d">Rob: more effective complex-proof </tspan><tspan x="%d" dy="18">refactoring with Python</tspan></text>' % (tx, ty, tx, tx, tx))
        if story == "santa":
            out.append('<text class="motivation-label" x="560" y="650">paid-work possibility helped motivate the visit</text>')
        out.append('</g>')
        return "".join(out), {node: (node_x[node], node_y(node)) for node in nodes}
    dallas_html, dallas_pos = panel("dallas", "Dallas · Joe + Rob", "technical machinery continues into later proof work", 45)
    santa_html, santa_pos = panel("santa", "Santa Fe · Joe + Murch", "organisational case continues into fellowship method", 410)
    def node(node_id, x, y, label, cls="network-label"):
        return ('<circle class="semantic-node event" data-node-id="%s" cx="%d" cy="%d" r="3"/>'
                '<text class="%s" data-label-for="%s" x="%d" y="%d">%s</text>') % (
                    node_id, x, y, cls, node_id, x, y-12, html.escape(label))
    def path(source, target, d, status="realised", cls="network-edge", axis="time", role="causal-progression"):
        return '<path class="semantic-edge %s %s" data-axis="%s" data-edge-role="%s" data-source="%s" data-target="%s" marker-end="url(#arrow)" d="%s"/>' % (
            cls, status, axis, role, source, target, d)
    remote = ('<g class="remote-triad" aria-label="Joe, Rob and Murch in remote AI conversations">' +
              node("remote-rob", 850, 270, "Rob") + node("remote-joe", 930, 245, "Joe") +
              '<circle class="semantic-node event" data-node-id="remote-murch" cx="1010" cy="270" r="3"/>' +
              '<text class="network-label" data-label-for="remote-murch" x="1010" y="235">Murch</text>' +
              '<circle class="semantic-node event" data-node-id="remote-ai-conversation" cx="930" cy="320" r="3"/>' +
              '<text class="network-label" data-label-for="remote-ai-conversation" x="1170" y="325">later remote AI conversations</text>' +
              path("remote-rob", "remote-ai-conversation", "M 850 270 L 930 320", axis="relation", role="participant-spoke") +
              path("remote-joe", "remote-ai-conversation", "M 930 245 L 930 320", axis="relation", role="participant-spoke") +
              path("remote-murch", "remote-ai-conversation", "M 1010 270 L 930 320", axis="relation", role="participant-spoke") + '</g>' +
              path("dallas-paperprinter-possible", "remote-ai-conversation", "M %d %d C 1120 190,1030 275,930 320" % dallas_pos["paperprinter-possible"], cls="continuity", axis="panel-order", role="cross-panel-continuity") +
              path("remote-ai-conversation", "santa-working-relationship-before-visit", "M 930 320 C 650 300,350 520,%d %d" % santa_pos["working-relationship-before-visit"], cls="continuity", axis="panel-order", role="cross-panel-continuity") +
              '<text class="boundary" x="1030" y="385">discussion and reported enrichment; no consensus or mutual certificate claimed</text>')
    fellowship_x, fellowship_y = santa_pos["fellowship-method-example"]
    downstream = ('<circle class="semantic-node event" data-node-id="present-fellowship-method" cx="1300" cy="720" r="3"/>' +
                  '<text class="network-label convergence-label" data-label-for="present-fellowship-method" x="1195" y="700">present fellowship method / demo</text>' +
                  path("santa-fellowship-method-example", "present-fellowship-method", "M %d %d C 1250 630,1290 680,1300 720" % (fellowship_x, fellowship_y), cls="convergence") +
                  '<g class="apollo-branch" aria-label="Joe-reported Apollo networking call and prospective team-ups">' +
                  '<circle class="semantic-node event" data-node-id="apollo-call" cx="1100" cy="790" r="3"/>' +
                  '<text class="network-label" data-label-for="apollo-call" x="900" y="770">Joe + Murch + Judy · completed call</text>' +
                  path("present-fellowship-method", "apollo-call", "M 1300 720 C 1280 755,1190 770,1100 790", cls="apollo-call", axis="panel-order", role="cross-stage-continuity") +
                  node("apollo-team-up", 720, 860, "prospective Apollo team-up demo / adoption / results", "apollo-label") +
                  '<circle class="semantic-node event" data-node-id="apollo-fee-example" cx="1350" cy="860" r="3"/>' +
                  '<text class="apollo-label" data-label-for="apollo-fee-example" x="1250" y="890">Apollo example: newcomer tours ↔ reduced fees</text>' +
                  path("apollo-call", "apollo-team-up", "M 1100 790 C 990 815,850 840,720 860", "prospective", "apollo-prospective", "network", "prospective-branch") +
                  path("apollo-call", "apollo-fee-example", "M 1100 790 C 1190 820,1270 840,1350 860", "prospective", "apollo-prospective", "network", "prospective-branch") + '</g>')
    svg = ('<svg class="capacity-figure" viewBox="0 0 1400 900" role="img" '
           'aria-labelledby="figure-title figure-desc"><title id="figure-title">Two reciprocal capacity cascades</title>'
           '<desc id="figure-desc">Dallas and Santa Fe small multiples. Horizontal position is causal order. '
           'Solid paths are realised or reported; dotted paths are prospective and not accomplished.</desc>'
           '<defs><marker id="arrow" viewBox="0 0 6 6" refX="5" refY="3" markerWidth="5" markerHeight="5" orient="auto"><path d="M 0 0 L 6 3 L 0 6 Z"/></marker></defs>%s%s%s%s</svg>' %
           (dallas_html, remote, santa_html, downstream))
    svg = ('<div class="figure-scroll" role="region" aria-label="Value-creation network; scroll horizontally on narrow screens" tabindex="0">'
           '<p class="scroll-affordance">Scroll horizontally to follow the complete network →</p>%s</div>' % svg)
    script = """(function(){
var root=document.documentElement,body=document.body,steps=[].slice.call(document.querySelectorAll('.narrative-step'));
var play=document.getElementById('trace-paths'),reset=document.getElementById('trace-reset'),status=document.getElementById('trace-status');
var figure=document.querySelector('.capacity-figure'),nodes=figure?[].slice.call(figure.querySelectorAll('.semantic-node')):[];
var edges=figure?[].slice.call(figure.querySelectorAll('.semantic-edge')):[];
var timer=null,nextStep=1,manualUntil=0,delay=window.matchMedia('(prefers-reduced-motion: reduce)').matches?500:1400;
root.classList.add('essay-enhanced');
function activate(step){body.dataset.essayStep=step;steps.forEach(function(s){s.setAttribute('aria-current',String(s.dataset.essayStep===step));});}
function describe(step){return step==='1'?'Step 1 of 4: interactions create capacities and artifacts.':step==='2'?'Step 2 of 4: earlier effects enter later interactions and recombine.':step==='3'?'Step 3 of 4: prospective and evidence-blocked downstream benefits.':'Step 4 of 4: a completed Apollo conversation opens a prospective branch.';}
function stopGuided(label){if(timer){clearTimeout(timer);timer=null;}play.setAttribute('aria-pressed','false');play.textContent=label||'Resume guided trace';}
function advanceGuided(){
  if(nextStep>4){timer=null;play.setAttribute('aria-pressed','false');play.textContent='Replay guided trace';status.textContent='Guided trace complete. Step 4 remains selected; reset shows the full network.';nextStep=1;return;}
  var current=String(nextStep++);activate(current);status.textContent=describe(current);timer=setTimeout(advanceGuided,delay);
}
function startGuided(){if(timer){stopGuided();status.textContent='Guided trace paused at '+describe(body.dataset.essayStep||'1');return;}play.setAttribute('aria-pressed','true');play.textContent='Stop guided trace';advanceGuided();}
function nodeLabel(id){var label=figure&&figure.querySelector('[data-label-for="'+id+'"]');return label?label.textContent.replace(/\\s+/g,' ').trim():id.replace(/-/g,' ');}
function clearNodeFocus(){if(!figure)return;figure.classList.remove('has-node-focus');nodes.forEach(function(n){n.classList.remove('is-focused','is-neighbour');n.setAttribute('aria-pressed','false');});edges.forEach(function(e){e.classList.remove('is-connected');});}
function focusNode(node){
  if(!figure)return;var id=node.dataset.nodeId,incoming=0,outgoing=0,neighbours=[];
  clearNodeFocus();figure.classList.add('has-node-focus');node.classList.add('is-focused');node.setAttribute('aria-pressed','true');
  edges.forEach(function(e){var connected=e.dataset.source===id||e.dataset.target===id;if(!connected)return;e.classList.add('is-connected');if(e.dataset.source===id)outgoing++;if(e.dataset.target===id)incoming++;neighbours.push(e.dataset.source===id?e.dataset.target:e.dataset.source);});
  nodes.forEach(function(n){if(neighbours.indexOf(n.dataset.nodeId)>=0)n.classList.add('is-neighbour');});
  status.textContent='Focused on '+nodeLabel(id)+': '+incoming+' incoming and '+outgoing+' outgoing recorded relation'+(incoming+outgoing===1?'':'s')+'. Press Escape or Reset to show the full network.';
}
nodes.forEach(function(node){node.setAttribute('tabindex','0');node.setAttribute('role','button');node.setAttribute('aria-label','Inspect '+nodeLabel(node.dataset.nodeId));node.setAttribute('aria-pressed','false');node.addEventListener('click',function(){focusNode(node);});node.addEventListener('keydown',function(e){if(e.key==='Enter'||e.key===' '){e.preventDefault();focusNode(node);}if(e.key==='Escape'){clearNodeFocus();status.textContent='Full network shown.';}});});
steps.forEach(function(s){
  function choose(){manualUntil=Date.now()+700;activate(s.dataset.essayStep);nextStep=Number(s.dataset.essayStep)+1;status.textContent=describe(s.dataset.essayStep);}
  s.addEventListener('click',choose);s.addEventListener('focus',choose);
  s.addEventListener('keydown',function(e){if(e.key==='Enter'||e.key===' '){e.preventDefault();choose();}});
});
if('IntersectionObserver' in window){
  var observer=new IntersectionObserver(function(entries){if(timer||Date.now()<manualUntil)return;var seen=entries.filter(function(e){return e.isIntersecting;});if(seen[0])activate(seen[seen.length-1].target.dataset.essayStep);},{rootMargin:'-45% 0px -45% 0px',threshold:0});
  steps.forEach(function(s){observer.observe(s);});
}
play.addEventListener('click',function(){clearNodeFocus();startGuided();});
reset.addEventListener('click',function(){stopGuided('Play guided trace');clearNodeFocus();delete body.dataset.essayStep;nextStep=1;steps.forEach(function(s){s.removeAttribute('aria-current');});status.textContent='Reset: the complete network is shown.';});
})();
(function(){
var el=document.getElementById('catalogue-data');if(!el)return;
var data=JSON.parse(el.textContent),benefitSelect=document.getElementById('benefit-select'),itemSelect=document.getElementById('catalogue-select'),cards=document.getElementById('catalogue-cards'),directItems=document.getElementById('direct-items'),oneHopItems=document.getElementById('one-hop-items'),metadata=document.getElementById('benefit-metadata');
function esc(x){return String(x).replace(/[&<>"']/g,function(c){return{'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c];});}
function hops(row){return row.result==='direct'?1:2;}
function pathText(row,b){if(row.result==='direct')return row['item/id']+' directly builds '+b;if(row.result==='through-one-hop'){var e=(row['path/edges']||[]).find(function(x){return String(x.to||'').split(':').pop()===b;});if(e){var k=String(e.target||'missing capability').split(':').pop();return row['item/id']+' builds '+k+'; '+k+' enlarges '+b;}}return row['item/id']+' has missing path metadata for '+b;}
function adjacent(snapshot,id){var selected=snapshot.items.find(function(x){return x['item/id']===id;});if(!selected)return[];return snapshot.items.filter(function(x){return x['item/id']!==id;}).map(function(row){var shared=(selected.benefits||[]).filter(function(b){return(row.benefits||[]).indexOf(b)>=0;}).sort();return{row:row,shared:shared,combined_hops:hops(selected)+hops(row)};}).filter(function(x){return x.shared.length;}).sort(function(a,b){return b.shared.length-a.shared.length||a.combined_hops-b.combined_hops||a.row['item/id'].localeCompare(b.row['item/id']);}).slice(0,5);}
function groups(snapshot,b){var rows=snapshot.items.filter(function(x){return(x.result==='direct'||x.result==='through-one-hop')&&(x.benefits||[]).indexOf(b)>=0;});return{direct:rows.filter(function(x){return x.result==='direct';}).sort(function(a,c){return a['item/id'].localeCompare(c['item/id']);}),oneHop:rows.filter(function(x){return x.result==='through-one-hop';}).sort(function(a,c){return a['item/id'].localeCompare(c['item/id']);})};}
function rowHTML(row,b){return'<li data-item-id="'+esc(row['item/id'])+'"><strong>'+esc(row['item/id'])+'</strong><br><span class="relation-path">'+esc(pathText(row,b))+'</span></li>';}
function renderRelated(){var b=benefitSelect.value,selected=data.items.find(function(x){return x['item/id']===itemSelect.value;}),near=adjacent(data,itemSelect.value).filter(function(x){return x.shared.indexOf(b)>=0;});if(!near.length){cards.innerHTML='<p class="catalogue-empty">No adjacent item shares this recorded benefit.</p>';return;}cards.innerHTML=near.map(function(x){var sharedCapability='';if(selected.result==='through-one-hop'&&x.row.result==='through-one-hop'){var a=(selected['path/edges']||[]).find(function(e){return String(e.to||'').split(':').pop()===b;}),c=(x.row['path/edges']||[]).find(function(e){return String(e.to||'').split(':').pop()===b;});if(a&&c&&a.target===c.target)sharedCapability=' They also share intermediate capability '+String(a.target).split(':').pop()+'.';}return'<article class="alignment-card" data-item-id="'+esc(x.row['item/id'])+'"><h3>'+esc(x.row['item/id'])+'</h3><p><strong>Reason:</strong> serves the same recorded benefit.'+esc(sharedCapability)+'</p><p>Selected path: '+esc(pathText(selected,b))+'</p><p>Candidate path: '+esc(pathText(x.row,b))+'</p><p>Candidate standing: '+esc(x.row.result||'missing')+' · combined relation hops: '+x.combined_hops+'</p></article>';}).join('');}
function renderBenefit(){var b=benefitSelect.value,g=groups(data,b),m=data.benefits[b]||{};metadata.innerHTML='<h3>'+esc(b)+' — '+esc(m.title||'[missing benefit metadata]')+'</h3><p><strong>Beneficiary:</strong> '+esc(m.beneficiary||'[missing beneficiary metadata]')+'</p><p><strong>Gain:</strong> '+esc(m.gain||'[missing gain metadata]')+'</p>';directItems.innerHTML=g.direct.map(function(x){return rowHTML(x,b);}).join('')||'<li>No direct work item is recorded.</li>';oneHopItems.innerHTML=g.oneHop.map(function(x){return rowHTML(x,b);}).join('')||'<li>No one-hop work item is recorded.</li>';document.getElementById('direct-count').textContent='('+g.direct.length+')';document.getElementById('one-hop-count').textContent='('+g.oneHop.length+')';var prior=itemSelect.value,all=g.direct.concat(g.oneHop);itemSelect.innerHTML=all.map(function(x){return'<option value="'+esc(x['item/id'])+'">'+esc(x['item/id'])+'</option>';}).join('');itemSelect.value=all.some(function(x){return x['item/id']===prior;})?prior:(all.some(function(x){return x['item/id']==='E-daily-loop-burn-in';})?'E-daily-loop-burn-in':(all[0]&&all[0]['item/id']||''));renderRelated();}
window.capacityCatalogueModel={adjacent:adjacent,pathText:pathText,groups:groups};benefitSelect.addEventListener('change',renderBenefit);itemSelect.addEventListener('change',renderRelated);renderBenefit();
})();
(function(){
var el=document.getElementById('outcome-model-data');if(!el)return;
var data=JSON.parse(el.textContent),pop=document.getElementById('model-population'),coord=document.getElementById('model-coordination'),tech=document.getElementById('model-technology'),shock=document.getElementById('model-shock'),target=document.getElementById('model-target');
function pct(x){return (x*100).toFixed(1)+'%';}
function render(){
  coord.nextElementSibling.value=coord.value+'%';shock.nextElementSibling.value=shock.value+'%';target.nextElementSibling.value=target.value+'%';
  var key=[pop.value,coord.value,tech.value,shock.value].join('|'),row=data.rows[key];if(!row)return;
  ['bloom','mixed','doom'].forEach(function(region){var p=row.probabilities[region];document.querySelector('[data-region="'+region+'"]').style.width=(p*100)+'%';document.getElementById('prob-'+region).textContent=pct(p);});
  var goal=Number(target.value)/100,actual=row.probabilities.bloom,verdict=document.getElementById('target-verdict');verdict.dataset.met=String(actual>=goal);verdict.textContent=(actual>=goal?'Meets':'Misses')+' the '+target.value+'% decision target by '+Math.abs((actual-goal)*100).toFixed(1)+' percentage points. The target changes the decision rule, not the distribution.';
  var max=Math.max.apply(null,row.floor_histogram.concat([1]));document.getElementById('floor-histogram').innerHTML=row.floor_histogram.map(function(n,i){return'<span style="--n:'+n+';--max:'+max+'" title="'+n+' of 160 draws between '+(i/10).toFixed(1)+' and '+((i+1)/10).toFixed(1)+'"></span>';}).join('');
  var cells=document.querySelectorAll('#needs-matrix tbody td');row.means.forEach(function(holder,h){holder.forEach(function(value,n){var cell=cells[h*data.needs.length+n];cell.textContent=Math.round(value*100)+'%';cell.dataset.level=Math.round(value*4);});});
  document.getElementById('model-standing').innerHTML='<strong>Synthetic scenario:</strong> collective capacity '+Math.round(row.capacity*100)+'%; 160 deterministic prior-predictive draws. No empirical estimate.';
}
[pop,coord,tech,shock,target].forEach(function(control){control.addEventListener('input',render);control.addEventListener('change',render);});render();
})();"""
    style = """
.art-route{display:grid;grid-template-columns:minmax(0,48rem) minmax(12rem,18rem);gap:2rem;align-items:start}.art-route-copy>h2{margin-top:0}.art-route-copy>section{margin-top:2rem}.art-route figure{margin:0}.art-route img{display:block;width:100%;height:auto}.art-route figcaption{font:14px/1.35 Georgia,serif;color:#555;margin-top:.4rem}
.orientation{max-width:48rem;color:#555;font:14px/1.45 Georgia,serif;margin:1.1rem 0 .2rem}.orientation small{display:block;color:#777;font:10px/1.4 system-ui,sans-serif;text-transform:uppercase;letter-spacing:.06em}.orientation + .figure-scroll{margin-top:.35rem}.figure-scroll{overflow-x:auto;overscroll-behavior-inline:contain;border:1px solid #dfe5e7;border-radius:12px;background:linear-gradient(180deg,#f8fbfb 0%,#fff 42%,#fffaf3 100%);box-shadow:0 12px 32px rgba(30,48,55,.08)}.scroll-affordance{display:block;color:#596273;font-size:.85rem;margin:.2rem .75rem;position:sticky;left:.75rem;width:max-content}.figure-scroll:focus{outline:3px solid #4d8490;outline-offset:2px}
body{max-width:70rem;margin:auto;padding:1rem 1.25rem;font:16px/1.45 system-ui,sans-serif;color:#20242a}a{color:#174f86}h1{font:500 2rem/1.1 Georgia,serif;margin:.7rem 0}h2{font:500 1.45rem/1.2 Georgia,serif}.dek,.chapter-copy{max-width:48rem;color:#4e555e}.source-boundary{border-left:2px solid #999;padding-left:.8rem;color:#555}.essay-layout{display:grid;grid-template-columns:minmax(15rem,22rem) minmax(0,1fr);gap:2rem;align-items:start}.narrative{display:grid;gap:2rem;align-content:start}.narrative-step{padding:.75rem;border-top:3px solid #d7dfe1;border-radius:0 0 8px 8px;outline-offset:3px;transition:background .2s,border-color .2s,transform .2s}.narrative-step:hover{background:#f4f8f8;transform:translateY(-2px)}.narrative-step[aria-current="true"]{border-top-color:#16697a;background:#edf7f7}.narrative-step .step-no{font-size:.75rem;letter-spacing:.08em;text-transform:uppercase;color:#4f6970}.figure-column{position:sticky;top:.5rem;align-self:start}.trace-controls{display:flex;align-items:center;gap:.45rem;flex-wrap:wrap;margin-top:.7rem}.trace-status{min-height:1.5em;margin:.35rem 0;color:#36535a;font-size:.9rem}.capacity-figure{width:900px;max-width:none;height:auto;margin:.5rem 0}.lane{stroke:#dfe6e8;stroke-width:1}.lane-label{font:16px system-ui;fill:#697b80}.panel-title{font:600 19px Georgia,serif;fill:#173f49}.panel-note{font:16px system-ui;fill:#60767c}.semantic-edge{fill:none;stroke:#247486;stroke-width:1.7;pointer-events:none}.causal{stroke:#247486;stroke-width:1.8}.semantic-edge.prospective{stroke:#b36b16;stroke-width:1.8;stroke-dasharray:4 6}.reported-effect{fill:none;stroke:#6f5a9c;stroke-width:1.8}.effect-label,.motivation-label,.network-label,.convergence-label{font:16px system-ui;text-anchor:middle;fill:#23383d}.convergence-label{text-anchor:end}.pairing{stroke:#819398;stroke-width:1;pointer-events:none}.event{fill:#fff;stroke:#16697a;stroke-width:2.5;cursor:pointer;transition:r .15s,fill .15s,opacity .2s}.event:hover,.event:focus{r:7;fill:#dff4f2;outline:none}.event-label{font:16px system-ui;text-anchor:middle;fill:#172f35}.event-label.endpoint{text-anchor:end}.continuity,.convergence{stroke:#536f77;stroke-width:1.6}.boundary{font:16px Georgia,serif;text-anchor:middle;fill:#6a7375}.key{font-size:.9rem}.solid-key{border-top:3px solid #247486;display:inline-block;width:2.5rem;margin:0 .4rem}.dot-key{border-top:3px dotted #b36b16;display:inline-block;width:2.5rem;margin:0 .4rem}.qualifications{max-width:48rem;border-top:1px solid #bbb;padding-top:.6rem}button{font:inherit;background:#fff;border:1px solid #71858a;border-radius:5px;padding:.35rem .7rem}button:hover,button:focus{border-color:#16697a;background:#edf7f7}marker path{fill:context-stroke}
.capacity-figure.has-node-focus .semantic-edge,.capacity-figure.has-node-focus .semantic-node{opacity:.12}.capacity-figure.has-node-focus .semantic-edge.is-connected{opacity:1;stroke-width:3}.capacity-figure.has-node-focus .semantic-node.is-focused,.capacity-figure.has-node-focus .semantic-node.is-neighbour{opacity:1}.semantic-node.is-focused{r:8;fill:#ffe3b5;stroke:#9b5608}.semantic-node.is-neighbour{r:6;fill:#dff4f2}
.apollo-branch path{fill:none;stroke:#444;stroke-width:1.4}.apollo-branch .apollo-prospective{stroke:#777;stroke-dasharray:3 5}.apollo-label{font:16px system-ui;text-anchor:end}.essay-enhanced body[data-essay-step] .capacity-figure .causal,.essay-enhanced body[data-essay-step] .capacity-figure .pairing,.essay-enhanced body[data-essay-step] .capacity-figure .reported-effect,.essay-enhanced body[data-essay-step] .capacity-figure .murch-attestation,.essay-enhanced body[data-essay-step] .capacity-figure .continuity,.essay-enhanced body[data-essay-step] .capacity-figure .convergence,.essay-enhanced body[data-essay-step] .capacity-figure .apollo-branch{opacity:.18;transition:opacity .25s,stroke-width .25s}.essay-enhanced body[data-essay-step="1"] .capacity-figure .panel .causal.realised,.essay-enhanced body[data-essay-step="1"] .capacity-figure .pairing,.essay-enhanced body[data-essay-step="1"] .capacity-figure .reported-effect{opacity:1;stroke-width:2.6}.essay-enhanced body[data-essay-step="2"] .capacity-figure .continuity,.essay-enhanced body[data-essay-step="2"] .capacity-figure .convergence,.essay-enhanced body[data-essay-step="2"] .capacity-figure .murch-attestation{opacity:1}.essay-enhanced body[data-essay-step="3"] .capacity-figure .causal.prospective,.essay-enhanced body[data-essay-step="3"] .capacity-figure .continuity,.essay-enhanced body[data-essay-step="3"] .capacity-figure .convergence{opacity:1;stroke-width:2.6}.essay-enhanced body[data-essay-step="4"] .capacity-figure .apollo-branch,.essay-enhanced body[data-essay-step="4"] .capacity-figure .convergence{opacity:1}
@media(prefers-reduced-motion:reduce){*,*::before,*::after{scroll-behavior:auto!important;animation:none!important;transition:none!important}}
body{max-width:90rem}.capacity-figure{width:1400px}
.catalogue-pin{display:grid;grid-template-columns:max-content minmax(0,1fr);gap:.2rem .8rem;font-size:.85rem}.catalogue-pin dt{font-weight:600}.catalogue-pin dd{margin:0;overflow-wrap:anywhere}.catalogue-wheels{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:1rem;margin:1.6rem 0}.catalogue-wheel{min-width:0;border:1px solid #cfd7d9;border-radius:12px;background:#f8fbfb;padding:.8rem;box-shadow:0 6px 18px rgba(30,48,55,.06)}.catalogue-wheel>h3{margin:.1rem 0;font:500 1.25rem/1.2 Georgia,serif}.catalogue-wheel>p{min-height:2.8em;margin:.35rem 0;color:#596273;font-size:.85rem}.wheel-scroll{height:20rem;overflow-y:auto;overscroll-behavior:contain;scroll-snap-type:y mandatory;scrollbar-color:#7f989e #e5ecee;scrollbar-width:thin;border-top:1px solid #cfd7d9;border-bottom:1px solid #cfd7d9;padding:.15rem .5rem}.wheel-scroll:focus{outline:3px solid #4d8490;outline-offset:2px}.wheel-scroll>li,.wheel-scroll>.alignment-card{scroll-snap-align:start;scroll-margin-top:.15rem}.catalogue-wheel ul,#typed-gaps ul{padding-left:1.2rem}.catalogue-wheel li,#typed-gaps li{margin:0;padding:.6rem .1rem;border-bottom:1px solid #e0e6e8}.relation-path{color:#4e555e}.alignment-card{border-bottom:1px solid #d5dcde;padding:.65rem .15rem;max-width:60rem}.alignment-card h3{margin:.1rem 0;font-size:1rem}.alignment-card p{margin:.25rem 0;font-size:.85rem}#benefit-catalogue select{font:inherit;max-width:100%}
#speculative-mashups{margin:5rem calc(50% - 50vw) 3rem;padding:5rem max(1.25rem,calc((100vw - 90rem)/2));background:linear-gradient(180deg,#edf7f7,#fffaf3 44%,#f8fbfb);color:#20242a;position:relative;overflow:hidden;border-top:1px solid #cbd9da;border-bottom:1px solid #cbd9da}.mashup-header{position:relative;max-width:58rem}.section-number,.case-kicker{font:600 .72rem/1.2 system-ui,sans-serif;letter-spacing:.15em;text-transform:uppercase;color:#9b5608}.mashup-header h2{font:400 clamp(2.4rem,5vw,5.4rem)/.97 Georgia,serif;max-width:15ch;margin:.5rem 0 1.2rem;color:#173f49}.mashup-dek{font:1.12rem/1.55 system-ui,sans-serif;max-width:46rem;color:#4e555e}#speculative-mashups blockquote{position:relative;margin:3.5rem 0;padding:1.4rem 0 1.4rem 2rem;border-left:3px solid #b36b16;max-width:58rem}#speculative-mashups blockquote p{font:400 clamp(1.45rem,3vw,2.4rem)/1.2 Georgia,serif;margin:0;color:#173f49}#speculative-mashups blockquote cite{display:block;margin-top:1rem;font:normal .78rem/1.3 system-ui,sans-serif;text-transform:uppercase;letter-spacing:.1em}#speculative-mashups a{color:#174f86}.profile-strip{position:relative;border-top:1px solid #b9c9cc;border-bottom:1px solid #b9c9cc;padding:1rem 0 1.2rem;margin:3rem 0}.profile-strip>p{font-size:.75rem;text-transform:uppercase;letter-spacing:.12em;color:#60767c}.profile-strip ul{list-style:none;padding:0;display:grid;grid-template-columns:repeat(5,1fr);gap:1rem}.profile-strip li{display:flex;flex-direction:column;gap:.15rem}.profile-strip li span{font:1.3rem Georgia,serif;color:#173f49}.profile-strip li strong{font-size:.72rem;text-transform:uppercase;letter-spacing:.08em;color:#9b5608}.profile-strip li small{color:#596273}.mashup-grid{position:relative;display:grid;grid-template-columns:repeat(3,1fr);gap:1rem}.mashup-card{background:rgba(255,255,255,.88);padding:1.5rem;min-height:42rem;border:1px solid #cbd9da;border-radius:12px;box-shadow:0 10px 24px rgba(30,48,55,.07)}.mashup-card h3{font:400 2rem/1.1 Georgia,serif;margin:.45rem 0;color:#173f49}.case-purpose{color:#596273;min-height:3em}.mashup-card dl{margin:1.2rem 0}.mashup-card dl div{border-top:1px solid #d7e0e1;padding:.55rem 0}.mashup-card dt{font-size:.68rem;text-transform:uppercase;letter-spacing:.09em;color:#60767c}.mashup-card dd{margin:.2rem 0}.standing{color:#9b5608}.mini-cascade{margin:1.2rem 0}.mini-cascade h4,.open-ports h4{margin:0;font:600 .72rem/1.2 system-ui,sans-serif;letter-spacing:.1em;text-transform:uppercase;color:#76551c}.mini-cascade ol{list-style:none;padding:0;margin:.6rem 0}.cascade-node{position:relative;margin:0 0 0 1rem;padding:.45rem .45rem .7rem 1.35rem;border-left:2px solid #247486}.cascade-node:before{content:"";position:absolute;left:-.42rem;top:.55rem;width:.65rem;height:.65rem;border-radius:50%;background:#fff;border:2px solid #247486}.cascade-node:not(:last-child):after{content:"↓";position:absolute;left:-.31rem;bottom:-.45rem;color:#247486;background:#fff;font-size:.7rem}.cascade-node span{display:block;font-weight:600}.cascade-node small{color:#60767c;text-transform:uppercase;letter-spacing:.06em}.cascade-node.blocked-input,.cascade-node.refused-output{border-left-style:dashed;border-left-color:#a33}.cascade-node.blocked-input:before,.cascade-node.refused-output:before{border-color:#a33;background:#fff4f2}.cascade-node.prospective-benefit{border-left-style:dotted;border-left-color:#b36b16}.cascade-node.prospective-benefit:before{border-color:#b36b16;background:#fff8e9}.open-ports{border:1px solid #d9b46a;background:#fffaf0;padding:.8rem;margin:1.1rem 0}.open-ports ul{padding-left:1.1rem;margin:.5rem 0 0}.case-consequence{font-size:.9rem;color:#4e555e}
.flyaway{max-width:64rem;margin:5rem auto;padding:3rem clamp(1.5rem,6vw,5rem);background:linear-gradient(135deg,#f8fbfb,#fffaf3);border-top:1px solid #b9c9cc;border-bottom:1px solid #b9c9cc;box-shadow:0 14px 36px rgba(30,48,55,.06)}.flyaway-label{font:600 .72rem/1.2 system-ui,sans-serif;letter-spacing:.15em;text-transform:uppercase;color:#9b5608}.flyaway h2{font:400 clamp(1.8rem,4vw,3.4rem)/1.05 Georgia,serif;color:#173f49;max-width:18ch;margin:.5rem 0 1rem}.flyaway>p:last-child{font:1.15rem/1.6 Georgia,serif;max-width:48rem;color:#384b50}.flyaway[data-transition="2"]{transform:translateX(4vw)}.flyaway[data-transition="3"]{transform:translateX(-4vw)}
#catalogue-bridge{max-width:62rem;margin:4rem auto 2rem;padding:2rem 2.5rem;border-left:4px solid #247486;background:#f8fbfb}#catalogue-bridge h2{font:400 2rem/1.15 Georgia,serif;color:#173f49;margin:.5rem 0 1rem}#catalogue-bridge>p:not(.flyaway-label){max-width:52rem;color:#384b50}
#gap-closing{margin:4rem auto;max-width:74rem;padding:2.5rem;border:1px solid #b9c9cc;background:#fff}#gap-closing>header{max-width:62rem}#gap-closing h2{font-size:2.2rem;color:#173f49}.decision-dek{font:1.08rem/1.55 Georgia,serif;color:#384b50}.two-gaps-title{font:400 1.8rem/1.2 Georgia,serif;color:#173f49;margin:3rem 0 1rem}.gap-columns{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:1px;background:#b9c9cc;border:1px solid #b9c9cc;margin:0 0 2rem}.gap-columns article{background:#f8fbfb;padding:1.5rem}.gap-columns article[data-gap="capital"]{background:#fffaf0}.gap-columns h3{font:400 1.65rem/1.15 Georgia,serif;color:#173f49;margin:.1rem 0 .7rem}.gap-columns ul{padding-left:1.2rem}.gap-next{border-left:3px solid #b36b16;padding:.4rem 0 .4rem 1rem;max-width:58rem}.stewardship dd{color:#8a3d32}
.formal-model{margin:3rem 0;padding:2rem;border:1px solid #b9c9cc;background:#f8fbfb}.formal-model>header{max-width:62rem}.formal-model h3{font:400 2rem/1.15 Georgia,serif;color:#173f49;margin:.4rem 0}.estimand{font:1rem/1.55 ui-monospace,monospace;color:#795400;overflow-wrap:anywhere;background:#fffaf0;padding:.8rem;border-left:3px solid #b36b16}.estimand-key{display:grid;grid-template-columns:repeat(5,minmax(0,1fr));gap:1px;background:#cbd9da;border:1px solid #cbd9da;margin:1.5rem 0}.estimand-key div{background:#fff;padding:.8rem}.estimand-key dt,.worked-estimand dt{font:600 .72rem/1.2 system-ui,sans-serif;letter-spacing:.07em;text-transform:uppercase;color:#76551c}.estimand-key dd,.worked-estimand dd{margin:.25rem 0;color:#384b50;font-size:.88rem}.worked-estimand{background:#fff;padding:1.4rem;border:1px solid #cbd9da}.worked-estimand h4,.causal-route h4,.evidence-ladder h4{font:400 1.35rem/1.2 Georgia,serif;color:#173f49;margin:.25rem 0 1rem}.worked-estimand>dl{display:grid;grid-template-columns:repeat(5,minmax(0,1fr));gap:.8rem}.counterfactual{display:grid;grid-template-columns:1fr 1fr;gap:1px;background:#b9c9cc;border:1px solid #b9c9cc;margin:1.2rem 0}.counterfactual section{background:#edf7f7;padding:1rem}.counterfactual section[data-arm="alternative"]{background:#fffaf0}.counterfactual h5{font-size:.82rem;margin:0 0 .4rem;text-transform:uppercase;letter-spacing:.05em;color:#173f49}.contrast-output{border-top:1px solid #cbd9da;padding-top:.8rem}.contrast-output span{color:#a33;font-weight:600}.causal-route{margin:2rem 0}.causal-route ol{display:grid;grid-template-columns:repeat(5,minmax(0,1fr));list-style:none;padding:0;gap:.7rem}.causal-route li{position:relative;padding:.8rem;border-top:3px solid #247486;background:#fff}.causal-route li:not(:last-child):after{content:"→";position:absolute;right:-.65rem;top:1.3rem;color:#247486;z-index:1}.causal-route li:last-child{border-top-color:#a33}.causal-route strong,.causal-route span{display:block}.causal-route span{font-size:.82rem;color:#596273;margin-top:.3rem}.vector-boundary{border-left:3px solid #a33;padding:.5rem 0 .5rem 1rem}.evidence-ladder{margin-top:2rem}.evidence-ladder ol{list-style:none;padding:0;margin:0}.evidence-ladder li{display:grid;grid-template-columns:12rem 1fr;border-top:1px solid #d4dddd;padding:.55rem 0;color:#7a8385}.evidence-ladder li.current{color:#20242a;border-top-color:#b36b16}.evidence-ladder li span{font-size:.85rem}.claim-boundary{margin:1rem 0 0;padding-top:1rem;border-top:1px solid #b9c9cc;color:#4e555e}
.estimation-readiness{margin:1.5rem 0;background:#fff;padding:1.4rem;border:1px solid #cbd9da}.estimation-readiness h4{font:400 1.35rem/1.2 Georgia,serif;color:#173f49;margin:.25rem 0}.estimation-readiness header>p:last-child{color:#596273}.readiness-scroll{overflow-x:auto}.estimation-readiness table{width:100%;border-collapse:collapse;font-size:.85rem}.estimation-readiness th,.estimation-readiness td{text-align:left;vertical-align:top;padding:.65rem;border-top:1px solid #d4dddd}.estimation-readiness thead th{font-size:.7rem;text-transform:uppercase;letter-spacing:.06em;color:#596273}.estimation-readiness tbody th{min-width:10rem}.estimation-readiness td:nth-child(3),.estimation-readiness td:nth-child(4){min-width:15rem}.estimation-readiness [data-readiness]{display:inline-block;padding:.18rem .45rem;border-radius:1rem;font-size:.7rem;font-weight:700;text-transform:uppercase;letter-spacing:.04em}.estimation-readiness [data-readiness="specified"]{background:#dceeee;color:#175364}.estimation-readiness [data-readiness="provisional"]{background:#fff0cd;color:#76551c}.estimation-readiness [data-readiness="missing"]{background:#fde1dc;color:#8a3027}.readiness-boundary{border-left:3px solid #b36b16;padding:.4rem 0 .4rem 1rem}
.ecosystem-decisions{margin:3rem 0;padding:2rem;border:1px solid #b9c9cc;background:#fffaf0}.ecosystem-decisions>header{max-width:62rem}.ecosystem-decisions h3{font:400 2rem/1.15 Georgia,serif;color:#173f49;margin:.4rem 0}.ecosystem-scroll{overflow-x:auto;margin-top:1.5rem}.ecosystem-decisions table{width:100%;border-collapse:collapse;background:#fff;font-size:.82rem}.ecosystem-decisions th,.ecosystem-decisions td{text-align:left;vertical-align:top;padding:.75rem;border:1px solid #d4dddd;min-width:10rem}.ecosystem-decisions thead th{font-size:.7rem;text-transform:uppercase;letter-spacing:.06em;color:#596273}.ecosystem-decisions tbody th{color:#173f49}.ecosystem-decisions [data-effect="direct"]{background:#edf7f7}.ecosystem-decisions [data-effect="spillover"]{background:#fff7e6}.ecosystem-decisions [data-effect="limited"]{background:#f2f2f2;color:#596273}.ecosystem-boundary{display:grid;grid-template-columns:1fr 1fr;gap:1rem;margin-top:1.5rem}.ecosystem-boundary p{margin:0;padding:1rem;border-left:3px solid #247486;background:#fff}.ecosystem-boundary p:last-child{border-left-color:#b36b16}
@media(min-width:1200px){body{max-width:94rem}.essay-layout{display:flex;flex-direction:column;gap:1rem}.narrative{grid-template-columns:repeat(4,minmax(0,1fr));gap:1.25rem}.figure-column{position:static;width:100%}.figure-scroll{width:100%}.scroll-affordance{display:none}}
@media(max-width:800px){.art-route{grid-template-columns:1fr}.art-route figure{max-width:28rem}.essay-layout{display:block}.narrative{gap:1rem}.figure-column{position:static}.catalogue-wheels{grid-template-columns:1fr}.wheel-scroll{height:14rem}.profile-strip ul,.mashup-grid,.gap-columns,.estimand-key,.worked-estimand>dl,.counterfactual,.causal-route ol,.ecosystem-boundary{grid-template-columns:1fr}.mashup-card{min-height:0}.mashup-header h2{font-size:2.7rem}.flyaway{transform:none!important;margin:3rem 0;padding:2rem 1.25rem}#gap-closing,.formal-model,.ecosystem-decisions{padding:1.5rem}.causal-route li:not(:last-child):after{content:"↓";right:auto;left:1rem;top:auto;bottom:-.7rem}.evidence-ladder li{grid-template-columns:1fr}}
"""
    style += """
#outcome-space{margin:4rem auto;padding:2.5rem;background:#f4f8f6;border:1px solid #aebfba}#outcome-space>header{max-width:62rem}#outcome-space h2{font:400 clamp(2rem,4vw,3.2rem)/1.05 Georgia,serif;color:#173f49}.outcome-controls{display:grid;grid-template-columns:repeat(5,minmax(0,1fr));gap:1px;background:#aebfba;border:1px solid #aebfba;margin:2rem 0}.outcome-controls label{display:flex;flex-direction:column;gap:.55rem;background:#fff;padding:1rem;font-size:.78rem;font-weight:700;color:#384b50}.outcome-controls select,.outcome-controls input{width:100%}.outcome-controls output{font:600 1rem Georgia,serif;color:#173f49}.outcome-probabilities{background:#fff;padding:1.5rem;border:1px solid #cbd9da}.probability-bar{height:2.2rem;display:flex;overflow:hidden;border-radius:.3rem;background:#eee}.probability-bar span{display:block;min-width:0;transition:width .25s}.probability-bar [data-region="bloom"]{background:#31806e}.probability-bar [data-region="mixed"]{background:#d9aa48}.probability-bar [data-region="doom"]{background:#9e4b46}.outcome-probabilities dl{display:grid;grid-template-columns:repeat(3,1fr);gap:1rem}.outcome-probabilities dl div{border-top:4px solid #31806e;padding-top:.45rem}.outcome-probabilities dl div:nth-child(2){border-color:#d9aa48}.outcome-probabilities dl div:nth-child(3){border-color:#9e4b46}.outcome-probabilities dt{text-transform:uppercase;letter-spacing:.07em;font-size:.72rem}.outcome-probabilities dd{font:400 2rem Georgia,serif;margin:0}.target-verdict{border-left:3px solid #9e4b46;padding-left:.8rem}.target-verdict[data-met="true"]{border-color:#31806e}.distribution-grid{display:grid;grid-template-columns:minmax(18rem,.7fr) minmax(30rem,1.3fr);gap:1.5rem;margin:1.5rem 0}.distribution-grid figure{margin:0;background:#fff;padding:1rem;border:1px solid #cbd9da}.distribution-grid figcaption{font:600 1rem Georgia,serif;margin-bottom:1rem}.floor-histogram{height:13rem;display:flex;align-items:end;gap:3px;border-bottom:1px solid #60767c}.floor-histogram span{flex:1;height:calc(var(--n) / var(--max, 160) * 100%);min-height:1px;background:#247486}.axis{display:flex;justify-content:space-between;font-size:.7rem;color:#596273}.matrix-scroll{overflow:auto}#needs-matrix{border-collapse:collapse;font-size:.68rem;width:100%}#needs-matrix th,#needs-matrix td{padding:.45rem .3rem;border:2px solid #fff;text-align:center}#needs-matrix th{font-weight:600}#needs-matrix td[data-level="0"]{background:#f4d8d2}#needs-matrix td[data-level="1"]{background:#f5e5bb}#needs-matrix td[data-level="2"]{background:#e8e8c8}#needs-matrix td[data-level="3"]{background:#c9e2d9}#needs-matrix td[data-level="4"]{background:#82bbaa}.model-boundary{background:#fffaf0;border-left:4px solid #b36b16;padding:1rem;margin:1.5rem 0}.adverse-case{background:#fff;border-left:4px solid #9e4b46;padding:1rem 1.25rem}.adverse-case h3{margin:.1rem 0 .4rem;color:#703632}.typed-inputs{display:grid;grid-template-columns:repeat(5,1fr);gap:1px;background:#aebfba;border:1px solid #aebfba;margin:1.5rem 0}.typed-inputs div{background:#fff;padding:1rem}.typed-inputs dt{font-weight:700;color:#173f49}.typed-inputs dd{margin:.35rem 0;font-size:.82rem;color:#4e555e}.model-interface{display:grid;grid-template-columns:repeat(2,1fr);gap:1rem}.model-interface div{background:#fff;padding:1rem}.model-interface dt{font-weight:700}.model-interface dd{margin:.3rem 0 0}@media(max-width:900px){.outcome-controls,.typed-inputs{grid-template-columns:1fr 1fr}.distribution-grid{grid-template-columns:1fr}}@media(max-width:560px){#outcome-space{padding:1.2rem}.outcome-controls,.typed-inputs{grid-template-columns:1fr}.outcome-probabilities dl,.model-interface{grid-template-columns:1fr}}
.outcome-scenarios{display:grid;gap:1.25rem;margin:2rem 0}.outcome-scenario{background:#fff;padding:1.25rem;border:1px solid #cbd9da}.outcome-scenario h3{margin:.1rem 0 .8rem}.outcome-scenario .typed-inputs{grid-template-columns:repeat(4,minmax(0,1fr));margin:.75rem 0}.static-distribution{display:flex;min-height:3.2rem;overflow:hidden}.static-distribution .mass{display:flex;flex-direction:column;justify-content:center;min-width:0;padding:.3rem .5rem;color:#102b30;font-size:.76rem}.static-distribution .bloom{background:#8fc8b9}.static-distribution .mixed{background:#efd48e}.static-distribution .doom{background:#dfa29d}@media(max-width:700px){.outcome-scenario .typed-inputs{grid-template-columns:1fr 1fr}.static-distribution{display:grid;overflow:visible}.static-distribution .mass{width:auto!important}}
#evolution-wrapup{margin:4rem auto 2rem;max-width:74rem;padding:2.5rem;border-top:4px solid #173f49;background:#f8fbfb}#evolution-wrapup>header{max-width:60rem}#evolution-wrapup h2{font:400 2.2rem/1.1 Georgia,serif;color:#173f49}.evolution-scroll{overflow-x:auto}.evolution-scroll table{border-collapse:collapse;width:100%;background:#fff}.evolution-scroll th,.evolution-scroll td{text-align:left;padding:.75rem;border-top:1px solid #cbd9da;white-space:nowrap}.wrapup-findings{display:grid;grid-template-columns:1fr 1fr;gap:1rem;margin:1.5rem 0}.wrapup-findings p{margin:0;padding:1rem;background:#fff;border-left:3px solid #247486}.wrapup-boundary{border-left:3px solid #b36b16;padding:.6rem 0 .6rem 1rem;max-width:60rem}@media(max-width:700px){#evolution-wrapup{padding:1.25rem}.wrapup-findings{grid-template-columns:1fr}}
.sideroom-map{display:flex;flex-wrap:wrap;gap:.55rem;margin:1.5rem 0 2.5rem;padding:1rem;border-top:1px solid #b9c9cc;border-bottom:1px solid #b9c9cc}.sideroom-map strong{flex-basis:100%;font:600 .75rem system-ui;letter-spacing:.1em;text-transform:uppercase;color:#596273}.sideroom-map a{padding:.35rem .65rem;background:#edf7f7;border-radius:1rem;text-decoration:none}.sideroom{margin:1rem 0;border-left:3px solid #247486;background:#f8fbfb;padding:.65rem 1rem}.sideroom>summary{cursor:pointer;font-weight:700;color:#173f49}.sideroom[open]>summary{margin-bottom:.8rem}.operation-sideroom{border-left-color:#b36b16}.selection-account{margin:1rem 0;padding:.8rem;border-left:3px solid #b36b16;background:#fffaf0}.composition-sideroom{grid-column:1/-1}.composition-sideroom .mashup-card{border:0;margin-top:.7rem}
#action-buildout-diagram{margin:2rem 0;padding:1.25rem;background:#fff;border:1px solid #b9c9cc}#action-buildout-diagram figcaption{display:flex;flex-direction:column;gap:.3rem;margin-bottom:1.2rem}#action-buildout-diagram figcaption strong{font:400 1.5rem/1.15 Georgia,serif;color:#173f49}.action-buildout{display:grid;grid-template-columns:1fr 1fr;gap:1rem}.action-branch{display:flex;align-items:stretch;gap:.45rem}.action-branch i{align-self:center;font-style:normal;color:#247486}.action-node{display:flex;flex:1;min-width:0;flex-direction:column;justify-content:center;padding:.7rem;border-top:3px solid #247486;background:#edf7f7;font-weight:650}.action-node small{font-weight:400;color:#596273;margin-top:.25rem}.action-hole{border:2px dashed #b36b16;background:#fffaf0}.action-combine{grid-column:1/-1;display:flex;align-items:baseline;justify-content:center;gap:.7rem;padding:.7rem;border-top:1px solid #8da1a6;border-bottom:1px solid #8da1a6}.action-combine span{color:#596273}.action-outcomes{grid-column:1/-1;display:grid;grid-template-columns:93.75fr 6.25fr minmax(4rem,0fr);min-height:4rem}.action-outcomes span{display:flex;flex-direction:column;justify-content:center;padding:.45rem;min-width:0}.action-outcomes .bloom{background:#8fc8b9}.action-outcomes .mixed{background:#efd48e}.action-outcomes .doom{background:#dfa29d}.action-proof-key{display:grid;grid-template-columns:1fr 1fr;gap:1px;background:#cbd9da;margin:1.25rem 0 0}.action-proof-key div{background:#f8fbfb;padding:.8rem}.action-proof-key dt{font-weight:700;color:#173f49}.action-proof-key dd{margin:.25rem 0;font-size:.86rem;color:#384b50}@media(max-width:700px){.action-buildout,.action-proof-key{grid-template-columns:1fr}.action-branch{flex-direction:column}.action-branch i{transform:rotate(90deg)}.action-outcomes{grid-template-columns:1fr}.action-combine,.action-outcomes{grid-column:1}.action-outcomes span{min-height:3rem}}
.action-derivation-scroll{overflow-x:auto}.action-derivation{display:block;width:100%;min-width:1120px;height:auto;background:#fbfdfd}.action-term rect,.action-focus rect{fill:#edf7f7;stroke:#247486;stroke-width:2}.action-term text,.action-focus text{text-anchor:middle;font-size:16px}.action-term .action-type,.action-focus .action-type{font-size:14px;fill:#53666b}.action-open rect{fill:#fffaf0;stroke:#b36b16;stroke-dasharray:8 5}.action-result rect{stroke-width:4}.action-focus rect{fill:#fff;stroke:#202b2e;stroke-width:3}.action-wire,.action-delta{fill:none;stroke:#247486;stroke-width:2.5;marker-end:url(#action-arrow)}.action-prospective{stroke:#b36b16;stroke-dasharray:8 5}.action-check{fill:none;stroke:#8b2f3c;stroke-width:2.5;stroke-dasharray:5 4;marker-end:url(#action-check-arrow)}.action-axis{font-size:16px;font-weight:700;letter-spacing:.04em;fill:#173f49}.action-op{font-size:13px;text-anchor:middle;fill:#384b50}.action-residual path{fill:none;stroke:#8b2f3c;stroke-width:3}.action-residual text{font-size:16px;fill:#8b2f3c}.action-scenario rect{fill:#f4f7f7;stroke:#82969b}.action-scenario text{font-size:16px}.action-scenario text:first-of-type{font-weight:700;fill:#173f49}.action-selected rect{fill:#e2f2eb;stroke:#247486;stroke-width:3}.action-delta{stroke:#b36b16}
"""
    catalogue_html = render_capacity_catalogue(catalogue)
    catalogue_bridge = render_catalogue_bridge()
    mashup_html = render_mashup_examples()
    flyaways = [render_flyaway(i) for i in (1, 2, 3)]
    gap_closing = render_gap_closing()
    outcome_space = render_static_outcome_space()
    evolution_wrapup = render_evolution_wrapup()
    return ('<!doctype html><!-- Prose authority: /home/joe/mozilla-fellowship-draft-v3.md; chapter contract: Joe operator turn, 2026-12-16. -->'
            '<html lang="en" data-prose-source="/home/joe/mozilla-fellowship-draft-v3.md"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">'
            '<title>Value flowing through a small interaction network</title><style>%s</style></head><body><main>'
            '<p><a href="cascade-live.html#pbloom-collaboration-exhibit">← Evidence and certification detail</a></p>'
            '<article id="chapter-1" aria-labelledby="chapter-title"><header><p>Part 1 · Beneficial cascades</p>'
            '<h1 id="chapter-title">How does benefit arise through interactions?</h1>'
            '<p class="dek">FUTON is an inspectable workbench where groups can see what work is available, what has been done, and who could benefit before deciding what to do next.</p></header>'
            '<section class="art-route" aria-labelledby="route-title"><div class="art-route-copy"><h2 id="route-title">From an artwork to an empirical question</h2>'
            '<p class="chapter-copy"><a href="https://oaggao.ca/visit/arts-corridor/">Rich Loen’s Ottawa public artwork <em>Kindness Cascade</em></a> was the route by which Joe encountered Fowler and Christakis’s study, <a href="https://arxiv.org/abs/0908.3497"><em>Cooperative Behavior Cascades in Human Social Networks</em></a>. The artwork offers a public metaphor; the paper reports an empirical result. Neither, by itself, demonstrates the benefits shown in the worked example below.</p>'
            '<section aria-labelledby="workbench-title"><h2 id="workbench-title">A workbench for beneficial cascades</h2>'
            '<p class="chapter-copy">FUTON asks groups to create, discover, inhabit, and inspect beneficial cascades. It records missions, specifications, evidence, and human–agent interactions. Activity, adoption, and contribution are not automatically benefit: unsupported claims and possible harms stay visible rather than being coloured green.</p></section></div>'
            '<figure id="kindness-cascade-photo"><img src="%s" width="1380" height="1545" loading="eager" decoding="async" alt="Branching black paths connect coloured circular nodes in Rich Loen’s Kindness Cascade artwork."><figcaption>Kindness Cascade 2026, Rich Loen — photograph by Joe Corneli</figcaption></figure></section>'
            '<nav class="sideroom-map" aria-label="Optional rooms off the main argument"><strong>Optional siderooms</strong>'
            '<a href="#catalogue-operation">Catalogue operation</a><a href="#catalogue-evidence">Evidence pins</a>'
            '<a href="#speculative-mashups">Composition workshop</a><a href="#action-buildout-diagram">Hazel derivation</a></nav>%s'
            '<section aria-labelledby="example-title"><p class="section-number">Part 2 · Representation</p><h2 id="example-title">How can we represent the capacities that interactions produce?</h2>'
            '<p class="dek"><strong>Worked example:</strong> Dallas, remote conversations, and Santa Fe.</p>'
            '<p class="dek">A small operator-reported slice of an emergent value-creation network: Dallas happened first; later remote AI conversations connected Joe, Rob and Murch; Santa Fe followed. Earlier capacities, artifacts and ideas can enter later pairings. No consensus or independently verified mutual benefit is claimed. Position means order only; no width or colour represents benefit magnitude or probability.</p>'
            '<p class="key"><span class="solid-key"></span>realised / reported &nbsp; <span class="dot-key"></span>prospective — not accomplished</p>'
            '<p class="orientation"><small>Orientation, not an empirical conclusion.</small> This is a small example of one way to look at the benefits created through different kinds of interaction. The participants could be people or systems. We want to understand how value is created, carried, and changed as it flows through these interactions.</p>'
            '<div class="essay-layout"><div class="narrative" aria-label="Four readings of the network">'
            '<section class="narrative-step" tabindex="0" data-essay-step="1"><span class="step-no">Step 1</span><h2>Interactions create capacities and artifacts</h2><p>In Dallas, joint work on the Lean-to-Python problem produced understanding and reusable IR machinery. Rob confirmed that the shared IR let him refactor a complex proof more effectively with Python.</p></section>'
            '<section class="narrative-step" tabindex="0" data-essay-step="2"><span class="step-no">Step 2</span><h2>Earlier effects can recombine</h2><p>Technical machinery from Dallas, later three-person conversations, and the organisational case developed around Santa Fe feed the present fellowship method. Murch’s self-assessment is that working together pushed his ability up by 5 percent.</p></section>'
            '<section class="narrative-step" tabindex="0" data-essay-step="3"><span class="step-no">Step 3</span><h2>Possible benefit is not accomplished benefit</h2><p>Dotted paths mark possibilities. The possibility of paid joint work helped motivate setting up the Santa Fe visit for information exchange. Actual paid joint work is a separate possible later benefit and has not been accomplished. Evidence gaps and harm checks still block both mutual-benefit certificates.</p></section>'
            '<section class="narrative-step" tabindex="0" data-essay-step="4"><span class="step-no">Step 4</span><h2>The demo enters its own benefit story</h2><p>During the Santa Fe week, Joe and Murch’s first networking call was with Judy Zhou. Joe reports that Judy described newcomer tours in exchange for reduced membership fees as an existing Apollo Commons practice and an example for examining useful team-ups. That practice is not independently verified here. Using it in the FUTON demo, adoption, quantified benefit, and resulting effects remain prospective.</p></section>'
            '</div><div class="figure-column">%s'
            '<div class="trace-controls"><button id="trace-paths" type="button" aria-pressed="false">Play guided trace</button><button id="trace-reset" type="button">Reset</button><small>Optional; the complete figure is already shown.</small></div>'
            '<p id="trace-status" class="trace-status" role="status" aria-live="polite">Full network shown. Play the guided trace or choose a step.</p>'
            '</div></div><details class="qualifications"><summary>Evidence qualifications and certificate blockers</summary><p>Evidence completeness and mutual-benefit certification remain in the checked Cascade Live exhibit. Both mutual certificates remain false; prospective links are not accomplished outcomes.</p></details></section>'
            '%s%s%s%s%s%s%s%s<p><a href="cascade-live.html#futon">Open Cascade Live</a> to inspect the full backlog and its sources.</p>'
            '</article></main><script>%s</script></body></html>\n' %
            (style, HERD_ARTWORK, flyaways[0], svg, catalogue_bridge, catalogue_html, flyaways[1], mashup_html,
             flyaways[2], outcome_space, gap_closing, evolution_wrapup, script))


def check_capacity_herd_chapter(page):
    """Reject an essay that loses a required claim boundary or progressive-enhancement seam."""
    required = [
        "How does benefit arise through interactions?",
        'data-prose-source="/home/joe/mozilla-fellowship-draft-v3.md"',
        "The artwork offers a public metaphor; the paper reports an empirical result.",
        'href="https://oaggao.ca/visit/arts-corridor/"',
        'href="https://arxiv.org/abs/0908.3497"',
        'src="kindness-cascade-joe.webp"',
        'alt="Branching black paths connect coloured circular nodes in Rich Loen’s Kindness Cascade artwork."',
        'Kindness Cascade 2026, Rich Loen — photograph by Joe Corneli',
        '<section class="narrative-step" tabindex="0" data-essay-step="1">',
        '<section class="narrative-step" tabindex="0" data-essay-step="2">',
        '<section class="narrative-step" tabindex="0" data-essay-step="3">',
        '<section class="narrative-step" tabindex="0" data-essay-step="4">',
        'class="narrative-step" tabindex="0"',
        "@media(prefers-reduced-motion:reduce)", "IntersectionObserver",
        '<button id="trace-paths" type="button" aria-pressed="false">Play guided trace</button>', 'id="trace-reset"', 'id="trace-status" class="trace-status" role="status" aria-live="polite"', "function advanceGuided(){",
        'id="benefit-catalogue"', "A custom-shop catalogue of possible benefit capabilities",
        'id="benefit-select"', 'id="catalogue-select"', "serves the same recorded benefit",
        'id="direct-items"', 'id="one-hop-items"', 'id="typed-gaps"',
        "comparison, not ranking", "No recorded requester cohort", "Relation SHA-256", "combined relation hops",
        "Joe reports that Judy described newcomer tours in exchange for reduced membership fees as an existing Apollo Commons practice",
        "That practice is not independently verified here.",
        "Murch’s self-assessment is that working together pushed his ability up by 5 percent.",
        "The possibility of paid joint work helped motivate setting up the Santa Fe visit for information exchange.",
        "Actual paid joint work is a separate possible later benefit and has not been accomplished.",
        'class="apollo-branch"', "Joe + Murch + Judy · completed call", "prospective Apollo team-up demo / adoption / results",
        "Both mutual certificates remain false", 'class="capacity-figure"']
    required.extend([
        'id="speculative-mashups"', 'data-example-standing="fictional-demo"',
        "How can representations of capacity reveal new possibilities for collaboration?", "Illustrative profiles across five pillars",
        'data-case-id="common-light" data-standing="pilot-reviewable"',
        'data-case-id="civic-future-room" data-standing="blocked-missing-input"',
        'data-case-id="evidence-to-experience" data-standing="concept-reviewable"',
        "Adding Amina closes accessibility + consent only; maintenance, budget, and independent evaluation remain open.",
        "Standing now: formalised, not estimated.",
        'class="formal-model"', 'class="estimand-key"',
        'data-case="common-light"', 'data-arm="intervention"', 'data-arm="alternative"',
        "Numerical result: unavailable.", 'class="causal-route"', 'class="vector-boundary"',
        'class="estimation-readiness"', 'data-readiness="specified"',
        'data-readiness="provisional"', 'data-readiness="missing"',
        "2 specified · 3 provisional · 3 missing · 0 collecting · 0 observed · 0 independently verified.",
        'class="ecosystem-decisions"', 'data-decision="shared-evaluation"',
        'data-decision="keeper-capacity"', 'data-decision="admission-rule"',
        'data-decision="pooled-substrate"', "Portfolio state is a vector, not a score:",
        "prediction error falls across successive compositions despite turnover.",
        "No single global p(bloom).", "positive capability evidence never silently cancels a harm",
        "supplies no measured probabilities and does not demonstrate improved chances of success at scale.",
        "They are not Apollo Commons members, endorsements, forecasts, or measured outcomes.",
        "Part 1 · Beneficial cascades", "Part 2 · Representation", "Part 3 · Prospective composition",
        "Part 4 · Collective decision and evaluation",
        'class="catalogue-wheels"', 'class="wheel-scroll" id="direct-items" tabindex="0"',
        'class="wheel-scroll" id="one-hop-items" tabindex="0"',
        'class="wheel-scroll" id="catalogue-cards" tabindex="0"',
        'class="flyaway" data-transition="1"', 'class="flyaway" data-transition="2"',
        'class="flyaway" data-transition="3"', "Why benefit needs an information system",
        "Reverse the machinery, then run it forwards", "A possibility is not yet a collective decision",
        'id="catalogue-bridge"', "Why does an interaction history become a capability catalogue?",
        "reverse-engineer value creation", "the same machinery can run forwards",
        'class="mini-cascade" aria-label="Common Light benefit cascade"',
        'class="mini-cascade" aria-label="Civic Future Room benefit cascade"',
        'class="mini-cascade" aria-label="Evidence to Experience benefit cascade"',
        'class="population-outcome"', 'class="decision-lever"',
        'class="explicit-alternative"', 'class="possible-spillover"',
        'id="gap-closing"', "How can a community decide which possibilities merit investment",
        "FUTON sits between explaining how value emerged and deliberately creating conditions for value to emerge",
        "Two institutional gaps, at two different evidence standings",
        "Demonstrated here as a software affordance.", "Proposed mechanism; not demonstrated financing.",
        "this page neither allocates money nor establishes that a financing arrangement is fair or effective",
        "maintenance owner not yet named", "domain and post-installation stewards not yet named",
        "source authority and independent evaluator not yet named",
        'id="outcome-space"', 'data-fixture-id="common-light-synthetic-v1"',
        "Static summary · prior-predictive teaching fixture",
        "Synthetic prior-predictive teaching fixture — not an empirical estimate or forecast.",
        'data-scenario="explicit-alternative"', 'data-scenario="coordinated"',
        'data-scenario="adverse-overload"', "More coordination is therefore not assumed to be beneficial.",
        "p(doom) is not 1 − p(bloom)", "Pr(B) &gt;= 0.95",
        'id="evolution-wrapup"', 'data-standing="synthetic-evolutionary-exploration-not-forecast"',
        'class="sideroom-map"', 'id="catalogue-operation"', 'id="catalogue-evidence"',
        "Amina is an author-defined fictional candidate", "does not yet search a live participant population",
        "the pinned relation authority says it directly builds", "The page checker runs both counterfactuals",
        "What did the synthetic search teach us—and what remains missing?",
        'data-environment="small-pilot"', 'data-environment="working-collective"',
        'data-environment="federated-network"', "exploratory ordering, not a social-value score",
        "its 10 doomed draws are 10 critical-need-only, 0 maintenance-only, and 0 compound",
        "user/contributor composition → outcome parameters remains a typed missing port",
        "Stop condition for this chapter:", "further synthetic elaboration is not evidence",
        'id="action-buildout-diagram"', "Which typed construction produces the 93.75% synthetic result?",
        "◇ authority", "AuthorityResidual",
        "data-combiner=\"sequence\"", "data-combiner=\"benefitPath\"",
        "evidence@coord-50 → 60% bloom", "stewarded@coord-50 → 93.75% bloom",
        "Hazel checked", "fixture-replayed-not-live-benefit-authority",
        "The nested action-language build and its concretizations are generated by the Emacs v0 workbench",
        "160 deterministic prior-predictive draws", "Community authority, user/contributor composition",
    ])
    fails = [token for token in required if token not in page]
    if page.count('class="narrative-step" tabindex="0"') != 4:
        fails.append("four keyboard-focusable narrative steps")
    for token in ('src="kindness-cascade-joe.webp"',
                  'alt="Branching black paths connect coloured circular nodes in Rich Loen’s Kindness Cascade artwork."',
                  'Kindness Cascade 2026, Rich Loen — photograph by Joe Corneli'):
        if page.count(token) != 1:
            fails.append("exactly one artwork image, description, and credit")
    if " hidden" in page:
        fails.append("hidden initial figure")
    if "reported by Joe · not independently measured" in page:
        fails.append("red-pencil attestation phrase is visible")
    return fails


# ---------------------------------------------------------------------------------------------
# The page's promises about itself (Joe, 2026-11-30: "we have no guarantees *that the page
# itself* is working ... the page itself is our 'trimtab'").  The generator states the promises
# and lists what it read; it does not judge them.  cascade_live_verify.py reads the published
# file and writes cascade-live.verdict.json, which the script below loads into the strip.  A page
# older than STALE_AFTER_S says so itself, so a stopped publisher cannot pass for a current page.

STALE_AFTER_S = 10 * 60  # cascade_live_serve.py writes the page again when it is asked for and is older than this
SOURCES = [
    ("harness-map.json", os.path.join(G.GRAMMAR, "harness-map.json"), "a person's reading", "what realises each part in our process, and its state"),
    ("aif3-placement.json", os.path.join(G.GRAMMAR, "aif3-placement.json"), "a draft", "only the \u2018their site\u2019 marks on the Triangle Cubed top screen; the cards below it no longer read this file"),
    ("relation.json", os.path.join(G.GRAMMAR, "relation.json"), "a person's reading", "the backlog card's links from work items, and which step each capability is shown under; the outside checker recounts neither"),
    ("process-edges.json", PROCESS_EDGES, "a draft", "process links for parts that run no equation"),
    ("control-stages.edn", G.STAGES_EDN, "generated from the harness drawing", "the step each part belongs to"),
    ("aif-lean-dag.edn", None, "generated from the Lean sources", "the wires between parts and whether the Lean model makes each join"),
    ("aif-equations.edn", EQUATIONS, "a maintained registry", "which parts run no equation"),
    ("Triangle Cubed's about page (cached copy)", os.path.join(G.TC_CACHE, "raw-about.html"), "fetched once", "the sentences quoted on the third tab"),
    ("Triangle Cubed's home page (cached copy)", os.path.join(G.TC_CACHE, "raw-home.html"), "fetched once", "the sentences quoted on the third tab"),
    ("lexicon-vocab.json", LEXICON_VOCAB, "generated from the project lexicon", "the named things: what each is and how alive it is"),
    ("cascade_live_page.py", os.path.abspath(__file__), "typed", "the plain names of the steps and the glossary of terms"),
    ("futon_guide.py", os.path.abspath(G.__file__), "typed", "the sentences of the three top screens"),
]


def _sha(path):
    import hashlib
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for block in iter(lambda: f.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def cascade_note():
    """How the capability records were got for this writing: read or reused, when, and how complete."""
    c = CASCADE_SEEN
    if not c:
        return "not read"
    n = c.get("counts") or {}
    short = [t.split("/")[1] for t, ok in (c.get("complete") or {}).items() if not ok]
    return "%s from the store at %s: %s capabilities, %s populations, %s + %s + %s links%s; kept for reuse while those counts stay the same, for at most 30 minutes" % (
        "read" if c.get("how") == "read" else "reused, as read", c.get("read-at"), n.get("cascade/capability"), n.get("cascade/population"),
        n.get("cascade/of"), n.get("cascade/enlarges"), n.get("cascade/builds"),
        "; the store returned only part of: " + ", ".join(short) if short else "")


def render_sources(facts):
    rows = []
    lean_rows = [(os.path.relpath(p, LEAN_ROOT), p, "the Lean source", "a declaration's own comment, shown on a term card")
                 for p in sorted(LEAN_FILES_READ)]
    for label, path, kind, what in SOURCES + EXTRA_SOURCES + lean_rows:
        path = path or facts.get("dag")
        try:
            sha, when = _sha(path), time.strftime("%Y-%m-%d %H:%M", time.gmtime(os.path.getmtime(path)))
            hours = (time.time() - os.path.getmtime(path)) / 3600
            when += " \u00b7 %s old" % ("%d h" % hours if hours < 48 else "%d days" % (hours / 24))
        except (OSError, TypeError):
            rows.append('<tr><td>%s</td><td colspan="3" class="gapmark">[gap: could not be read]</td></tr>' % html.escape(label))
            continue
        shown = path.replace(HOME, "~")
        rows.append('<tr data-path="%s" data-sha="%s"><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>' % (
            html.escape(shown), sha, html.escape(label), html.escape(what), html.escape(kind), when))
    if STORE_SEEN.get("answered") or STORE_SEEN.get("reused") or CASCADE_SEEN:
        # the store is a source whether it was asked at this writing or its kept answers were used
        STORE_SEEN.setdefault("answered", 0)
        STORE_SEEN["watermark"] = max(STORE_SEEN.get("watermark", 0), CASCADE_SEEN.get("watermark") or 0)
        rows.insert(0, '<tr data-store="substrate-2" data-watermark="%d"><td>substrate-2 (the store, asked directly)</td>'
                       "<td>the named things: each entry's name, description, where it lives and status; the count of what it holds; "
                       "and the capabilities, the populations, and the links between them and from work items (%s)</td>"
                       "<td>live: asked when this page was written, or kept from an asking in the 30 minutes before</td>"
                       "<td>%d of %d questions answered at this writing, %d entries reused from earlier answers; its record number was %s</td></tr>"
                    % (STORE_SEEN.get("watermark", 0), html.escape(cascade_note()), STORE_SEEN["answered"], STORE_SEEN.get("asked", 0), STORE_SEEN.get("reused", 0), format(STORE_SEEN.get("watermark", 0), ",")))
    if MISSION_BENEFIT_SEEN:
        c = MISSION_BENEFIT_SEEN
        n = c.get("counts") or {}
        rows.insert(0, '<tr data-store="missions-reach-benefits"><td>missions-reach-benefits '
                       '(the serving JVM invariant)</td><td>mission-to-benefit status, its partition, '
                       'and every counterexample</td><td>live JVM certificate; the page only projects it</td>'
                       '<td>certificate %s, evaluated %s; %s of %s reached</td></tr>' % (
                           html.escape(str(c.get("certificate/id", ""))),
                           html.escape(str((c.get("source") or {}).get("evaluated-at", "unknown"))),
                           format(n.get("reached", 0), ","), format(n.get("total", 0), ",")))
    return ('<details id="page-sources"><summary>What this page was read from</summary><table>'
            "<tr><th>file</th><th>gives</th><th>is</th><th>last changed (UTC), and its age when this page was written</th></tr>%s</table>"
            '<p class="lead">A file marked as a person\'s reading or as a draft holds judgments '
            "someone wrote down, not measurements. A state such as Partly is as good as the file "
            "it was read from. Every file is read afresh each time the page is written (every five "
            "minutes); none is regenerated by this page, so a file's age is how long since someone or "
            "something last changed it.</p></details>" % "".join(rows))


PAGE_PROMISES = [
    ("sources", "It says where everything came from.", "Each state names its file; the files are listed below."),
    ("checkable", "You can check it without us.", "One static file, no outside resources; the checker runs on a saved copy."),
    ("outside", "It does not vouch for itself.", "A separate program reads the published page and writes the verdict shown here."),
    ("navigable", "You can find your way.", "One card at a time, each with its way up and its links down; the back button "
                                            "returns you. Walked in a real browser at each writing."),
]

PROMISE_SHORT = {"sources": "sources named", "checkable": "checkable without us",
                 "outside": "checked from outside", "navigable": "navigable"}

SCRIPT = """
(function () {
  var herd = document.getElementById('capacity-herd'); if (!herd) return;
  var story = 'both', step = 0, timer = null;
  function chosen() { return [].slice.call(herd.querySelectorAll('.herd-edge')).filter(function (e) { return story === 'both' || e.dataset.story === story; }); }
  function render() {
    var edges = chosen(), max = edges.length;
    [].forEach.call(herd.querySelectorAll('.herd-edge'), function (e) { e.hidden = !(edges.indexOf(e) >= 0 && edges.indexOf(e) < step); });
    [].forEach.call(herd.querySelectorAll('[data-herd-story]'), function (b) { b.setAttribute('aria-pressed', String(b.dataset.herdStory === story)); });
    document.getElementById('herd-join').hidden = !(story === 'both' && step >= max);
    document.getElementById('herd-status').textContent = (story === 'both' ? 'Both stories' : story === 'dallas' ? 'Dallas' : 'Santa Fe') + ': showing ' + Math.min(step,max) + ' of ' + max + ' typed edges in causal order.';
  }
  [].forEach.call(herd.querySelectorAll('[data-herd-story]'), function (b) { b.addEventListener('click', function () { story=b.dataset.herdStory; step=0; if(timer) clearInterval(timer); render(); }); });
  document.getElementById('herd-step').addEventListener('click', function () { step=Math.min(step+1, chosen().length); render(); });
  document.getElementById('herd-play').addEventListener('click', function () { if(timer) clearInterval(timer); step=0; render(); timer=setInterval(function () { if(step>=chosen().length){clearInterval(timer);timer=null;return;} step++; render(); },350); });
  render();
})();
(function () {
  function show() {
    var el = location.hash.length > 1 && document.getElementById(decodeURIComponent(location.hash.slice(1)));
    if (el && el.tagName === 'DETAILS') el.open = true;
  }
  window.addEventListener('hashchange', show); show();
})();
(function () {
  // A link for Emacs: put it in the address without leaving the card, so the page can be
  // shared (on a phone, to Termux) and the link opened in the Emacs on the server.
  document.addEventListener('click', function (e) {
    var a = e.target.closest && e.target.closest('a.outlink');
    if (!a || a.href.indexOf('#emacs=') < 0) return;
    e.preventDefault();
    history.replaceState(null, '', a.href);
    a.textContent = 'link is in the address: share this page to open it in Emacs';
  });
})();
(function () {
  var map = document.getElementById('map'); if (!map) return;
  function mark(id) {
    [].forEach.call(map.querySelectorAll('.here'), function (el) { if (!el.closest('.mkey')) el.classList.remove('here'); });
    var el = document.getElementById(id), sec = el && el.closest('section'), name = '';
    if (el && el.classList.contains('address-alias')) { el = el.closest('.card'); id = el.id; }
    var a = null;
    [].forEach.call(map.querySelectorAll('a[href]'), function (x) { if (x.getAttribute('href') === '#' + id) a = x; });
    if (a) { a.classList.add('here'); name = a.getAttribute('data-t') || a.getAttribute('aria-label'); var room = a.closest('.mroom'); if (room) room.classList.add('here'); }
    var region = sec && map.querySelector('.mregion[data-tab="' + sec.id + '"]');
    if (region) { region.classList.add('here'); if (!name) name = region.querySelector('.mtab a').textContent + ': top screen'; }
    document.getElementById('map-here').textContent = name ? '\u00b7 ' + name : '';
  }
  function markHash() { mark(location.hash.length > 1 ? decodeURIComponent(location.hash.slice(1)) : 'p-futon'); }
  window.addEventListener('hashchange', markHash); markHash();
  // The map also follows scrolling: the card nearest the top of the screen is where you are,
  // so reading down a room (e.g. the terms) moves the marker without any clicking.
  function current() {
    var els = [].filter.call(document.querySelectorAll('main article.card, main section'), function (el) {
      return el.getClientRects().length > 0;
    });
    var best = null, bestTop = -Infinity;
    for (var i = 0; i < els.length; i++) {
      var top = els[i].getBoundingClientRect().top;
      if (top <= 90 && (top > bestTop || (top === bestTop && best && best.tagName === 'SECTION' && els[i].matches('article.card')))) {
        bestTop = top; best = els[i];
      }
    }
    if (!best) { for (var j = 0; j < els.length; j++) { if (els[j].getBoundingClientRect().top > 90) { best = els[j]; break; } } }
    return best;
  }
  var ticking = false;
  window.addEventListener('scroll', function () {
    if (ticking) return; ticking = true;
    requestAnimationFrame(function () {
      ticking = false;
      var el = current(); if (el) mark(el.id);
    });
  }, { passive: true });
  // Pointing at (or tabbing to) a link in the text lights the square it leads to.
  function spot(id) {
    var hit = null;
    [].forEach.call(map.querySelectorAll('a[href]'), function (x) { if (x.getAttribute('href') === '#' + id) hit = x; });
    if (!hit) { var el = document.getElementById(id), sec = el && el.closest('section'); hit = sec && map.querySelector('.mregion[data-tab="' + sec.id + '"]'); }
    return hit;
  }
  function light(on) {
    return function (ev) {
      var a = ev.target.closest && ev.target.closest('main a[href^="#"]'); if (!a) return;
      var hit = spot(decodeURIComponent(a.getAttribute('href').slice(1))); if (!hit) return;
      hit.classList.toggle('hot', on);
      var room = hit.closest('.mroom'); if (room) room.classList.toggle('hot', on);
    };
  }
  document.addEventListener('mouseover', light(true)); document.addEventListener('mouseout', light(false));
  document.addEventListener('focusin', light(true)); document.addEventListener('focusout', light(false));
})();
(function () {
  var strip = document.getElementById('page-promises'); if (!strip) return;
  var built = Number(strip.getAttribute('data-built')), limit = Number(strip.getAttribute('data-stale-after'));
  var age = Math.floor(Date.now() / 1000 - built), el = document.getElementById('page-age');
  function span(s) { var m = Math.floor(s / 60); return m < 120 ? m + ' min' : Math.floor(m / 60) + ' h'; }
  if (age > limit) { el.textContent = 'Written ' + span(age) + ' ago. Reload the page to have it written again from its sources.'; el.className = 'bad'; }
  else { el.textContent = 'Written ' + span(age) + ' ago.'; }
  // The outside check starts when the page is written and takes a minute or two. Until its verdict
  // is for this writing, ask again every 20 s, for at most 6 minutes, and fill the strip in when
  // it arrives (Joe, 2026-11-30: a reader kept landing on "not yet checked").
  var tries = 0;
  function ask() {
  fetch('cascade-live.verdict.json', { cache: 'no-store' }).then(function (r) { return r.json(); }).then(function (v) {
    var mine = v.build === strip.getAttribute('data-build');
    if (!mine && tries++ < 18) setTimeout(ask, 20000);
    ['sources', 'checkable', 'outside', 'navigable'].forEach(function (k) {
      var s = document.getElementById('pp-' + k); if (!s) return;
      var p = mine && v.promises[k] ? v.promises[k] : 'being checked';
      s.textContent = p;
      s.className = 'state ' + (p === 'being checked' ? 'unmeasured' : p);
    });
    var bad = v.checks.filter(function (c) { return !c.ok; }).map(function (c) { return c.check + ': ' + c.detail; });
    document.getElementById('page-verdict').textContent = mine
      ? 'Checked from outside at ' + v.checked_at + ': ' + (v.checks.length - bad.length) + ' of ' + v.checks.length + ' checks hold. ' + bad.join(' | ') + ' ' + v.outside_read + '.'
      : tries <= 18 ? 'This writing of the page is being checked now. The check started when the page was written and takes a minute or two; its result will appear here.'
      : 'No check of this writing has arrived after 6 minutes. Reload the page; if this stays, the checker is not running.';
    if (!mine && tries > 18) ['sources', 'checkable', 'outside', 'navigable'].forEach(function (k) { var s = document.getElementById('pp-' + k); if (s) { s.textContent = 'no check arrived'; s.className = 'state broken'; } });
  }).catch(function () { document.getElementById('page-verdict').textContent = 'No outside verdict could be loaded.'; });
  }
  ask();
})();
"""


def render_promises(facts, built):
    items = "".join("<li><b>%s</b> %s</li>" % (html.escape(claim), html.escape(how)) for _key, claim, how in PAGE_PROMISES)
    line = " \u00b7 ".join('%s <span class="state unmeasured" title="read from cascade-live.verdict.json" id="pp-%s">not yet checked</span>'
                           % (html.escape(PROMISE_SHORT[key]), key) for key, claim, _how in PAGE_PROMISES)
    return ('<div class="pagepromises" id="page-promises" data-built="%d" data-build="%d" data-stale-after="%d">'
            '<details><summary><b>This page\'s own promises:</b> %s. <span id="page-age">Written %s, when it was asked for; it is written again when next '
            'asked for if a source has changed or %d minutes have passed.</span></summary><ol>%s</ol><p class="note"><span id="page-verdict">The outside verdict '
            'is in <a href="cascade-live.verdict.json">cascade-live.verdict.json</a>.</span></p>%s</details></div>'
            % (built, built, STALE_AFTER_S, line, time.strftime("%Y-%m-%d %H:%M UTC", time.gmtime(built)),
               STALE_AFTER_S // 60, items, render_sources(facts)))


def tabs_for_page():
    """The top screens, with the FUTON tab's links pointing at cards on this page."""
    tab_list = G.tabs()
    for t in tab_list:
        if t["key"] == "futon":
            t["body"] = [("links", [("What we believe", "@beliefs"), ("How each step works", "@" + ENTRY), ("Named parts", "@things"),
                                    ("What is missing", "@gap-index"), ("Who gains", "@step-EVALUATE")])
                         if item[0] == "links" else item for item in t["body"]]
            # Name the known things on the top screen itself (Joe, 2026-11-30).
            t["body"] = [
                ("p", "FUTON is an open-source system for long-running work with AI agents. Every request, hand-off "
                      "and result is recorded, so credit and the next decision rest on what happened, not "
                      "say-so. Agency coordinates the agents, \u8c61 reads each operator turn, and "
                      "substrate-2 holds the record. It is unfinished; this page shows where.")
                if item[0] == "p" and item[1].startswith("FUTON is an open-source system") else
                ("p", "The loop follows active inference, a theory of persisting by predicting, acting and correcting.")
                if item[0] == "p" and item[1].startswith("The loop follows") else
                # Joe, 2026-11-30, of the old heading: "What does this even mean?"
                ("h", "AI agents' work, recorded, and checked by someone other than its author.")
                if item[0] == "h" else item
                for item in t["body"]]
        if t["key"] == "wm":
            t["body"] = [("links", [("How much is checked", "@" + WM), ("The paper", "plop-2026-revised.html")])
                         if item[0] == "links" else item for item in t["body"]]
        if t["key"] == "tc":
            t["body"] = [("links", [("Their own page", "https://trianglecubed.co/about"), ("Their loop", "@" + ORG),
                                    ("What stays private", "@org-private")]) if item[0] == "links" else item
                         for item in t["body"]]
    return tab_list


def main(argv):
    tab_list = tabs_for_page()
    cards, facts = build()
    fit_authority = cascade_fit_authority()
    facts["cascade_overview"] = render_cascade_overview(cards, fit_authority)
    facts["cascade_fit_panel"] = render_cascade_fit_square(cards, authority=fit_authority)
    source = G.tc_text()
    fails = G.run_checks(tab_list, source) + check_links(cards) + check_reachable(cards) + check_io(cards) \
        + check_index(cards, facts["index"]) + check_cascade_overview(facts["cascade_overview"]) \
        + check_cascade_fit_square(facts["cascade_fit_panel"])
    caught, missed = bad_cases(cards, facts["index"])
    g_caught, g_missed = G.bad_cases(tab_list, source)
    for line in fails:
        print("FAIL " + line)
    for line in missed + g_missed:
        print("BAD CASE NOT CAUGHT " + line)
    kinds = collections.Counter(c.kind for c in cards.values())
    n_gap = sum(1 for c in cards.values() for r in c.ins + c.outs + c.notes if isinstance(r, Gap))
    print("cards: %d (%s); wires: %d; marked gaps: %d" % (
        len(cards), ", ".join("%d %s" % (n, k) for k, n in kinds.items()), facts["wires"], n_gap))
    if fails or missed or g_missed:
        print("not published")
        return 1
    for line in caught:
        print("bad case refused: " + line[:140])
    print("checks pass; %d + %d bad cases refused" % (len(caught), len(g_caught)))
    for token in ("data-node-count=\"7\"", "data-edge-count=\"10\"",
                  "typed composition, not a causal arrow", "Why these ten connections are drawn"):
        if not check_cascade_overview(facts["cascade_overview"].replace(token, "", 1)):
            raise ValueError("pattern cascade overview plant was not rejected: " + token)
    for token in ("Rear square · fit", "Front square · act", "Reality-data",
                  "predicted benefit occurred", "causal arrow", 'data-transformation-count="8"'):
        if not check_cascade_fit_square(facts["cascade_fit_panel"].replace(token, "", 1)):
            raise ValueError("fitted double-square plant was not rejected: " + token)
    if len(argv) == 2 and argv[1] == "--check":
        return 0
    facts["history"] = gap_history(facts["index"])
    built = int(time.time())
    # The HTML source table hashes this projection, so publish the one-revision snapshot first.
    write_authority_projection(facts["wm_authority"], facts["wm_hazel_workspace"])
    tmp = OUT + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        f.write(render_page(tab_list, cards, facts))
    os.replace(tmp, OUT)
    herd = render_capacity_herd(cards)
    chapter_fails = check_capacity_herd_chapter(herd)
    if chapter_fails or herd.count('causal realised"') != 10 or herd.count('causal prospective"') != 3:
        raise ValueError("standalone capacity herd chapter failed: " + ", ".join(chapter_fails))
    # Exact plants: each contract-bearing string is independently necessary.
    for token in ("How does benefit arise through interactions?",
                  'data-prose-source="/home/joe/mozilla-fellowship-draft-v3.md"',
                  '<section class="narrative-step" tabindex="0" data-essay-step="1">',
                  '<section class="narrative-step" tabindex="0" data-essay-step="2">',
                  '<section class="narrative-step" tabindex="0" data-essay-step="3">',
                  '<section class="narrative-step" tabindex="0" data-essay-step="4">',
                  'class="narrative-step" tabindex="0"',
                  "@media(prefers-reduced-motion:reduce)", 'id="benefit-catalogue"',
                  "A custom-shop catalogue of possible benefit capabilities", 'id="benefit-select"',
                  'id="typed-gaps"', "No recorded requester cohort",
                  "The possibility of paid joint work helped motivate setting up the Santa Fe visit for information exchange.",
                  "Actual paid joint work is a separate possible later benefit and has not been accomplished.",
                  "Murch’s self-assessment is that working together pushed his ability up by 5 percent.",
                  'data-fixture-id="common-light-synthetic-v1"',
                  'data-scenario="adverse-overload"',
                  "Synthetic prior-predictive teaching fixture — not an empirical estimate or forecast.",
                  '<button id="trace-paths" type="button" aria-pressed="false">Play guided trace</button>', 'id="trace-status" class="trace-status" role="status" aria-live="polite"',
                  "function advanceGuided(){"):
        if not check_capacity_herd_chapter(herd.replace(token, "", 1)):
            raise ValueError("capacity herd plant was not rejected: " + token)
    old_fade = herd.replace("function advanceGuided(){", "function oldFadeOnly(){document.querySelector('.capacity-figure').classList.toggle('tracing');")
    if not check_capacity_herd_chapter(old_fade):
        raise ValueError("old fade-only trace behavior was not rejected")
    if " hidden" in herd:
        raise ValueError("standalone capacity herd would not be complete without JavaScript")
    herd_tmp = HERD_OUT + ".tmp"
    with open(herd_tmp, "w", encoding="utf-8") as f:
        f.write(herd)
    os.replace(herd_tmp, HERD_OUT)
    write_dispatch_manifest(cards, built)
    print("wrote " + OUT)
    print("wrote " + HERD_OUT)
    print("wrote " + AUTHORITY_OUT)
    print("wrote " + DISPATCH_OUT)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
