#!/usr/bin/env python3
"""Row-7 licensing tests for benefit states (claude-5, 2026-11-24).

Executable form of claude-14's draft licensing rules (CONTRACT-cascade-live-r1.md, "Draft
licensing rules"), for the two states most benefit lines claim:

  PROMISED  licensed by a :claim record: the pinned document resolves (file exists, sha256
            matches), the quoted claim occurs in it verbatim (whitespace-normalised), the
            quote names the benefit (every word the reader named as identifying it occurs in
            the quote and in the card's title, statement or beneficiary, and at least one of
            them is in the title or statement and not in the beneficiary field, so that it
            names what is gained, not only who gains), and the record is dated.
  PENDING   licensed by :open-work: a link from the card to an item that is not rejected
            (E-gcc-schema rule 9: a proposed link counts until rejected) and is open in the
            current Giraffe read (present, state-group not completed/cancelled).

A card's licensed state on this availability axis is PENDING if any open-work holds, else
PROMISED if any claim holds, else none (typed absence). HABIT/CAPABILITY/WITNESS/REALISED are
not tested here yet: a card claiming one of them is reported "untested-state".

Verdicts per card: verified (the claimed state is licensed), downgrade (a lower state is
licensed), unlicensed (nothing is), untested-state.
"""
import hashlib, json, os, re, subprocess, sys

HOME = os.path.expanduser("~")
CL = os.path.join(HOME, "storage/cascade-live")
OPEN_EXCLUDED = {"completed", "cancelled"}
ORDER = ["PROMISED", "PENDING"]  # availability axis, as far as tested here


def norm_ws(s):
    return re.sub(r"\s+", " ", s).strip()


def sha256_file(path):
    with open(path, "rb") as f:
        return hashlib.sha256(f.read()).hexdigest()


def check_claim(card, rec, documents):
    """Return (ok, reason)."""
    if rec.get("kind") != "claim":
        return False, "not a claim record"
    if not rec.get("date"):
        return False, "undated claim (E-gcc-schema rule 11: a benefit claim is dated)"
    doc = documents.get(rec.get("doc"))
    if not doc:
        return False, f"document {rec.get('doc')!r} not declared"
    path = os.path.expanduser(doc["path"])
    if not os.path.exists(path):
        return False, f"pin does not resolve: {doc['path']} missing"
    if sha256_file(path) != doc["sha256"]:
        return False, f"pin does not resolve: sha256 of {doc['path']} differs from the pin"
    quote = norm_ws(rec.get("quote", ""))
    if not quote:
        return False, "empty quote"
    with open(path, encoding="utf-8", errors="replace") as f:
        text = norm_ws(f.read())
    if quote not in text:
        return False, "quote not found in the pinned document"
    named = [n for n in rec.get("names", []) if n.strip()]
    if not named:
        return False, "claim names no identifying words (the reader must choose them)"
    card_text = norm_ws(" ".join([card.get("title", ""), card.get("statement", ""), card.get("beneficiary", "")])).lower()
    not_in_quote = [n for n in named if n.lower() not in quote.lower()]
    if not_in_quote:
        return False, f"named words not in the quote: {not_in_quote}"
    not_in_card = [n for n in named if n.lower() not in card_text]
    if not_in_card:
        return False, f"quote does not name the benefit: named words not in the card: {not_in_card}"
    benefit_text = norm_ws(" ".join([card.get("title", ""), card.get("statement", "")])).lower()
    beneficiary = norm_ws(card.get("beneficiary", "")).lower()
    gain = [n for n in named if n.lower() in benefit_text and n.lower() not in beneficiary]
    if not gain:
        return False, ("quote does not name the benefit: every named word names the beneficiary or "
                       f"setting, none is in the title or statement apart from the beneficiary: {named}")
    shared = named
    return True, f"claim in {rec['doc']}@{doc['sha256'][:8]} naming {sorted(shared)}"


def check_open_work(card, item_id, giraffe, rejected, accepted=frozenset()):
    if (card["id"], item_id.lower()) in rejected:
        return False, f"link to {item_id} rejected"
    state = giraffe.get(item_id.lower())
    if state is None:
        return False, f"{item_id} not in the Giraffe read"
    if state in OPEN_EXCLUDED:
        return False, f"{item_id} is {state}"
    link = "accepted" if (card["id"], item_id.lower()) in accepted else "argued"
    return True, f"{item_id} open ({state}); link {link}"


def license_card(card, records, documents, giraffe, rejected, accepted=frozenset()):
    pending = [check_open_work(card, s, giraffe, rejected, accepted) for s in card.get("sources", [])]
    claims = [check_claim(card, r, documents) for r in records if r.get("benefit") == card["id"]]
    link = None
    if any(ok for ok, _ in pending):
        lic = "PENDING"
        link = "accepted" if any(ok and r.endswith("link accepted") for ok, r in pending) else "argued"
    elif any(ok for ok, _ in claims):
        lic = "PROMISED"
    else:
        lic = None
    claimed = card.get("state")
    if claimed not in ORDER:
        verdict = "untested-state"
    elif lic == claimed:
        verdict = "verified"
    elif lic is None:
        verdict = "unlicensed"
    elif ORDER.index(lic) < ORDER.index(claimed):
        verdict = "downgrade"
    else:
        verdict = "upgrade"
    return {"id": card["id"], "claimed": claimed, "licensed": lic, "verdict": verdict, "link": link,
            "open-work": [r for _, r in pending], "claims": [r for _, r in claims]}


def load_cards():
    out = subprocess.run(["bb", "-e", f"""(require '[cheshire.core :as j])
      (println (j/generate-string (:cards (clojure.edn/read-string {{:default (fn [_ v] v)}}
        (slurp "{CL}/benefits-v1/seed.edn")))))"""], capture_output=True, text=True, check=True, timeout=60)
    return json.loads(out.stdout)


def load_giraffe():
    out = subprocess.run(["python3", os.path.join(os.path.dirname(os.path.abspath(__file__)), "giraffe_dump.py"),
                          os.path.join(HOME, "storage/giraffe"), "items"],
                         capture_output=True, text=True, check=True, timeout=120)
    run, _, rest = out.stdout.partition("\n")
    items = {}
    for rec in rest.split("\0"):
        m = re.search(r":id :(\S+?)[,\s}]", rec)
        g = re.search(r":state-group :(\S+?)[,\s}]", rec)
        if m:
            items[m.group(1).lower()] = g.group(1) if g else "none"
    return run, items


def load_decisions():
    """Joe's accept/reject lists (link-decisions.json), when they exist: (rejected, accepted)."""
    p = os.path.join(CL, "link-decisions.json")
    if not os.path.exists(p):
        return set(), set()
    d = json.load(open(p))
    pick = lambda k: {(r["benefit"], r["item"].lower()) for r in d.get(k, [])}
    return pick("rejected"), pick("accepted")


def main():
    ev = json.load(open(os.path.join(CL, "benefits-v1/evidence.json")))
    run, giraffe = load_giraffe()
    rejected, accepted = load_decisions()
    results = [license_card(c, ev["records"], ev["documents"], giraffe, rejected, accepted) for c in load_cards()]
    out = {"generated-by": "futon3c scripts/benefit_licensing.py", "giraffe-run": run, "results": results}
    path = os.path.join(CL, "licensing-results.json")
    tmp = path + ".tmp"
    json.dump(out, open(tmp, "w"), indent=1)
    os.replace(tmp, path)
    for r in results:
        print(r["id"], r["claimed"], "->", r["licensed"] or "-none-", r["verdict"], ("link " + r["link"]) if r["link"] else "")
    return 0


if __name__ == "__main__":
    sys.exit(main())
