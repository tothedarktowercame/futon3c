#!/usr/bin/env python3
"""Row-7 licensing tests for benefit states (claude-5, 2026-11-24).

Executable form of claude-14's draft licensing rules (CONTRACT-cascade-live-r1.md, "Draft
licensing rules"), for the two states most benefit lines claim:

  PROMISED  licensed by a :claim record: the pinned document resolves (file exists, sha256
            matches), the quoted claim occurs in it verbatim (whitespace-normalised), the
            quote names the benefit (every word the reader named as identifying it occurs in
            the quote and in the card's title, statement, beneficiary or gain, and at least one
            of them is in the card's gain phrase, so that it names what is gained, not only
            who gains or where), and the record is dated.
  PENDING   licensed by :open-work: a link from the card to an item that is not rejected
            (E-gcc-schema rule 9: a proposed link counts until rejected) and is open in the
            current Giraffe read (present, state-group not completed/cancelled).

  CAPABILITY licensed by an :internal-receipt: a pinned artifact of the capability operating on
            our own work (dated, pin resolves, excerpt in it), naming what it operated on, with
            a registered warrant that holds now (registry /check) for a named test; the named
            words are checked against that test's declared subject (name and docstring), since
            a machine artifact such as a commit trailer carries no prose.

A card's licensed state on this availability axis is CAPABILITY if any receipt holds, else
PENDING if any open-work holds, else PROMISED if any claim holds, else none (typed absence).
  WITNESS   (reach axis) licensed by an :event: dated, pinned, excerpt names the gain, names its
            participants and its builders, with at least one participant who is not a builder.
  REALISED  (reach axis) licensed by an :outside-receipt: dated, pinned, names an outside party
            who is not a builder and occurs in the excerpt, which names the gain.
  HABIT     (use axis) requires CAPABILITY; licensed by :use-report records (dated, pinned, by a
            named user) showing, for one user, use on >= n distinct days in at least m of the
            latest M windows of w days (parameters per card, :habit {n w m M}; Joe 2026-11-24,
            bursts at two scales). A card claiming a state on one axis that does not hold is held
            at its availability licence (downgrade) or is unlicensed.

Every check returns a Verdict: (ok, reason) plus .details (what was found, where, which warrant,
how fresh, and on failure which named check failed). Results carry them under "evidence", so a
graded strength model can read the same results later.

Verdicts per card: verified (the claimed state is licensed), downgrade (a lower state is
licensed), unlicensed (nothing is), untested-state.
"""
import hashlib, json, os, re, subprocess, sys

HOME = os.path.expanduser("~")
CL = os.path.join(HOME, "storage/cascade-live")
OPEN_EXCLUDED = {"completed", "cancelled"}
ORDER = ["PROMISED", "PENDING", "CAPABILITY"]  # availability axis, as far as tested here

# Every check, named, so the tests can require a false-pass case (must not license) and a
# false-fail case (must license) for each one (due process, contract 2026-11-24).
CHECKS = ("claim-kind", "claim-dated", "doc-declared", "doc-audience", "names-whole-word-stem", "pin-exists", "pin-sha", "quote-nonempty",
          "quote-in-doc", "names-nonempty", "names-in-quote", "names-in-card", "gain-present",
          "names-gain", "claim-for-this-card", "link-not-rejected", "item-in-giraffe", "item-open",
          "pending-over-promised", "contest-settlement", "receipt-kind", "receipt-own-work",
          "warrant-named", "test-named", "warrant-valid-now", "test-in-warrant",
          "names-in-test-subject", "capability-over-pending",
          "event-kind", "event-participants", "builders-declared", "event-non-builder",
          "outside-receipt-kind", "outside-party-named", "outside-party-not-builder", "outside-party-in-excerpt",
          "use-report-kind", "use-report-user", "habit-requires-capability", "habit-params", "habit-bursts",
          "reach-axis-verdict")

# Contests (Ostrom DP6; contract "Due process for evidence"). A contest is a record in
# ~/storage/cascade-live/contests.json:
#   {"id", "card", "target": {"kind": "claim"|"link", "doc"|"item"}, "against": the verdict
#    contested ("pass"|"fail"), "contested-by", "date", "argument",
#    "settlement": null | {"by", "modality", "method", "outcome": "upheld"|"overturned",
#                          "reason", "date"}}
# Settlement only by a different modality (never a reading) and by a party other than the
# contester. An overturned settlement is recorded on the line; it does not yet change the
# licensed state (graded strength is being modelled first, claude-14).
SETTLEMENT_MODALITIES = {"probe", "document-check", "test", "model"}


def check_contest(c):
    """Return (ok, status-or-reason). status: 'contested' or 'settled: <outcome>'."""
    for k in ("id", "card", "target", "against", "contested-by", "date", "argument"):
        if not c.get(k) or (isinstance(c.get(k), str) and not c[k].strip()):
            return False, f"contest missing {k}"
    if c["against"] not in ("pass", "fail"):
        return False, "contest must be against a pass or a fail"
    st = c.get("settlement")
    if not st:
        return True, "contested"
    for k in ("by", "modality", "method", "outcome", "reason", "date"):
        if not st.get(k):
            return False, f"settlement missing {k}"
    if st["modality"] not in SETTLEMENT_MODALITIES:
        return False, f"settlement by {st['modality']!r} is not a change of modality (allowed: {sorted(SETTLEMENT_MODALITIES)})"
    if st["by"] == c["contested-by"]:
        return False, "settled by the contester"
    if st["outcome"] not in ("upheld", "overturned"):
        return False, "settlement outcome must be upheld or overturned"
    return True, f"settled: {st['outcome']}"


def norm_ws(s):
    return re.sub(r"\s+", " ", s).strip()


def sha256_file(path):
    with open(path, "rb") as f:
        return hashlib.sha256(f.read()).hexdigest()


class Verdict(tuple):
    """(ok, reason) that also carries .details: what was found, where, and how fresh, so a
    strength model can grade from the same results later. Unpacks as a pair."""

    def __new__(cls, ok, reason, details):
        t = tuple.__new__(cls, (ok, reason))
        t.details = dict(details, ok=ok, reason=reason)
        return t


def _fail(check, reason, **d):
    return Verdict(False, reason, dict(d, **{"failed-check": check}))


def _age_days(date, now):
    m = re.match(r"(\d{4})-(\d\d)-(\d\d)", date or "")
    if not m:
        return None
    import datetime as dt
    return (now.date() - dt.date(*map(int, m.groups()))).days


def _now():
    import datetime as dt
    return dt.datetime.now(dt.timezone.utc)


def check_pin(rec, documents, label):
    """The artifact half: dated, the pinned document resolves, the quote occurs in it.
    Returns (failure Verdict or None, details)."""
    d = {"kind": rec.get("kind"), "doc": rec.get("doc"), "reader": rec.get("reader"),
         "date": rec.get("date"), "age-days": _age_days(rec.get("date"), _now())}
    if not rec.get("date"):
        return _fail("claim-dated", f"undated {label} (E-gcc-schema rule 11: a benefit claim is dated)", **d), d
    doc = documents.get(rec.get("doc"))
    if not doc:
        return _fail("doc-declared", f"document {rec.get('doc')!r} not declared", **d), d
    path = os.path.expanduser(doc["path"])
    d.update(path=doc["path"], sha256=doc["sha256"], audience=doc.get("audience"))
    if doc.get("audience") not in AUDIENCES:
        return _fail("doc-audience", f"document {rec.get('doc')!r} declares no audience (external|internal) at pin time: {doc.get('audience')!r}", **d), d
    if not os.path.exists(path):
        return _fail("pin-exists", f"pin does not resolve: {doc['path']} missing", **d), d
    if sha256_file(path) != doc["sha256"]:
        return _fail("pin-sha", f"pin does not resolve: sha256 of {doc['path']} differs from the pin", **d), d
    quote = norm_ws(rec.get("quote", ""))
    d["quote"] = quote
    if not quote:
        return _fail("quote-nonempty", "empty quote", **d), d
    with open(path, encoding="utf-8", errors="replace") as f:
        text = norm_ws(f.read())
    if quote not in text:
        return _fail("quote-in-doc", "quote not found in the pinned document", **d), d
    return None, d


# Matching named words (claude-14 strength-model answer 2, 2026-11-24): whole words on a light
# stem, everywhere (naming checks now, specificity later). Lower-case; strip one of -ably, -able,
# -ing, -ion, -es, -ed, -ly, -s (stem kept >= 3 letters); then a final -e is dropped and a final
# -y becomes -i, so share/shared/sharing and verify/verified/verifiable/verifiably meet.
SUFFIXES = ("ably", "able", "ing", "ion", "es", "ed", "ly", "s")
AUDIENCES = {"external", "internal"}


def stem(word):
    w = word.lower()
    for suf in SUFFIXES:
        if w.endswith(suf) and len(w) - len(suf) >= 3:
            w = w[:-len(suf)]
            break
    if w.endswith("e") and len(w) > 3:
        w = w[:-1]
    if w.endswith("y") and len(w) > 3:
        w = w[:-1] + "i"
    return w


def stems(text):
    return [stem(t) for t in re.findall(r"[A-Za-z0-9]+", text or "")]


def phrase_in(name, text):
    """True if the named word or phrase occurs in text as whole words, stem by stem."""
    n, t = stems(name), stems(text)
    return bool(n) and any(t[i:i + len(n)] == n for i in range(len(t) - len(n) + 1))


def check_names(card, rec, text, where, d, label, in_text_check="names-in-quote"):
    """The naming half: the reader's named words occur in `text` (the quote for a claim, the
    warranted test's declared subject for a receipt) and in the card, at least one in its gain."""
    named = [n for n in rec.get("names", []) if n.strip()]
    d["names"] = named
    if not named:
        return _fail("names-nonempty", f"{label} names no identifying words (the reader must choose them)", **d)
    card_text = " ".join([card.get("title", ""), card.get("statement", ""), card.get("beneficiary", ""),
                          card.get("gain") or ""])
    not_in_text = [n for n in named if not phrase_in(n, text)]
    if not_in_text:
        return _fail(in_text_check, f"named words not in the {where}: {not_in_text}", **d)
    not_in_card = [n for n in named if not phrase_in(n, card_text)]
    if not_in_card:
        return _fail("names-in-card", f"{where} does not name the benefit: named words not in the card: {not_in_card}", **d)
    gain = norm_ws(card.get("gain") or "")
    if not gain:
        return _fail("gain-present", "card has no gain phrase (what is gained), so nothing can name the benefit", **d)
    gain_words = [n for n in named if phrase_in(n, gain)]
    d["gain-words"] = gain_words
    if not gain_words:
        return _fail("names-gain", f"{where} does not name the benefit: no named word is in the card's gain ({card.get('gain')!r}): {named}", **d)
    return None


def check_pinned_quote(card, rec, documents, label):
    """A claim: the pinned quote resolves and names the benefit."""
    v, d = check_pin(rec, documents, label)
    if v is not None:
        return v
    v = check_names(card, rec, d["quote"], "quote", d, label)
    if v is not None:
        return v
    return Verdict(True, f"{label} in {rec['doc']}@{d['sha256'][:8]} naming {sorted(d['names'])}", d)


def declared_test_subject(repo_root, test_ref):
    """The declared subject of a test: its name (underscores as spaces) and its docstring, read
    from the file. test_ref is 'path::name' or 'path::Class.name'. Returns (path, subject, sha256)
    or raises LookupError."""
    import ast
    path, _, name = test_ref.partition("::")
    if not path or not name:
        raise LookupError(f"test reference {test_ref!r} is not path::name")
    full = os.path.join(repo_root, path)
    if not os.path.exists(full):
        raise LookupError(f"test file {path} missing")
    tree = ast.parse(open(full, encoding="utf-8").read())
    parts = name.split(".")
    nodes = tree.body
    found = None
    for i, part in enumerate(parts):
        found = next((n for n in nodes if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef))
                      and n.name == part), None)
        if found is None:
            raise LookupError(f"{name} not defined in {path}")
        nodes = getattr(found, "body", [])
    words = parts[-1].replace("_", " ")
    return path, norm_ws(words + ". " + (ast.get_docstring(found) or "")), sha256_file(full)


def check_claim(card, rec, documents):
    """PROMISED evidence. Returns a Verdict: (ok, reason) with .details."""
    if rec.get("kind") != "claim":
        return _fail("claim-kind", "not a claim record", kind=rec.get("kind"))
    return check_pinned_quote(card, rec, documents, "claim")


def registry_check(entry_id, repo_root, timeout=30, base="http://127.0.0.1:7070"):
    """Ask the test registry whether a warrant holds NOW (POST /api/alpha/test-registry/check).
    Returns the registry's own 'check' map, or a typed failure when the registry is unreachable."""
    import urllib.request
    body = json.dumps({"entry-id": entry_id, "repo-root": repo_root, "changed-paths": []}).encode()
    req = urllib.request.Request(base + "/api/alpha/test-registry/check", data=body,
                                 headers={"Content-Type": "application/json"})
    try:
        with urllib.request.urlopen(req, timeout=timeout) as r:
            return json.loads(r.read())["check"]
    except Exception as e:  # typed absence, not "no"
        return {"warrant?": False, "reason": "registry-unreachable", "details": {"error": str(e)}}


def check_receipt(card, rec, documents, warrants=registry_check):
    """CAPABILITY evidence: an :internal-receipt. Two modalities, checked separately
    (claude-14, 2026-11-24):
    - the artifact (a pinned excerpt, e.g. a commit trailer) shows the capability operated on
      our own work: dated, pin resolves, excerpt in it, says what it operated on;
    - the warranted test shows what the capability is: a registered warrant valid now (registry
      /check: recorded green AND closure unchanged), for a test file the warrant covers at the
      sha on disk, and the reader's named words are checked against that test's declared
      subject (its name and docstring), not against the artifact.
    A trailer cannot license on its own, and cannot fail for having no prose."""
    if rec.get("kind") != "receipt":
        return _fail("receipt-kind", "not a receipt record", kind=rec.get("kind"))
    v, d = check_pin(rec, documents, "receipt")
    d.update({"operates-on": rec.get("operates-on"), "warrant": rec.get("warrant"),
              "repo-root": rec.get("repo-root"), "test": rec.get("test")})
    if v is not None:
        return Verdict(False, v[1], dict(d, **{"failed-check": v.details["failed-check"]}))
    if not (rec.get("operates-on") or "").strip():
        return _fail("receipt-own-work", "receipt does not say which of our own work the capability operated on", **d)
    if not rec.get("warrant") or not rec.get("repo-root"):
        return _fail("warrant-named", "receipt names no warrant (entry id and repo root) for the capability's test", **d)
    if not (rec.get("test") or "").strip():
        return _fail("test-named", "receipt names no test (path::name) whose subject says what the capability is", **d)
    chk = warrants(rec["warrant"], rec["repo-root"])
    run = chk.get("record") or {}
    d.update({"warrant-valid-now": bool(chk.get("warrant?")), "warrant-reason": chk.get("reason"),
              "warrant-ran-at": run.get("ran-at"), "warrant-command": run.get("command"),
              "warrant-age-days": _age_days(run.get("ran-at"), _now())})
    if chk.get("warrant?") is not True:
        return _fail("warrant-valid-now", f"warrant {rec['warrant'][:30]} does not hold now: {chk.get('reason') or 'not a warrant'}", **d)
    try:
        path, subject, sha = declared_test_subject(rec["repo-root"], rec["test"])
    except (LookupError, SyntaxError, OSError) as e:
        return _fail("test-in-warrant", f"named test not found: {e}", **d)
    covered = (run.get("test-files") or {}).get(path)
    d.update({"test-subject": subject, "test-file-sha256": sha, "test-file-warranted-sha256": covered})
    if covered != sha:
        return _fail("test-in-warrant", f"{path} is not covered by warrant {rec['warrant'][len('test-registry-'):][:8]} at its current sha"
                     + ("" if covered else " (not among the warrant's test files)"), **d)
    v = check_names(card, rec, subject, "test subject", d, "receipt", in_text_check="names-in-test-subject")
    if v is not None:
        return v
    return Verdict(True, f"receipt in {rec['doc']}@{d['sha256'][:8]} on {rec['operates-on']}; test {rec['test']} "
                         f"naming {sorted(d['names'])}; warrant {rec['warrant'][len('test-registry-'):][:8]} valid now", d)


def check_open_work(card, item_id, giraffe, rejected, accepted=frozenset(), giraffe_run=None):
    d = {"kind": "open-work", "item": item_id, "giraffe-run": giraffe_run}
    if (card["id"], item_id.lower()) in rejected:
        return _fail("link-not-rejected", f"link to {item_id} rejected", **d)
    state = giraffe.get(item_id.lower())
    d["state"] = state
    if state is None:
        return _fail("item-in-giraffe", f"{item_id} not in the Giraffe read", **d)
    if state in OPEN_EXCLUDED:
        return _fail("item-open", f"{item_id} is {state}", **d)
    link = "accepted" if (card["id"], item_id.lower()) in accepted else "argued"
    d["link"] = link
    return Verdict(True, f"{item_id} open ({state}); link {link}", d)


def _people(xs):
    return [x.strip() for x in (xs or []) if isinstance(x, str) and x.strip()]


def check_event(card, rec, documents):
    """WITNESS evidence: an :event. A dated, pinned record of a concrete event (pin resolves,
    excerpt in it, the excerpt names the benefit's gain), naming who was present, with at least
    one participant who is not among its builders (declared on the record)."""
    if rec.get("kind") != "event":
        return _fail("event-kind", "not an event record", kind=rec.get("kind"))
    v, d = check_pin(rec, documents, "event")
    if v is not None:
        return v
    parts, builders = _people(rec.get("participants")), _people(rec.get("builders"))
    d.update(participants=parts, builders=builders)
    if not parts:
        return _fail("event-participants", "event names no participants", **d)
    if not builders:
        return _fail("builders-declared", "event does not declare who built the benefit, so no participant can be shown not to be its builder", **d)
    outside = [p for p in parts if p.lower() not in {b.lower() for b in builders}]
    d["non-builders"] = outside
    if not outside:
        return _fail("event-non-builder", f"every participant is a builder: {parts}", **d)
    v = check_names(card, rec, d["quote"], "event excerpt", d, "event")
    if v is not None:
        return v
    return Verdict(True, f"event in {rec['doc']}@{d['sha256'][:8]} with {', '.join(outside)} (not builders)", d)


def check_outside_receipt(card, rec, documents):
    """REALISED evidence: an :outside-receipt. A pinned artifact of a named outside party
    receiving the benefit: the party is named, is not a builder, occurs (as whole words) in the
    pinned excerpt, and the excerpt names the gain. A public URL alone does not show receipt."""
    if rec.get("kind") != "outside-receipt":
        return _fail("outside-receipt-kind", "not an outside-receipt record", kind=rec.get("kind"))
    v, d = check_pin(rec, documents, "outside receipt")
    if v is not None:
        return v
    party, builders = (rec.get("outside-party") or "").strip(), _people(rec.get("builders"))
    d.update({"outside-party": party, "builders": builders})
    if not party:
        return _fail("outside-party-named", "outside receipt names no outside party", **d)
    if not builders:
        return _fail("builders-declared", "outside receipt does not declare the builders, so the party cannot be shown to be outside", **d)
    if party.lower() in {b.lower() for b in builders}:
        return _fail("outside-party-not-builder", f"{party} is a builder, not an outside party", **d)
    if not phrase_in(party, d["quote"]):
        return _fail("outside-party-in-excerpt", f"the pinned excerpt does not name {party}: no evidence that party received it", **d)
    v = check_names(card, rec, d["quote"], "receipt excerpt", d, "outside receipt")
    if v is not None:
        return v
    return Verdict(True, f"{party} received it, per {rec['doc']}@{d['sha256'][:8]}", d)


def check_use_report(card, rec, documents):
    """One :use-report: dated, pinned, by a named user. HABIT is decided over the set."""
    if rec.get("kind") != "use-report":
        return _fail("use-report-kind", "not a use-report record", kind=rec.get("kind"))
    v, d = check_pin(rec, documents, "use report")
    if v is not None:
        return v
    d["user"] = (rec.get("user") or "").strip()
    if not d["user"]:
        return _fail("use-report-user", "use report names no user", **d)
    return Verdict(True, f"{d['user']} used it on {rec['date']}", d)


def _parse_day(s):
    import datetime as dt
    m = re.match(r"(\d{4})-(\d\d)-(\d\d)", s or "")
    return dt.date(*map(int, m.groups())) if m else None


def habit_bursts(days, n, w, m, M, today):
    """Joe 2026-11-24, two scales. Outer span: the latest M*w days ending today. A burst is a
    window of w consecutive days, anywhere in the span, with use on at least n distinct days;
    bursts may not overlap (counted greedily from the earliest, which maximises the count for
    equal-length windows). HABIT needs at least m bursts. Returns (holds, bursts, windows)."""
    import datetime as dt
    span_start = today - dt.timedelta(days=M * w - 1)
    ds = sorted({d for d in days if d is not None and span_start <= d <= today})
    wins, free = [], span_start
    for d in ds:
        if d < free:
            continue
        end = d + dt.timedelta(days=w - 1)
        k = len([x for x in ds if d <= x <= end])
        if k >= n:
            wins.append((d.isoformat(), end.isoformat(), k))
            free = end + dt.timedelta(days=1)
    return len(wins) >= m, len(wins), wins


def check_habit(card, reports, availability, today=None):
    """HABIT (use axis): requires CAPABILITY on the availability axis (Joe 2026-11-24: you need
    the capability before the habit; separate axes), card parameters {n w m M}, and the latest
    M windows of w days showing at least m bursts of use on at least n distinct days, by one user."""
    today = today or _now().date()
    d = {"kind": "habit", "availability": availability, "habit": card.get("habit")}
    if availability != "CAPABILITY":
        return _fail("habit-requires-capability", f"HABIT requires CAPABILITY; availability is {availability or 'unlicensed'}", **d)
    h = card.get("habit") or {}
    try:
        n, w, m, M = (int(h[k]) for k in ("n", "w", "m", "M"))
        assert n >= 1 and w >= 1 and 1 <= m <= M and n <= w
    except (KeyError, TypeError, ValueError, AssertionError):
        return _fail("habit-params", f"card states no valid habit parameters n<=w, m<=M: {h!r}", **d)
    good = [v for v in reports if v[0]]
    by_user = {}
    for v in good:
        by_user.setdefault(v.details["user"], []).append(_parse_day(v.details["date"]))
    best = None
    for user, days in sorted(by_user.items()):
        holds, bursts, wins = habit_bursts(days, n, w, m, M, today)
        if best is None or bursts > best[2]:
            best = (user, holds, bursts, wins)
    if best is None:
        return _fail("habit-bursts", "no valid use reports", **d)
    user, holds, bursts, wins = best
    d.update({"user": user, "bursts": bursts, "windows": wins, "today": today.isoformat()})
    if not holds:
        return _fail("habit-bursts", f"{user}: {bursts} of the last {M} windows of {w} days had use on >= {n} days; needs {m}", **d)
    return Verdict(True, f"{user}: {bursts}/{M} windows of {w} days with use on >= {n} days (needs {m})", d)


REACH = ["WITNESS", "REALISED"]
OTHER_KINDS = {"receipt", "event", "outside-receipt", "use-report"}


def license_card(card, records, documents, giraffe, rejected, accepted=frozenset(), warrants=registry_check,
                 giraffe_run=None, today=None):
    mine = [r for r in records if r.get("benefit") == card["id"]]
    pending = [check_open_work(card, s, giraffe, rejected, accepted, giraffe_run) for s in card.get("sources", [])]
    claims = [check_claim(card, r, documents) for r in mine if r.get("kind") not in OTHER_KINDS]
    receipts = [check_receipt(card, r, documents, warrants) for r in mine if r.get("kind") == "receipt"]
    events = [check_event(card, r, documents) for r in mine if r.get("kind") == "event"]
    outside = [check_outside_receipt(card, r, documents) for r in mine if r.get("kind") == "outside-receipt"]
    uses = [check_use_report(card, r, documents) for r in mine if r.get("kind") == "use-report"]
    link = None
    if any(v[0] for v in receipts):
        lic = "CAPABILITY"
    elif any(v[0] for v in pending):
        lic = "PENDING"
    elif any(v[0] for v in claims):
        lic = "PROMISED"
    else:
        lic = None
    if any(v[0] for v in pending):
        link = "accepted" if any(v[0] and v.details.get("link") == "accepted" for v in pending) else "argued"
    availability = lic
    reach = "REALISED" if any(v[0] for v in outside) else ("WITNESS" if any(v[0] for v in events) else None)
    habit = check_habit(card, uses, availability, today) if (uses or card.get("state") == "HABIT") else None
    use = "HABIT" if habit is not None and habit[0] else None
    claimed = card.get("state")
    # The claimed state is checked on its own axis; failing that, the card is held at its
    # availability licence (a downgrade) or is unlicensed.
    if claimed in REACH and reach is not None:
        lic = reach
        verdict = "verified" if reach == claimed else ("downgrade" if REACH.index(reach) < REACH.index(claimed) else "upgrade")
    elif claimed == "HABIT" and use:
        lic, verdict = "HABIT", "verified"
    elif claimed in REACH or claimed == "HABIT":
        verdict = "downgrade" if lic else "unlicensed"
    elif claimed not in ORDER:
        verdict = "untested-state"
    elif lic == claimed:
        verdict = "verified"
    elif lic is None:
        verdict = "unlicensed"
    elif ORDER.index(lic) < ORDER.index(claimed):
        verdict = "downgrade"
    else:
        verdict = "upgrade"
    hv = [habit] if habit is not None else []
    return {"id": card["id"], "claimed": claimed, "licensed": lic, "verdict": verdict,
            "axes": {"availability": availability, "use": use, "reach": reach},
            "link": link if lic == "PENDING" else None,
            "open-work": [v[1] for v in pending], "claims": [v[1] for v in claims],
            "receipts": [v[1] for v in receipts], "events": [v[1] for v in events],
            "outside-receipts": [v[1] for v in outside], "use-reports": [v[1] for v in uses],
            "habit": habit[1] if habit is not None else None,
            "evidence": [v.details for v in outside + events + hv + receipts + pending + claims + uses]}


# Graded strength (claude-14's strength model and the answers to claude-5's six gaps,
# CONTRACT-cascade-live-r1.md, 2026-11-24). Four levels, a likelihood-style reading of "the benefit
# is at (at least) this state": strong > weak > none (ratio 1) > against (ratio below 1). Graded
# from the same details the checks return; coarse on purpose, numbers come from settled contests.
LEVELS = ["against", "none", "weak", "strong"]
STATE_KIND = {"PROMISED": "claim", "PENDING": "open-work", "CAPABILITY": "receipt",
              "WITNESS": "event", "REALISED": "outside-receipt", "HABIT": "habit"}
# Registry reasons that say the warrant is red or stale (against); others (missing-entry,
# registry-unreachable, unreadable...) are typed absence (none).
AGAINST_WARRANT = {"stale-sha", "stale", "hash-mismatch", "not-a-warrant", "environment-mismatch",
                   "results-log-mismatch"}
GRADE_RULES = ("promised-external", "promised-specific", "naming-cap", "naming-verified-by-contest",
               "pending-accepted-started", "pending-completed-reread", "pending-cancelled-against", "capability-warrant-against",
               "contest-overturned-against", "reach-graded", "habit-holds", "card-net")


def _contests_on(d, contests):
    """Settled, valid contests whose target is this result (kind, and doc/item/quote if given)."""
    out = []
    for c in contests:
        ok, status = check_contest(c)
        t = c.get("target") or {}
        kind = "open-work" if t.get("kind") == "link" else t.get("kind")
        if not ok or not status.startswith("settled") or kind != d.get("kind"):
            continue
        if t.get("doc") and t["doc"] != d.get("doc"):
            continue
        if t.get("item") and t["item"].lower() != (d.get("item") or "").lower():
            continue
        if t.get("quote") and norm_ws(t["quote"]) != norm_ws(d.get("quote") or ""):
            continue
        out.append(c)
    return out


def _naming(d, cs):
    """(capped?, why). Naming is the argued part (answer 3): verified by a contest on the pass
    settled upheld; otherwise argued, and argued naming caps at weak when a single named word
    in the gain is the sole support."""
    if any(c["against"] == "pass" and c["settlement"]["outcome"] == "upheld" for c in cs):
        return False, "naming verified (contest on the pass upheld)"
    gw = d.get("gain-words") or []
    if len(gw) >= 2:
        return False, f"naming argued, {len(gw)} gain words"
    return True, f"naming argued, single gain word {gw}"


def grade_detail(d, card, other_gains, contests=()):
    """(level, rule, reason) for one result's details."""
    kind, cs = d.get("kind"), _contests_on(d, contests)
    if d.get("ok"):
        over = [c for c in cs if c["against"] == "pass" and c["settlement"]["outcome"] == "overturned"]
        if over:
            return "against", "contest-overturned-against", f"pass overturned by contest {over[0]['id']}"
        if kind == "open-work":
            if d.get("link") == "accepted" and d.get("state") == "started":
                return "strong", "pending-accepted-started", "link accepted, item open and started"
            return "weak", "pending-accepted-started", f"link {d.get('link')}, item {d.get('state')}"
        if kind == "habit":
            return "strong", "habit-holds", d.get("reason", "")
        if kind == "use-report":
            return "none", "habit-holds", "a single use report is not a habit"
        capped, why = _naming(d, cs)
        if kind == "claim":
            if d.get("audience") != "external":
                return "weak", "promised-external", f"document is {d.get('audience')}"
            specific = [g for g in d.get("gain-words") or [] if not any(phrase_in(g, o) for o in other_gains)]
            if not specific:
                return "weak", "promised-specific", f"gain words {d.get('gain-words')} also in another card's gain"
            if capped:
                return "weak", "naming-cap", why
            return "strong", "promised-specific", f"external, specific {specific}; {why}"
        if capped:
            return "weak", "naming-cap", why
        rule = "reach-graded" if kind in ("event", "outside-receipt") else "naming-cap"
        return "strong", rule, why
    failed = d.get("failed-check")
    # claude-14 2026-11-24: a linked item closing is a trigger to re-read the benefit, not evidence
    # by itself. Completed: none, and the card is flagged for a re-read (the work may be what moves
    # the benefit up). Cancelled: against, unless another linked item is still open (grade_card).
    if kind == "open-work" and failed == "item-open" and d.get("state") == "completed":
        return "none", "pending-completed-reread", f"{d.get('item')} is completed: re-read the benefit"
    if kind == "open-work" and failed == "item-open" and d.get("state") == "cancelled":
        return "against", "pending-cancelled-against", f"{d.get('item')} is cancelled and no linked item is open"
    if kind == "receipt" and failed == "warrant-valid-now" and d.get("warrant-reason") in AGAINST_WARRANT:
        return "against", "capability-warrant-against", f"warrant {d.get('warrant-reason')}"
    return "none", None, f"failed {failed}"


def grade_card(result, cards, contests=()):
    """Grade every result of a card and the card's licensed state. The state's grade is the best
    grade among results of the kind that licenses it; any `against` result moves it one level
    down (combination: strong > weak > none > against; a card's belief moves down on against).
    Provisional: the Lean model (claude-14) settles combination."""
    card = next((c for c in cards if c["id"] == result["id"]), {})
    others = [c.get("gain") or "" for c in cards if c["id"] != result["id"]]
    for d in result["evidence"]:
        d["grade"], d["grade-rule"], d["grade-reason"] = grade_detail(d, card, others, contests)
    if any(d.get("kind") == "open-work" and d.get("ok") for d in result["evidence"]):
        for d in result["evidence"]:
            if d["grade-rule"] == "pending-cancelled-against":
                d["grade"], d["grade-reason"] = "none", f"{d.get('item')} is cancelled; another linked item is open"
    lic = result.get("licensed")
    sup = [d["grade"] for d in result["evidence"] if d.get("ok") and d.get("kind") == STATE_KIND.get(lic)]
    best = max(sup, key=LEVELS.index) if sup else "none"
    against = [d["grade-reason"] for d in result["evidence"] if d["grade"] == "against"]
    net = LEVELS[max(0, LEVELS.index(best) - 1)] if against else best
    reread = [d["item"] for d in result["evidence"] if d.get("grade-rule") == "pending-completed-reread"]
    result["strength"] = {"state": lic, "best": best, "against": against, "grade": net, "re-read": reread}
    return result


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


def load_contests():
    p = os.path.join(CL, "contests.json")
    return json.load(open(p))["contests"] if os.path.exists(p) else []


def attach_contests(results, contests):
    by = {r["id"]: r for r in results}
    for c in contests:
        ok, status = check_contest(c)
        r = by.get(c.get("card"))
        if r is None:
            continue
        r.setdefault("contests", []).append(
            {"id": c["id"], "against": c.get("against"), "valid": ok, "status": status if ok else "invalid",
             "reason": (c.get("settlement") or {}).get("reason") if ok else status})
    return results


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
    cards = load_cards()
    results = [license_card(c, ev["records"], ev["documents"], giraffe, rejected, accepted, giraffe_run=run)
               for c in cards]
    contests = load_contests()
    attach_contests(results, contests)
    for r in results:
        grade_card(r, cards, contests)
    out = {"generated-by": "futon3c scripts/benefit_licensing.py", "giraffe-run": run, "results": results}
    path = os.path.join(CL, "licensing-results.json")
    tmp = path + ".tmp"
    json.dump(out, open(tmp, "w"), indent=1)
    os.replace(tmp, path)
    for r in results:
        print(r["id"], r["claimed"], "->", r["licensed"] or "-none-", r["verdict"], r["strength"]["grade"],
              ("link " + r["link"]) if r["link"] else "")
    return 0


if __name__ == "__main__":
    sys.exit(main())
