#!/usr/bin/env python3
"""cascade_live_serve: a reader never waits for a writing when a page exists.

  python3 scripts/cascade_live_serve_test.py
"""
import os, sys, tempfile, threading, time, types, http.server, urllib.request, urllib.error

HERE = os.path.dirname(os.path.abspath(__file__))
tmp = tempfile.mkdtemp(prefix="clive-test-")
os.environ["CASCADE_LIVE_OUT"] = os.path.join(tmp, "page.html")
sys.path.insert(0, HERE)
import cascade_live_serve as S  # noqa: E402

S.KEY_FILE = os.path.join(tmp, "key.json")
S.source_key = lambda: "k"
S.check_in_background = lambda: None
SLOW = 2.0
S.WAIT = 0.3  # shorter than a writing: the slow-writing cases
runs = []


def slow_generator(*a, **k):
    """Stands in for cascade_live_page.py: takes SLOW seconds, then replaces the page whole."""
    runs.append(time.time())
    time.sleep(SLOW)
    t = S.PAGE + ".tmp"
    open(t, "w").write("writing %d" % len(runs))
    os.replace(t, S.PAGE)
    return types.SimpleNamespace(returncode=0, stdout="", stderr="")


S.subprocess = types.SimpleNamespace(run=slow_generator)
server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), S.Handler)
threading.Thread(target=server.serve_forever, daemon=True).start()
URL = "http://127.0.0.1:%d/" % server.server_address[1]


def get(headers=None):
    t0 = time.time()
    try:
        r = urllib.request.urlopen(urllib.request.Request(URL, headers=headers or {}), timeout=30)
        return r.status, r.read().decode(), r.headers, time.time() - t0
    except urllib.error.HTTPError as e:
        return e.code, "", e.headers, time.time() - t0


def wait_idle():
    while S._state.get("writing"):
        time.sleep(0.05)


# 1. No page at all: the reader waits for the first writing.
status, body, _h, took = get()
assert (status, body) == (200, "writing 1") and took >= SLOW, (status, body, took)

# 2. Page exists and is old: the old page comes back at once, and a writing starts.
wait_idle()
old = time.time() - S.MAX_AGE - 5
os.utime(S.PAGE, (old, old))
status, body, h, took = get()
assert (status, body) == (200, "writing 1"), (status, body)
assert took < SLOW / 2, "the reader waited %.2f s for a writing" % took  # WAIT, not the writing
assert len(runs) == 2, runs

# 3. Asked again while that writing runs: still at once, and no second writing starts.
status, body, _h, took = get()
assert body == "writing 1" and took < SLOW / 2 and len(runs) == 2, (body, took, runs)

# 4. After the writing, the next request gets the new page, with a different ETag.
wait_idle()
status, body, h2, _ = get()
assert body == "writing 2" and h2["ETag"] != h["ETag"], (body, h2["ETag"], h["ETag"])

# 5. A browser holding this writing gets 304 and no body; one holding the old one gets 200.
wait_idle()
status, body, _h, _ = get({"If-None-Match": h2["ETag"]})
assert (status, body) == (304, ""), (status, body)
status, body, _h, _ = get({"If-None-Match": h["ETag"]})
assert (status, body) == (200, "writing 2"), (status, body)

# 6. Fresh page, nothing changed: no writing.
wait_idle()
S._state["looked"] = 0.0
n = len(runs)
get(); wait_idle()
assert len(runs) == n, "a writing ran with nothing changed"

# 7. A writing quicker than the wait: the same request gets the new page.
wait_idle()
S.WAIT = SLOW + 2
old = time.time() - S.MAX_AGE - 5
os.utime(S.PAGE, (old, old))
n = len(runs)
status, body, _h, took = get()
assert len(runs) == n + 1 and body == "writing %d" % len(runs), (body, runs)
assert SLOW <= took < S.WAIT, took

# 8. The real source-key path notices a supported source-table change. This is the
# production seam used for the authority ledger and working-model fixture.
wait_idle()
dependency = os.path.join(tmp, "authority.jsonl")
open(dependency, "w").write("one\n")
open(S.PAGE, "w").write('<table><tr data-path="%s"></tr></table>' % dependency)
S.cascade_store.census = lambda: ({t: 0 for t in S.cascade_store.TYPES}, None)
# The test replaced source_key above; restore the implementation from the module source.
import importlib
S = importlib.reload(S)
S.KEY_FILE = os.path.join(tmp, "key.json")
S.PAGE = os.environ["CASCADE_LIVE_OUT"]
S.cascade_store.census = lambda: ({t: 0 for t in S.cascade_store.TYPES}, None)
before = S.source_key()
S.keep_key(before)
S._state["looked"] = 0.0
S.check_in_background = lambda: None
S.subprocess = types.SimpleNamespace(run=slow_generator)
open(dependency, "a").write("two\n")
after = S.source_key()
assert before != after, "a supported source change did not invalidate the cache key"
run_count = len(runs)
S.write_if_due()
assert len(runs) == run_count + 1, "supported source change did not run the projection producer"

print("ok: 8 cases; supported-source-change invalidates cache and runs producer")
