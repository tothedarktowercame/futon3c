#!/usr/bin/env python3
"""Serve wip/cascade-live.html, writing it when it is asked for and not on a timer.

Joe, 2026-11-30: "I want the page to be 'live' when it is accessed and to use a system of
caching so that it is efficient to load. I don't want it to be regenerated every 5 minutes
which seems wasteful given that there aren't users looking at it all the time."

When the page is asked for:
  1. A cheap look at whether anything it was written from has changed: the size and time of
     each file in its own source table, the store's count of each cascade record type (one
     question), and the name of Giraffe's newest run. This look is made at most once every
     LOOK_EVERY seconds.
  2. If something changed or the page is older than MAX_AGE, the generator runs (1 to 4 s
     since 2026-12-05; before that 27 to 156 s). The reader waits at most WAIT seconds for it.
  3. The reader is then sent what is on disk: the new page if the writing finished, the last
     one otherwise, with the writing carrying on after the reply. One writing at a time. Only
     when no page exists at all does a reader wait for the whole writing.
     The reply carries an ETag; a browser that already has this writing gets 304 and no body.
  4. After a new writing is sent, the browser walk and the outside checker run once in the
     background and replace cascade-live.verdict.json. Until they finish the page's promise
     strip reads "not yet checked" for that writing, which is true.
MAX_AGE exists because some of what the page shows moves without any source changing (how many
agents are at work, whether a named thing answers). Nobody asking means nothing runs.

If the generator fails, the last good file is sent, and it says when it was written.

  cascade_live_serve.py [port]      listens on 127.0.0.1 (default 7098); Caddy forwards the page to it
"""
import http.server, json, os, re, subprocess, sys, threading, time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
PAGE = os.environ.get("CASCADE_LIVE_OUT", "/var/www/zone.hyperreal.enterprises/wip/cascade-live.html")
MAX_AGE = 600
WAIT = 5  # seconds a reader waits for a writing before being sent the page already on disk
LOOK_EVERY = 15
sys.path.insert(0, HERE)
import cascade_store  # noqa: E402

_lock = threading.Lock()
KEY_FILE = os.path.expanduser("~/storage/cascade-live/cache/page-key.json")
_state = {"looked": 0.0, "checking": False, "log": []}


def written_key():
    """The key the page on disk was written under; None when unknown, which makes a writing due."""
    try:
        return json.load(open(KEY_FILE)).get("key")
    except (OSError, ValueError):
        return None


def keep_key(key):
    os.makedirs(os.path.dirname(KEY_FILE), exist_ok=True)
    tmp = "%s.%d" % (KEY_FILE, os.getpid())
    json.dump({"key": key, "at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())}, open(tmp, "w"))
    os.replace(tmp, KEY_FILE)


def note(msg):
    line = "%s %s" % (time.strftime("%H:%M:%SZ", time.gmtime()), msg)
    _state["log"] = (_state["log"] + [line])[-50:]
    print(line, flush=True)


def source_key():
    """What the page was written from, cheaply: a change here means a new writing is due."""
    try:
        page = open(PAGE, encoding="utf-8").read()
    except OSError:
        return None
    parts = []
    for path in sorted(set(re.findall(r'<tr data-path="([^"]+)"', page))):
        try:
            st = os.stat(os.path.expanduser(path))
            parts.append((path, st.st_size, int(st.st_mtime)))
        except OSError:
            parts.append((path, None, None))
    try:
        counts, _wm = cascade_store.census()
        parts.append(("store", sorted((t, counts.get(t)) for t in cascade_store.TYPES + ["lexicon/entity"])))
    except cascade_store.StoreError:
        parts.append(("store", "no answer"))
    try:
        runs = sorted(d for d in os.listdir(os.path.expanduser("~/storage/giraffe")) if d[:2] == "20")
        parts.append(("giraffe", runs[-1] if runs else None))
    except OSError:
        parts.append(("giraffe", None))
    return json.dumps(parts)


def check_in_background():
    if _state["checking"]:
        return
    _state["checking"] = True

    def run():
        try:
            r = subprocess.run(["bash", os.path.join(HERE, "publish-cascade-live.sh")], cwd=REPO, capture_output=True,
                               text=True, timeout=600, env=dict(os.environ, CASCADE_LIVE_SKIP_GEN="1"))
            last = [l for l in r.stdout.splitlines() if l.startswith("promises:")]
            note("checked: %s" % (last[-1] if last else "no verdict line (exit %d)" % r.returncode))
        except Exception as e:  # the page is already sent; a failed check leaves it "not yet checked"
            note("check failed: %r" % (e,))
        finally:
            _state["checking"] = False
    threading.Thread(target=run, daemon=True).start()


def write_if_due():
    """Look whether a writing is due and, if so, write. Holds the lock; one writing at a time."""
    with _lock:
        now = time.time()
        try:
            age = now - os.path.getmtime(PAGE)
        except OSError:
            age = None
        due = age is None or age > MAX_AGE
        if not due and now - _state["looked"] >= LOOK_EVERY:
            _state["looked"] = now
            due = source_key() != written_key()
        if not due:
            return "sent as it was"
        t0 = time.time()
        r = subprocess.run([sys.executable, os.path.join(HERE, "cascade_live_page.py")], cwd=REPO,
                           capture_output=True, text=True, timeout=300)
        if r.returncode == 0:
            how = "written again in %.1f s" % (time.time() - t0)
            keep_key(source_key())
            _state["looked"] = time.time()
            check_in_background()
        else:
            how = "the generator failed; this is the last good writing"
            note("generator failed: %s" % (r.stdout.strip().splitlines() or [r.stderr.strip()[-200:]])[-1][:200])
        note(how)
        return how


def write_in_background():
    """Start write_if_due unless one is already running. Never waits."""
    if _state.get("writing"):
        return False
    _state["writing"] = True

    def run():
        try:
            write_if_due()
        except Exception as e:  # the reader already has the last writing
            note("background writing failed: %r" % (e,))
        finally:
            _state["writing"] = False
    _state["writer"] = threading.Thread(target=run, daemon=True)
    _state["writer"].start()
    return True


def read_page():
    """(bytes, etag) of the file on disk. The generator replaces the file whole, so this is one writing."""
    with open(PAGE, "rb") as f:
        st = os.fstat(f.fileno())
        return f.read(), '"%x-%x"' % (st.st_mtime_ns, st.st_size)


def fresh_page():
    """(bytes, etag, how). When a page exists the reader waits at most WAIT for a look or a
    writing that is due, then gets whatever is on disk: the new page if the writing finished
    (the usual case since 2026-12-05, a writing being 1 to 4 s), the last one otherwise, with
    the writing carrying on after the reply. Only when there is no page at all does the reader
    wait for the whole writing."""
    if os.path.exists(PAGE):
        started = write_in_background()
        writer = _state.get("writer")
        if writer is not None:
            writer.join(WAIT)
        body, etag = read_page()
        if _state.get("writing"):
            how = "sent as it was; a writing is still running after %d s" % WAIT
        else:
            how = "current as of this request" if started else "sent as it was"
        return body, etag, how
    how = write_if_due()
    body, etag = read_page()
    return body, etag, how


class Handler(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        if self.path.split("?")[0] == "/_status":
            body = json.dumps({"page": PAGE, "max-age": MAX_AGE, "checking": _state["checking"], "writing": bool(_state.get("writing")), "log": _state["log"]}, indent=1).encode()
            self.send_response(200); self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(body))); self.end_headers(); self.wfile.write(body)
            return
        try:
            body, etag, how = fresh_page()
        except Exception as e:
            self.send_error(503, "the page could not be read or written: %r" % (e,))
            return
        if etag in [t.strip() for t in (self.headers.get("If-None-Match") or "").split(",")]:
            self.send_response(304)
            self.send_header("ETag", etag)
            self.send_header("Cache-Control", "no-cache")
            self.send_header("X-Cascade-Live", how)
            self.end_headers()
            return
        self.send_response(200)
        self.send_header("ETag", etag)
        self.send_header("Content-Type", "text/html; charset=utf-8")
        self.send_header("Cache-Control", "no-cache")
        self.send_header("X-Cascade-Live", how)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        if self.command != "HEAD":
            self.wfile.write(body)

    do_HEAD = do_GET

    def log_message(self, *args):
        pass


if __name__ == "__main__":
    port = int(sys.argv[1]) if len(sys.argv) > 1 else 7098
    note("serving %s on 127.0.0.1:%d; written when asked for, at most every %d s" % (PAGE, port, MAX_AGE))
    http.server.ThreadingHTTPServer(("127.0.0.1", port), Handler).serve_forever()
