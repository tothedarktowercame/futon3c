#!/usr/bin/env python3
"""Test the cached cascade bundle behind publish-cascade-snapshot.sh.

Runs the real script against a stub HTTP server (no live :7070 load) with temp
CASCADE_BUNDLE_DIR / CASCADE_OUT and stubbed ways-of-working probe and argument dir.

Covers (Joe, 2026-11-24):
  - two runs with unchanged inputs -> derived sections all "reused": true, bytes identical
  - changing layers.json -> only that section's sha changes
  - the HTML's inlined CASCADE_SNAPSHOT equals the bundle files' contents
  - the manifest never points at a missing file (atomic per-file rename, manifest last)

Run: python3 scripts/test_cascade_bundle.py   (each publish run is capped well under 2 min;
timeout is failure.)
"""
import hashlib
import http.server
import json
import time
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
import threading

REPO = pathlib.Path(__file__).resolve().parent.parent
PUBLISH = REPO / "scripts" / "publish-cascade-snapshot.sh"
RUN_TIMEOUT = 110  # seconds; the requisition's budget is 2 minutes for the whole gate

SUMMARY = {"cascade": "summary", "ok": True}
GRAPH = {"section-status": {"alpha": {"status": "ok"}}, "tickets": {"items": []}}
FORWARD = {"forward": True}

PROBE_STUB = """#!/usr/bin/env python3
# Stub for ways-of-working-probe.py: same CLI, deterministic outputs hashed from the inputs.
import hashlib, json, pathlib, sys
args = sys.argv[1:]
flags, pos, i = {}, [], 0
while i < len(args):
    if args[i].startswith("--") and args[i] != "--assemble":
        flags[args[i]] = args[i + 1]; i += 2
    elif args[i] == "--assemble":
        flags["--assemble"] = True; i += 1
    else:
        pos.append(args[i]); i += 1
rdir = pathlib.Path(flags.get("--results-dir", "."))
rdir.mkdir(parents=True, exist_ok=True)
if "--run" in flags:
    h = hashlib.sha256(pathlib.Path(flags["--summary"]).read_bytes()
                       + pathlib.Path(flags["--graph"]).read_bytes()).hexdigest()[:12]
    live = {"monitor": "held", "invariant": "held", "observed-at": "2026-11-24T00:00:00+00:00",
            "violations": [], "violation-count": 0, "evidence": ["stub " + h]}
    (rdir / (flags["--run"] + ".json")).write_text(json.dumps({"probe": flags["--run"], "live": live}))
    sys.exit(0)
if flags.get("--assemble"):
    decl = json.loads(pathlib.Path(pos[0]).read_text())
    parts = [w.get("probe", "none") for w in decl["ways"]]
    doc = {"schema": "ways-of-working-live-v1", "ways": [], "probe-results": {}}
    for p in sorted(set(parts)):
        f = rdir / (p + ".json")
        doc["probe-results"][p] = json.loads(f.read_text()) if f.exists() else None
    pathlib.Path(pos[1]).write_text(json.dumps(doc, sort_keys=True))
    sys.exit(0)
sys.exit(2)
"""

WOW_DECL = {"as-of": "2026-11-24", "states": {}, "provenance": "test",
            "ways": [{"way": "a", "probe": "cascade-standards"},
                     {"way": "b", "probe": "draw-pile"},
                     {"way": "c", "probe": "none"},
                     {"way": "d", "probe": "external"}]}

REPORT_BB = """(require '[cheshire.core :as json])
(let [wow (json/parse-string (slurp (second *command-line-args*)))]
  (spit "report.json" (json/generate-string {:recomputed true :wow-null (nil? wow)})))
"""


def sha(b):
    return hashlib.sha256(b).hexdigest()


class Handler(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        body = {"/api/alpha/cascade-real": SUMMARY,
                "/api/alpha/cascade-real/graph": GRAPH,
                "/api/alpha/forward-model": FORWARD}.get(self.path)
        if body is None:
            self.send_error(404)
            return
        # Live endpoints stamp every response; model that, or the cache is only tested on
        # inputs that never occur in production (claude-5 review of c99cd09b9).
        body = dict(body)
        if self.path != "/api/alpha/forward-model":
            body["as-of-ms"] = time.time_ns() // 1000
        if self.path == "/api/alpha/cascade-real/graph":
            body["cache"] = {"reused": [str(time.time_ns())]}
        data = json.dumps(body, sort_keys=True).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def log_message(self, *a):
        pass


def run_publish(env):
    r = subprocess.run(["bash", str(PUBLISH)], env=env, capture_output=True, text=True,
                       timeout=RUN_TIMEOUT)
    if r.returncode != 0:
        print(r.stdout)
        print(r.stderr, file=sys.stderr)
        raise SystemExit(f"publish run failed ({r.returncode})")
    return r


def read_manifest(bundle):
    return json.loads((bundle / "manifest.json").read_text())


def main():
    tmp = pathlib.Path(tempfile.mkdtemp(prefix="cascade-bundle-test-"))
    try:
        server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        threading.Thread(target=server.serve_forever, daemon=True).start()
        base = f"http://127.0.0.1:{server.server_address[1]}"

        argdir = tmp / "argument"
        argdir.mkdir()
        (argdir / "apex.edn").write_text("{:nodes [] :edges []}\n")
        (argdir / "report.bb").write_text(REPORT_BB)
        (argdir / "report.json").write_text(json.dumps({"committed": True}))

        probe = tmp / "wow_probe_stub.py"
        probe.write_text(PROBE_STUB)
        decl = tmp / "wow.json"
        decl.write_text(json.dumps(WOW_DECL))
        layers = tmp / "layers.json"
        layers.write_text(json.dumps({"layers": [1, 2, 3]}))
        giraffe = tmp / "giraffe.json"
        giraffe.write_text(json.dumps({"giraffe": True}))
        intermediate = tmp / "intermediate.json"
        intermediate.write_text(json.dumps({"theses": []}))
        wip = tmp / "wip-cards.json"
        wip.write_text(json.dumps({"cards": []}))
        thesis = tmp / "apex-thesis.json"
        thesis.write_text(json.dumps({"thesis": "t"}))

        bundle = tmp / "bundle"
        out = tmp / "page.html"
        env = dict(os.environ,
                   CASCADE_BASE=base,
                   CASCADE_BUNDLE_DIR=str(bundle),
                   CASCADE_OUT=str(out),
                   CASCADE_ARGUMENT_DIR=str(argdir),
                   CASCADE_WOW=str(decl),
                   CASCADE_WOW_PROBE=str(probe),
                   CASCADE_WOW_RESULTS_DIR=str(tmp / "wow-results"),
                   CASCADE_LAYERS=str(layers),
                   CASCADE_GIRAFFE=str(giraffe),
                   CASCADE_INTERMEDIATE=str(intermediate),
                   CASCADE_WIP=str(wip),
                   CASCADE_THESIS=str(thesis),
                   CASCADE_TRIES="2")

        print("run 1: cold bundle ...")
        run_publish(env)
        m1 = read_manifest(bundle)
        bytes1 = {f.name: f.read_bytes() for f in bundle.glob("*.json") if f.name != "manifest.json"}

        derived = ["ways-of-working-live.json", "partition-tree.json",
                   "argument-report.json", "argument-source.json", "argument-meta.json"]
        for d in derived:
            assert d in (s["file"] for s in m1["sections"].values()), f"missing section {d}"
        assert m1["sections"]["ways-of-working-live.json"]["reused"] is False
        # bb is present on this host -> the argument report is live
        assert m1["sections"]["argument-report.json"]["live"] is True, m1["sections"]["argument-report.json"]

        print("run 2: unchanged inputs -> all derived reused ...")
        run_publish(env)
        m2 = read_manifest(bundle)
        bytes2 = {f.name: f.read_bytes() for f in bundle.glob("*.json") if f.name != "manifest.json"}
        for key, s in m2["sections"].items():
            if s["file"] in derived or s["live"] is None:
                assert s["reused"] is True, f"{key} not reused on unchanged inputs"
        fetched = {"summary.json", "graph.json", "forward.json"}
        assert {k: v for k, v in bytes1.items() if k not in fetched} == \
               {k: v for k, v in bytes2.items() if k not in fetched}, \
            "reused section bytes changed on an unchanged-inputs run"
        # run-2 manifest points only at files that exist with matching sha
        for key, s in m2["sections"].items():
            path = bundle / s["file"]
            assert path.exists() and sha(path.read_bytes()) == s["sha256"]

        print("run 3: layers.json changes -> only that section's sha changes ...")
        layers.write_text(json.dumps({"layers": [1, 2, 3, 4]}))
        run_publish(env)
        m3 = read_manifest(bundle)
        for key in m1["sections"]:
            s1, s3 = m1["sections"][key], m3["sections"][key]
            if s1["file"] == "layers.json":
                assert s1["sha256"] != s3["sha256"] and s3["reused"] is False
            elif s1["file"] in ("summary.json", "graph.json", "forward.json"):
                pass  # fetched every run
            else:
                assert s1["sha256"] == s3["sha256"], f"{key} sha changed with layers.json"
                assert s3["reused"] is True, f"{key} recomputed when only layers.json changed"

        print("run 2b: a probe re-observes the same result -> ways-of-working reused; a changed verdict -> rebuilt ...")
        ext = tmp / "wow-results" / "external.json"
        def write_ext(observed, count):
            ext.write_text(json.dumps({"probe": "external", "observed-at": observed,
                                       "live": {"monitor": "on", "invariant": "failing" if count else "holding",
                                                "observed-at": observed, "last-observation": observed,
                                                "violations": [], "violation-count": count}}))
        write_ext("2026-11-24T10:00:00+00:00", 0)
        run_publish(env)
        write_ext("2026-11-24T10:05:00+00:00", 0)   # same result, new observation time
        run_publish(env)
        m2b = read_manifest(bundle)
        assert m2b["sections"]["ways-of-working-live.json"]["reused"] is True, "wow rebuilt for a timestamp-only probe rewrite"
        assert m2b["sections"]["partition-tree.json"]["reused"] is True, "partition-tree recomputed on timestamp-only change"
        write_ext("2026-11-24T10:10:00+00:00", 3)   # the verdict changes
        run_publish(env)
        m2c = read_manifest(bundle)
        assert m2c["sections"]["ways-of-working-live.json"]["reused"] is False, "wow reused after a probe verdict changed"

        print("checking the HTML's inlined snapshot equals the bundle files ...")
        html = out.read_text()
        m = re.search(r"var CASCADE_SNAPSHOT=(.*?);\n  var SNAPSHOT_AT=", html, re.S)
        assert m, "CASCADE_SNAPSHOT not inlined"
        snap = json.loads(m.group(1))
        for key, s in m3["sections"].items():
            data = json.loads((bundle / s["file"]).read_bytes())
            assert snap[key] == data, f"snapshot[{key!r}] != bundle {s['file']}"
        assert "snapshot" in html

        print("checking atomicity invariants ...")
        leftovers = [f.name for f in bundle.iterdir() if ".tmp." in f.name]
        assert not leftovers, f"tmp files left in bundle: {leftovers}"
        # every file the manifest points at exists and matches its recorded sha
        for key, s in read_manifest(bundle)["sections"].items():
            path = bundle / s["file"]
            assert path.exists(), f"manifest points at missing {s['file']}"
            assert sha(path.read_bytes()) == s["sha256"], f"{s['file']} sha mismatch"

        print("PASS: cascade bundle cache, reuse, invalidation, HTML parity, atomicity")
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    main()
