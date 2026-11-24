"""Dump one object list (items or edges) of the newest complete Giraffe run.
Usage: giraffe_dump.py GIRAFFE_ROOT items|edges -> run-id line, then EDN bodies separated by NUL."""
import os, re, sqlite3, sys
# Used by scripts/benefit_licensing.py (row-7 PENDING test reads open items from it).
root, kind = sys.argv[1], sys.argv[2]
runs = sorted(d for d in os.listdir(root) if re.match(r"^\d{8}T", d)
              and os.path.isfile(os.path.join(root, d, "manifest.edn")))
if not runs:
    sys.exit(0)
run = runs[-1]
inp = open(os.path.join(root, run, "input.edn")).read()
m = re.search(r":" + kind + r"\s*\{:giraffe/object-ref\s*\"([0-9a-f]{64})\"", inp)
db = sqlite3.connect(f"file:{os.path.join(root, 'objects.sqlite')}?mode=ro", uri=True)
def body(sha):
    r = db.execute("select body from objects where sha=?", (sha,)).fetchone()
    if not r: return None
    return r[0].decode() if isinstance(r[0], bytes) else r[0]
sys.stdout.write(run + "\n")
for sha in re.findall(r"\"([0-9a-f]{64})\"", (body(m.group(1)) if m else "") or ""):
    b = body(sha)
    if b: sys.stdout.write(b + "\0")
