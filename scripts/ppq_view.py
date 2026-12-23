#!/usr/bin/env python3
"""Render a standalone read-only progress snapshot of one ppq queue."""

import argparse
from collections import Counter, defaultdict
from contextlib import closing
from datetime import datetime, timezone
from html import escape
import os
from pathlib import Path
import sqlite3
from tempfile import NamedTemporaryFile


DASH = "—"


def queue_path(name):
    # Same defaults as ppq.py:45,52,1286, without importing the queue driver.
    if name == "paperprinter":
        return Path(os.environ.get("PPQ_DB", "/home/joe/storage/paperprinter-queue/queue.sqlite"))
    return Path("/home/joe/storage/ppq-queues") / name / "queue.sqlite"


def open_queue(path):
    db = sqlite3.connect(path.resolve().as_uri() + "?mode=ro", uri=True)
    db.row_factory = sqlite3.Row
    return db


def read_queue(path):
    with closing(open_queue(path)) as db:
        db.execute("BEGIN")  # Keep the item, run, seat and config reads in one snapshot.
        return (
            db.execute("""select id, parent, form, state, outcome, attempts, review, branch,
                                 commit_sha, created_at, updated_at
                          from items order by created_at, id""").fetchall(),
            db.execute("""select item_id, seat, state, started_at, wall_s
                          from runs order by started_at desc, id desc""").fetchall(),
            db.execute("select key, value from config order by key").fetchall(),
            db.execute("select name, provider from seats where enabled = 1 order by name").fetchall(),
        )


def children_by_parent(items):
    children = defaultdict(list)
    for item in items:
        children[item["parent"]].append(item)
    return children


def leaf_groups(items):
    """Group leaves by root on an active snapshot (ppq.py board/leaves, :1181)."""
    children = children_by_parent(items)

    def leaves(item):
        kids = children.get(item["id"], ())
        return [leaf for child in kids for leaf in leaves(child)] if kids else [item]

    return [leaves(root) for root in children[None]]


def utc_time(value):
    try:
        dt = datetime.fromisoformat(value.replace("Z", "+00:00"))
    except (AttributeError, ValueError):
        return None
    return dt.astimezone(timezone.utc) if dt.tzinfo else None


def iso(dt):
    return dt.isoformat().replace("+00:00", "Z")


def denominator_history(items):
    """Replay creation and final cancellation; coalesce events with the same timestamp."""
    events = defaultdict(list)
    undated = 0
    for item in items:
        created = utc_time(item["created_at"])
        cancelled = item["state"] == "cancelled"
        removed = utc_time(item["updated_at"]) if cancelled else None
        if created is None or (cancelled and (removed is None or removed < created)):
            undated += 1
            continue
        events[created].append(("added", item))
        if cancelled:
            events[removed].append(("cancelled", item))

    active = {}
    history = []
    previous = 0
    for time, batch in sorted(events.items()):
        # Apply births before cancellations at a shared timestamp, then count once.
        for change, item in sorted(batch, key=lambda event: event[0]):
            if change == "added":
                active[item["id"]] = item
            else:
                del active[item["id"]]
        count = sum(map(len, leaf_groups(active.values())))
        labels = ", ".join(f"{change} {item['id']}" for change, item in batch)
        history.append((iso(time), labels, f"{count - previous:+d}", count))
        previous = count
    return history, undated


def text(value):
    return DASH if value is None or value == "" else escape(str(value))


def wall_time(value):
    return None if value is None else f"{value:.1f} s"


def table(headers, rows):
    head = "".join(f'<th scope="col">{text(h)}</th>' for h in headers)
    body = "".join("<tr>" + "".join(f"<td>{text(v)}</td>" for v in row) + "</tr>" for row in rows)
    return f'<table><thead><tr>{head}</tr></thead><tbody>{body}</tbody></table>'


def item_tree(items, runs):
    children = children_by_parent(items)
    by_item = defaultdict(list)
    for run in runs:
        by_item[run["item_id"]].append(run)
    head = ("Item", "Form", "State", "Outcome", "Attempts", "Review", "Branch",
            "Commit", "Seats", "Runs", "Total wall time")
    columns = "".join(f'<th scope="col">{text(h)}</th>' for h in head)

    def row(item, depth):
        item_runs = by_item[item["id"]]
        seats = ", ".join(sorted({r["seat"] or DASH for r in item_runs}))
        times = [r["wall_s"] for r in item_runs]
        total = sum(times) if times and all(t is not None for t in times) else None
        commit = item["commit_sha"]
        fields = (item["form"], item["state"], item["outcome"], item["attempts"],
                  item["review"], item["branch"], commit[:10] if commit else None,
                  seats, len(item_runs), wall_time(total))
        cells = "".join(f"<td>{text(v)}</td>" for v in fields)
        yield f'<tr><th scope="row" style="padding-left:{depth + 0.5}em">{text(item["id"])}</th>{cells}</tr>'
        for child in children.get(item["id"], ()):
            yield from row(child, depth + 1)

    body = "".join(line for root in children[None] for line in row(root, 0))
    return f'<table><thead><tr>{columns}</tr></thead><tbody>{body}</tbody></table>'


def render(name, items, runs, config, seats):
    groups = leaf_groups(item for item in items if item["state"] != "cancelled")
    leaves = [leaf for group in groups for leaf in group]
    states = Counter(item["state"] for item in leaves)
    done = states["done"]
    proportion = f"{done / len(leaves):.1%}" if leaves else DASH
    outcomes = Counter(item["outcome"] for item in leaves if item["state"] == "done")
    state_order = ("ready", "running", "held", "done")
    state_rows = [(s, states[s]) for s in state_order]
    state_rows.extend((s, states[s]) for s in sorted(states.keys() - set(state_order), key=text))
    finished = sum(all(item["state"] == "done" for item in group) for group in groups)
    history, undated = denominator_history(items)
    recent = [(r["item_id"], r["seat"], r["state"], r["started_at"], wall_time(r["wall_s"]))
              for r in runs[:20]]
    rendered_at = iso(datetime.now(timezone.utc).replace(microsecond=0))
    return f"""<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta http-equiv="refresh" content="60">
<title>PPQ progress: {text(name)}</title>
<style>
body {{font: 1rem/1.5 system-ui, sans-serif; margin: 2rem auto; padding: 0 1rem; max-width: 100rem}}
table {{border-collapse: collapse; width: 100%; margin-bottom: 1rem}}
th, td {{border-bottom: 1px solid #8888; padding: .25em .5em; text-align: left; vertical-align: top}}
td {{overflow-wrap: anywhere; white-space: pre-wrap}}
.scroll {{overflow-x: auto}}
</style>
<header>
<h1>PPQ progress: {text(name)}</h1>
<p>Rendered at <time datetime="{rendered_at}">{rendered_at}</time> (UTC).</p>
<h2>Queue configuration</h2>
{table(("Key", "Value"), config)}
<h2>Enabled seats</h2>
{table(("Seat", "Provider"), seats)}
</header>
<main>
<section id="progress">
<h2>Progress</h2>
<p id="leaf-progress">done {done} of {len(leaves)} leaves ({proportion})</p>
<p id="root-progress">finished {finished} of {len(groups)} roots</p>
<p>A root is finished when all its non-cancelled leaves are done.
Splits into multiple children raise the leaf denominator, so the percentage can go down.</p>
<h3>Current leaves by state</h3>
{table(("State", "Leaves"), state_rows)}
<h3>Done leaves by outcome</h3>
{table(("Outcome", "Leaves"), sorted(outcomes.items(), key=lambda row: text(row[0])))}
</section>
<section id="history">
<h2>Leaf denominator history (UTC)</h2>
<p>Items enter at their <code>created_at</code>. Children replace their parent as leaves;
items currently cancelled are removed at their <code>updated_at</code>.
The database keeps only the latest update, not a cancellation log, so this reconstruction
can miss earlier cancellations or requeues and cannot order events at the same timestamp.
Items omitted from history for missing or unusable timestamps: {undated}.</p>
{table(("UTC time", "Items", "Leaf change", "New total"), history)}
</section>
<section id="tree">
<h2>Item tree</h2>
<p>Total wall time is shown only when all runs for an item have a recorded duration.</p>
<div class="scroll">{item_tree(items, runs)}</div>
</section>
<section id="runs">
<h2>Recent runs (last 20)</h2>
{table(("Item", "Seat", "State", "Start (UTC)", "Wall time"), recent)}
</section>
</main>
</html>
"""


def write_page(out, page):
    out.mkdir(parents=True, exist_ok=True)
    path = out / "index.html"
    temp = None
    try:
        with NamedTemporaryFile(mode="w", encoding="utf-8", dir=out, prefix=".ppq-", delete=False) as f:
            temp = Path(f.name)
            f.write(page)
        # NamedTemporaryFile creates 0600; the page is served by the web server.
        temp.chmod(0o644)
        temp.replace(path)
    finally:
        if temp is not None:
            temp.unlink(missing_ok=True)
    return path


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--queue", required=True)
    parser.add_argument("--out", required=True, type=Path)
    args = parser.parse_args(argv)
    print(write_page(args.out, render(args.queue, *read_queue(queue_path(args.queue)))))


if __name__ == "__main__":
    main()
