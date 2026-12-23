"""Offline progress-page tests against the queue driver's SQLite schema."""

import sqlite3

import pytest

import ppq
import ppq_view as view


T0 = "2026-12-23T00:00:00Z"
T1 = "2026-12-23T01:00:00Z"
T2 = "2026-12-23T02:00:00Z"


@pytest.fixture
def db_path(tmp_path):
    path = tmp_path / "queue # test.sqlite"
    with sqlite3.connect(path) as db:
        db.executescript(ppq.SCHEMA)
    return path


def add_item(db, iid, parent=None, state="ready", created=T0, updated=None, form=None, outcome=None):
    db.execute("""insert into items(id,parent,form,state,outcome,created_at,updated_at)
                  values(?,?,?,?,?,?,?)""", (iid, parent, form or iid, state, outcome, created, updated))


def add_split(db):
    add_item(db, "root", state="split")
    add_item(db, "a", "root", state="done", created=T1, outcome="fix")
    add_item(db, "b", "root", state="done", created=T1, outcome="false-positive")
    add_item(db, "c", "root", created=T1)


def page(path):
    return view.render("test", *view.read_queue(path))


def test_split_replaces_one_leaf_with_three_and_records_history(db_path):
    with sqlite3.connect(db_path) as db:
        add_split(db)
    html = page(db_path)
    assert "done 2 of 3 leaves (66.7%)" in html
    assert f"<td>{T0}</td><td>added root</td><td>+1</td><td>1</td>" in html
    assert f"<td>{T1}</td><td>added a, added b, added c</td><td>+2</td><td>3</td>" in html
    assert '<th scope="row" style="padding-left:1.5em">a</th>' in html


def test_cancelled_child_drops_out_at_updated_at(db_path):
    with sqlite3.connect(db_path) as db:
        add_split(db)
        db.execute("update items set state = 'cancelled', updated_at = ? where id = 'c'", (T2,))
    html = page(db_path)
    assert "done 2 of 2 leaves (100.0%)" in html
    assert "finished 1 of 1 roots" in html
    assert f"<td>{T2}</td><td>cancelled c</td><td>-1</td><td>2</td>" in html
    assert "<td>cancelled</td>" in html  # Still inspectable in the tree.


def test_finished_root_requires_all_current_leaves_done(db_path):
    with sqlite3.connect(db_path) as db:
        add_split(db)
        add_item(db, "finished", state="done", outcome="approved")
    html = page(db_path)
    assert "done 3 of 4 leaves (75.0%)" in html
    assert "finished 1 of 2 roots" in html
    assert "<tr><td>ready</td><td>1</td></tr>" in html
    for outcome in ("fix", "false-positive", "approved"):
        assert f"<tr><td>{outcome}</td><td>1</td></tr>" in html
    with sqlite3.connect(db_path) as db:
        db.execute("update items set state = 'done' where id = 'c'")
    assert "finished 2 of 2 roots" in page(db_path)


def test_parent_is_leaf_again_when_its_last_child_is_cancelled(db_path):
    with sqlite3.connect(db_path) as db:
        add_item(db, "root", state="split")
        add_item(db, "child", "root", state="cancelled", created=T1, updated=T2)
    html = page(db_path)
    assert "done 0 of 1 leaves (0.0%)" in html
    assert f"<td>{T2}</td><td>cancelled child</td><td>+0</td><td>1</td>" in html


def test_cli_escapes_form_and_writes_standalone_page(db_path, tmp_path, monkeypatch):
    with sqlite3.connect(db_path) as db:
        add_item(db, "x", form="<script>alert('x')</script>")
        db.execute("insert into config values ('kind','spec')")
        db.executemany("insert into seats values(?,?,?)", [("active", "kimi", 1), ("hidden", "kimi", 0)])
    monkeypatch.setattr(view, "queue_path", lambda queue: db_path)
    out = tmp_path / "out"
    out.mkdir()
    dest = out / "index.html"
    dest.write_text("old page")
    view.main(["--queue", "demo", "--out", str(out)])
    html = dest.read_text()
    assert "<script>" not in html and "&lt;script&gt;alert" in html
    assert '<meta http-equiv="refresh" content="60">' in html
    assert "<td>active</td><td>kimi</td>" in html and "<td>hidden</td>" not in html
    assert "<td>kind</td><td>spec</td>" in html
    assert list(out.iterdir()) == [dest]
    assert dest.stat().st_mode & 0o777 == 0o644


def test_missing_wall_time_is_dash_but_reported_zero_is_zero(db_path):
    with sqlite3.connect(db_path) as db:
        add_item(db, "x", state="running")
        db.execute("insert into runs(item_id,seat,state,started_at) values('x','seat','running',?)", (T1,))
        db.execute("""insert into runs(item_id,seat,state,started_at,wall_s)
                      values('x','seat','done',?,0)""", (T0,))
    html = page(db_path)
    tree, recent = html.split('<section id="runs">')
    assert "<td>seat</td><td>2</td><td>—</td>" in tree
    assert f"<td>running</td><td>{T1}</td><td>—</td>" in recent
    assert f"<td>done</td><td>{T0}</td><td>0.0 s</td>" in recent


def test_open_queue_is_read_only(db_path):
    db = view.open_queue(db_path)
    try:
        with pytest.raises(sqlite3.OperationalError, match="readonly"):
            db.execute("insert into config values ('attempt','write')")
    finally:
        db.close()


def test_legacy_board_refuses_before_opening_db_or_writing(tmp_path, monkeypatch, capsys):
    path = tmp_path / "new.sqlite"
    out = tmp_path / "public"
    out.mkdir()
    monkeypatch.setattr(ppq, "WORK", ppq.WORK)
    monkeypatch.setattr(ppq, "board", lambda db: (out / "ppq.html").write_text("overwritten"))
    with pytest.raises(SystemExit) as exc:
        ppq.main(["--queue", "axolotl", "--db", str(path), "board"])
    assert exc.value.code != 0
    assert "ppq_view.py" in capsys.readouterr().err
    assert not path.exists() and not list(out.iterdir())
