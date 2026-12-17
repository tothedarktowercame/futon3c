"""Read-only reconciliation of PaperPrinter inventory and scheduler handoffs."""
from collections import Counter, defaultdict
from datetime import datetime, timedelta
import hashlib
import html
import json

from paperprinter_scheduler import QC_DISPOSITIONS, SCHEMA

ACTIONS = {
    'dispatched': 'Dispatched; check live activity',
    'qc-active': 'QC dispatched',
    'qc-wait': 'Waiting for scheduler QC',
    'ready': 'Ready file: waiting for dispatch',
    'missing-successor': 'Trace the named successor',
    'expected-review': 'Verify review or repair history',
    'review-copy': 'Review the retained copy',
    'repair': 'Identify the unresolved change',
    'verify-pass': 'Verify what passed and what remains',
    'resume': 'Recover and finish the partial page',
    'inputs': 'Locate approved records',
    'trace': 'Trace the last checkpoint',
}
KINDS = {'author': 'Authoring', 'review': 'Independent review', 'repair': 'Repair',
         'gate': 'Qualification gate'}


def kind(value):
    return KINDS.get(value, 'Other work')


def task_kind(task_id, task):
    if (task.get('source') == 'latest-terminal-recovery-v1'
            and (task_id or '').startswith('terminal-recovery-terminal-recovery-')):
        return 'Repeat repair recovery'
    return kind(task.get('kind'))


def snapshot(state_path, queue_path, inventory, publication):
    """Produce one next action per unpublished page; never infer an acceptance."""
    state_bytes = state_path.read_bytes()
    state = json.loads(state_bytes)
    if state.get('schema') != SCHEMA:
        raise ValueError('unknown scheduler state schema')
    queue_bytes = queue_path.read_bytes()
    queue = {}
    for line in queue_bytes.splitlines():
        if not line.strip():
            continue
        task = json.loads(line)
        task_id = task['task_id']
        if task_id in queue:
            raise ValueError('duplicate scheduler ready task')
        queue[task_id] = task
    tasks = state['tasks']
    ready, dispatched, waiting, active = (defaultdict(list) for _ in range(4))
    active_ids = {item['task_id'] for item in state.get('qc_inflights', [])}
    for task_id, task in queue.items():
        if task_id not in tasks:
            ready[task['page']].append(task_id)
    for task_id, task in tasks.items():
        if task.get('status') == 'dispatched':
            dispatched[task['page']].append(task_id)
    for key, dest in [('qc_pending', waiting), ('qc_inflights', active)]:
        for item in state.get(key, []):
            if dest is active or item['task_id'] not in active_ids:
                dest[item['page']].append(item['task_id'])
    recent = defaultdict(set)
    last = {}
    as_of = datetime.fromisoformat(state['updated_at'])
    for item in state['qc_history']:
        page = item['page']
        outcome = item.get('qc_outcome') or {}
        disposition = outcome.get('disposition')
        if page not in publication or disposition not in QC_DISPOSITIONS:
            continue
        last[page] = item
        if item.get('finished_at'):
            when = datetime.fromisoformat(item['finished_at'])
            if as_of - timedelta(days=1) <= when <= as_of:
                task_id = item.get('task_id')
                recent[(task_kind(task_id, tasks.get(task_id, {})), disposition)].add(page)
    rows = {}
    for page, evidence in inventory['rows'].items():
        retained = evidence['evidence']
        packet = retained.get('packet')
        receipt = retained.get('blocked')
        later = bool(packet and receipt and datetime.fromisoformat(receipt['at']) > datetime.fromisoformat(packet['at']))
        qc = last.get(page, {})
        outcome = qc.get('qc_outcome', {})
        successor = outcome.get('successor_task_id') or qc.get('gate_successor_task_id')
        disposition = outcome.get('disposition')
        task_id = None
        for action, stage in [('dispatched', dispatched), ('qc-active', active), ('qc-wait', waiting), ('ready', ready)]:
            if stage[page]:
                task_id = successor if successor in stage[page] else stage[page][0]
                break
        else:
            if successor and successor not in tasks and successor not in queue:
                action, task_id = 'missing-successor', successor
            elif disposition in ('FAILURE', 'BLOCKED', 'CHANGES_REQUIRED'):
                action = 'repair' if disposition == 'CHANGES_REQUIRED' else 'expected-review'
            elif later or evidence['category'] == 'blocked':
                action = 'expected-review'
            elif disposition == 'PASS':
                action = 'verify-pass'
            else:
                action = {'packet': 'review-copy', 'partial': 'resume',
                          'missing-input': 'inputs'}.get(evidence['category'], 'trace')
        stage_task = tasks.get(task_id) or queue.get(task_id)
        qc_task_id = qc.get('task_id')
        rows[page] = {'action': action, 'kind': task_kind(task_id, stage_task) if stage_task else None,
                      'task_id': task_id, 'qc': disposition,
                      'qc_kind': task_kind(qc_task_id, tasks.get(qc_task_id, {})) if qc else None,
                      'packet': packet, 'later_receipt': later, 'category': evidence['category']}
    return {'as_of': state['updated_at'], 'inventory_as_of': inventory['as_of'],
            'state_sha256': hashlib.sha256(state_bytes).hexdigest(),
            'ready_sha256': hashlib.sha256(queue_bytes).hexdigest(),
            'rows': rows,
            'recent': [{'kind': k, 'disposition': d, 'pages': len(pages)}
                       for (k, d), pages in sorted(recent.items())],
            'published': sum(value != 'pending' for value in publication.values()),
            'accepted': sum(value == 'accepted' for value in publication.values())}


def render(value):
    if not value:
        return ''
    esc = html.escape
    rows = value['rows']
    counts = Counter(r['action'] for r in rows.values())
    packets = sum(bool(r['packet']) for r in rows.values())
    grouped = []
    for key, label in ACTIONS.items():
        if key not in counts:
            continue
        entries = []
        kinds = Counter()
        for page, row in sorted(rows.items()):
            if row['action'] != key:
                continue
            if row['kind']:
                kinds[row['kind']] += 1
            task = f'<br><small>{esc(row["task_id"])}</small>' if row['task_id'] else ''
            packet = row['packet']
            artifact = (f'<code>{esc(packet["html_sha256"][:12])}</code>' if packet
                        else esc(row['category'].replace('-', ' ')))
            if row['later_receipt']:
                artifact += ' · later note to reconcile'
            qc = f'{row["qc_kind"]}: {row["qc"].replace("_", " ").lower()}' if row['qc'] else 'Not recorded'
            entries.append(f'<tr><td><a href="#page-{esc(page)}">{esc(page)}</a></td><td>{esc(row["kind"] or label)}{task}</td>'
                           f'<td>{artifact}</td><td>{esc(qc)}</td></tr>')
        kind_summary = ', '.join(f'{count} {name.lower()}' for name, count in sorted(kinds.items()))
        breakdown = f' <small>({esc(kind_summary)})</small>' if kind_summary else ''
        grouped.append(f'<details><summary id="action-{key}"><strong>{counts[key]}</strong> {label}{breakdown}</summary>'
                       '<div class="table-scroll"><table><thead><tr><th>Page</th><th>Work / task</th><th>Retained evidence</th>'
                       f'<th>Last scheduler QC (not an HTML verdict)</th></tr></thead><tbody>{"".join(entries)}</tbody></table></div></details>')
    recent = ''.join(f'<li>{esc(row["kind"])} — {esc(row["disposition"].replace("_", " ").lower())}: '
                     f'{row["pages"]} distinct pages</li>' for row in value['recent'])
    return ('<section id="work-board"><h2>What has been done, and what happens next</h2>'
            f'<p><strong>{value["published"]}</strong> pages have canonical proof HTML in this release, '
            f'including <strong>{value["accepted"]}</strong> machine-qualified. '
            f'Of the <strong>{len(rows)}</strong> without a canonical proof release, '
            f'<strong>{packets}</strong> have a recoverable render with an author receipt. '
            'A recoverable render is not an independent review or a publication decision. '
            '<a href="#author-inventory">See retained artifact evidence</a>.</p>'
            f'<p>Scheduler tick: <time>{esc(value["as_of"])}</time>. Retained author inventory: '
            f'<time>{esc(value["inventory_as_of"])}</time>. These are dated records, not live cores or proof clearance.</p>'
            '<h3>Next action for each page without a canonical proof release</h3>'
            '<p>One row per page. The board gives recorded scheduler work precedence; the remaining groups are '
            'triage suggestions, not extra queues. “Ready file” means persisted and not dispatched; it is not '
            'a forecast of auto-generated work. “Repeat repair recovery” is a retry of an earlier recovery task, '
            'not new authoring. A later note is not proof of a current blocker.</p>'
            + ''.join(grouped) + '<details><summary>What QC recorded in the 24 hours up to this scheduler tick</summary>'
            '<p>Distinct pages per task kind and outcome (groups can overlap). A pass on a repair or intake is not '
            'a page qualified, a failure is not necessarily a proof defect, and job exits do not count as work achieved.</p>'
            + (f'<ul>{recent}</ul>' if recent else '<p>No dated QC outcomes in that window.</p>') + '</details></section>')
