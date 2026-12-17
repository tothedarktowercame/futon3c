"""Read-only reconciliation of PaperPrinter inventory and scheduler handoffs."""
from collections import defaultdict
from datetime import datetime, timedelta
import hashlib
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



DISPLAY_ACTIONS = ACTIONS | {
    'dispatched': 'Dispatched', 'qc-active': 'QC dispatched', 'qc-wait': 'Waiting for QC',
    'ready': 'Waiting for dispatch', 'missing-successor': 'Trace missing handoff',
    'expected-review': 'Check review history', 'review-copy': 'Review the draft',
    'repair': 'Identify the needed fix', 'verify-pass': 'Confirm what passed',
    'resume': 'Finish the partial draft', 'author-recovered': 'Author from recovered records', 'trace': 'Check last checkpoint',
}


def row_labels(value):
    result = {}
    for page, row in (value or {}).get('rows', {}).items():
        key = row['action']
        label = DISPLAY_ACTIONS[key]
        if row['kind']:
            label += ' · ' + row['kind'].lower()
        qc = ('Scheduler QC (' + row['qc_kind'].lower() + '): ' + row['qc'].replace('_', ' ').lower()
              if row['qc'] else None)
        result[page] = {'key': key, 'label': label, 'task': row['task_id'], 'qc': qc}
    return result
