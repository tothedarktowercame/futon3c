import hashlib
import json
from pathlib import Path
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'scripts'))
try:
    import paperprinter_workflow as workflow
    import update_paperprinter_live_status as updater
finally:
    sys.path.pop(0)


class WorkBoardTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.state_path = self.root / 'state.json'
        self.queue_path = self.root / 'ready.jsonl'
        self.pages = ['a00J05', 'b96J03', 't97J06']
        self.publication = dict.fromkeys(self.pages, 'pending') | {'a93J03': 'accepted'}
        self.time = '2026-12-17T16:40:46Z'
        self.state = {'schema': workflow.SCHEMA, 'updated_at': self.time, 'tasks': {}, 'qc_history': []}
        self.inventory = {'as_of': self.time, 'rows': {
            page: {'evidence': {}, 'category': 'checkpoint'} for page in self.pages}}

    def write(self, tasks=()):
        self.state_path.write_text(json.dumps(self.state))
        self.queue_path.write_text(''.join(json.dumps(task) + '\n' for task in tasks))

    def snap(self):
        return workflow.snapshot(self.state_path, self.queue_path, self.inventory, self.publication)

    def test_successor_ready_vs_absent_and_pass_does_not_qualify(self):
        self.state['tasks']['repair'] = {'kind': 'repair', 'page': 'a00J05', 'status': 'terminal'}
        self.state['qc_history'] = [
            {'page': page, 'task_id': 'repair', 'finished_at': self.time,
             'qc_outcome': {'disposition': 'PASS', 'successor_task_id': successor}}
            for page, successor in [('a00J05', 'rereview'), ('b96J03', 'not-present'), ('a00J05', 'rereview')]]
        self.write([{'task_id': 'rereview', 'page': 'a00J05', 'kind': 'review'}])
        snap = self.snap()
        self.assertEqual('ready', snap['rows']['a00J05']['action'])
        self.assertEqual('Independent review', snap['rows']['a00J05']['kind'])
        self.assertEqual('missing-successor', snap['rows']['b96J03']['action'])
        self.assertEqual([{'kind': 'Repair', 'disposition': 'PASS', 'pages': 2}], snap['recent'])
        self.assertEqual((1, 1), (snap['published'], snap['accepted']))
        self.assertNotIn('a93J03', snap['rows'])

    def test_one_action_qc_inflight_does_not_also_count_as_waiting(self):
        item = {'page': 'a00J05', 'task_id': 'finished'}
        self.state.update(qc_pending=[item], qc_inflights=[item])
        self.write([{'task_id': 'later', 'page': 'a00J05', 'kind': 'review'}])
        self.assertEqual('qc-active', self.snap()['rows']['a00J05']['action'])

    def test_repeat_repair_recovery_is_visible(self):
        task_id = 'terminal-recovery-terminal-recovery-some-repair'
        self.state['tasks'][task_id] = {'kind': 'repair', 'page': 'a00J05', 'status': 'terminal',
                                        'source': 'latest-terminal-recovery-v1'}
        self.state['qc_pending'] = [{'page': 'a00J05', 'task_id': task_id}]
        self.write()
        value = self.snap()
        self.assertEqual('Repeat repair recovery', value['rows']['a00J05']['kind'])
        self.assertEqual('Waiting for QC · repeat repair recovery', workflow.row_labels(value)['a00J05']['label'])

    def test_feed_fragment_is_manifest_and_inventory_bound(self):
        manifest = self.root / 'release-manifest.tsv'
        manifest.write_text('page\tevidence\n' + ''.join(f'{k}\t{v}\n' for k, v in self.publication.items()))
        digest = hashlib.sha256(manifest.read_bytes()).hexdigest()
        inv = self.root / 'author-inventory.json'
        inv.write_text(json.dumps(self.inventory | {'manifest_sha256': digest, 'git_since': self.time,
                                                  'schema': 'paperprinter-author-inventory/v1'}))
        self.write([{'task_id': '<review>', 'page': 'a00J05', 'kind': 'review'}])
        result = updater.refresh_work_board(manifest, self.state_path, self.queue_path)
        self.assertEqual(digest, result['manifest_sha256'])
        self.assertEqual(hashlib.sha256(inv.read_bytes()).hexdigest(), result['inventory_sha256'])
        self.assertEqual('Waiting for dispatch · independent review', result['rows']['a00J05']['label'])
        self.assertEqual('<review>', result['rows']['a00J05']['task'])
        self.assertNotIn('html', result)
