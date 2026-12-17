import hashlib
import json
from pathlib import Path
import sys
import unittest

SCRIPTS = Path(__file__).resolve().parents[1] / 'scripts'
sys.path.insert(0, str(SCRIPTS))
try:
    import paperprinter_author_inventory as inventory
    import publish_paperprinter_aligned as publisher
finally:
    sys.path.remove(str(SCRIPTS))


class AuthorInventoryTest(unittest.TestCase):
    def test_git_evidence_is_not_job_exit_or_html_presence(self):
        page = 't03J04'
        full = f'{inventory.ROOT}/html/{page}.html'
        run = f'{inventory.ROOT}/source/{page}-run.md'
        blocked = f'{inventory.ROOT}/source/{page}-later-blocker.md'
        fragment = f'{inventory.ROOT}/source/{page}-authored-batch-01.html'
        html = b'<html><table></table></html>'
        digest = hashlib.sha256(html).hexdigest()
        history = (f'\x1enew\t2026-12-17T15:00:00+00:00\n\n{blocked}\n'
                   f'\x1egood\t2026-12-17T14:00:00+00:00\n\n{run}\n'
                   f'\x1ebad\t2026-12-17T13:00:00+00:00\n\n{run}\n{full}\n'
                   f'\x1epart\t2026-12-17T12:00:00+00:00\n\n{fragment}\n')
        blobs = {('new', blocked): b'# Later blocker\nStatus: EXACT BLOCKER',
                 ('good', full): html,
                 ('good', run): f'Status: **PAGE PACKET READY FOR INDEPENDENT REVIEW**. HTML `{digest}`'.encode(),
                 ('bad', full): html,
                 ('bad', run): f'Status: DEADLINE MISS — not ready. HTML `{digest}`'.encode()}
        class Reader:
            def get(self, commit, path):
                return blobs.get((commit, path))
        value = inventory.scan(history, {page, 't00A04'}, Reader())
        self.assertEqual(value['t00A04'], {})
        self.assertEqual(value[page]['blocked']['commit'], 'new')
        self.assertEqual(value[page]['packet']['commit'], 'good')
        self.assertEqual(value[page]['packet']['html_sha256'], digest)
        self.assertEqual(value[page]['partial']['commit'], 'part')
        blobs['good', full] += b'not what the receipt hashed'
        self.assertNotIn('packet', inventory.scan(history, {page}, Reader())[page])

    def test_index_inventory_is_separate_and_manifest_bound(self):
        now = '2026-12-17T17:20:00+00:00'
        snapshot = {'schema': inventory.SCHEMA, 'manifest_sha256': 'manifest', 'git_since': now, 'as_of': now,
                    'rows': {'t03J04': {'category': 'packet', 'evidence': {'packet': {'at': now},
                             'blocked': {'at': '2026-12-17T17:21:00+00:00'}}}}}
        data = json.dumps(snapshot).encode()
        with self.assertRaisesRegex(publisher.PublicationError, 'exact pending manifest'):
            publisher.read_author_inventory(data, 'wrong', {'t03J04'})
        with self.assertRaisesRegex(publisher.PublicationError, 'exact pending manifest'):
            publisher.read_author_inventory(data, 'manifest', {'t03J04', 't00A04'})
        checked = publisher.read_author_inventory(data, 'manifest', {'t03J04'})
        rows = [{'page': 't03J04', 'ordinal': 1, 'evidence': 'pending', 'workflow': '-',
                 'html': None, 'note': '', 'lean_browse': True}]
        output = publisher.render_index(rows, 'release', {'pending': 1, 'accepted': 0,
                                        'preview': 0, 'legacy-completed': 0}, author_inventory=checked)
        self.assertIn('Rendered packet candidate: <strong>1</strong>', output)
        self.assertIn('Rendered packet candidate · later blocker receipt', output)
        self.assertIn('No canonical proof published: <strong>1</strong>', output)
        self.assertIn('href="author-inventory.json"', output)
        self.assertNotIn('href="pages/t03J04.html"', output)
