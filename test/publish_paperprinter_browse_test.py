import hashlib
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'scripts'))
try:
    import paperprinter_browse as browse
    import publish_paperprinter_aligned as publisher
finally:
    sys.path.pop(0)


class BrowseTest(unittest.TestCase):
    def test_preview_fixes_tex_at_markup_boundary(self):
        raw = (r'\grammargap{R2.1.1}{theorem argument Set.compl_inter has no reading} '
               r'\(\leanref{\leanref{K^{c}}{Compl.compl}^{c}}{Compl.compl}\) '
               r'\(a_i+\leanref{K}{example_key}^{c}\) '
               r'\grammargap{G1}{an escaped x\_y and \(a_i\)}')
        expected = (r'\grammargap{R2.1.1}{theorem argument Set.compl\_inter has no reading} '
                    r'\(\leanref{\left(\leanref{K^{c}}{Compl.compl}\right)^{c}}{Compl.compl}\) '
                    r'\(a_i+\leanref{K}{example_key}^{c}\) '
                    r'\grammargap{G1}{an escaped x\_y and \(a_i\)}')
        self.assertEqual(expected, browse.render_tex(raw))
        self.assertEqual(expected, browse.render_tex(expected))

    def test_reading_copy_uses_proof_page_typography(self):
        page = browse.doc('m03J04', 'Authored draft · unreviewed', 'Not independently cleared.',
                          '<table class="al"><tr><td>Retained proof</td></tr></table>', 'https://example.org')
        self.assertIn('body{font:15px/1.45 Georgia,serif', page)
        self.assertIn('background:#f5f7fa', page)
        self.assertIn('background:#dceefb', page)
        self.assertIn('Not independently cleared.', page)
        self.assertNotIn('background:#fff4d6', page)

    def test_inert_copy_keeps_math_and_local_links_but_drops_active_content(self):
        raw = ('<head><style>hide</style></head><body><table class="al">'
               '<tr><td colspan="2" onmouseover="ignored"><math><mi>x</mi>'
               '<semantics><mtext>y</mtext><annotation-xml><svg><script>never</script>'
               '</svg></annotation-xml></semantics></math><a href="#x">inside</a>'
               '<a href="javascript:ignored">label</a><img src="https://example.org">'
               '<iframe src="https://example.org">not a view</iframe></td></tr></table></body>')
        content = browse.inert(raw)
        for token in ('<table class="al">', 'colspan="2"', '<mi>x</mi>', '<mtext>y</mtext>', 'href="#x"'):
            self.assertIn(token, content)
        for token in ('hide', 'ignored', 'never', 'example.org', '<svg', '<iframe', 'not a view'):
            self.assertNotIn(token, content)

    def test_retained_html_requires_exact_git_pointer_and_hash(self):
        page = 'a00J05'
        raw = b'<html><h1>Draft</h1><p>An aligned argument</p></html>'
        packet = {'commit': 'a' * 40, 'html_path': f'{browse.ROOT}/html/{page}.html',
                  'html_sha256': hashlib.sha256(raw).hexdigest()}
        blob = mock.Mock()
        blob.get.return_value = raw
        text, receipt = browse.retained(blob, page, packet, 'https://example.org', True)
        self.assertIn('Authored draft', text)
        self.assertIn('later review or blocker note exists', text)
        self.assertEqual(packet['html_sha256'], receipt['source_sha256'])
        blob.get.return_value = raw + b'modified'
        with self.assertRaisesRegex(ValueError, 'differs from inventory'):
            browse.retained(blob, page, packet, 'https://example.org')

    def test_printer_falls_back_to_escaped_tex_if_a_record_is_dropped(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'example-run' / 'rows' / 'a00J05.records.jsonl'
            path.parent.mkdir(parents=True)
            path.write_text('\n'.join(json.dumps(row) for row in [
                {'declaration': 'test1', 'proof': 'canonical'},
                {'declaration': 'test2', 'proof': '<script>text</script>'},
                {'declaration': 'test3', 'proof': 'bad result', 'walk_exhausted': True}]))
            with mock.patch.object(browse, 'conversion', return_value='<h2>Printer record 1</h2>'):
                text, witness = browse.machine('a00J05', path, 'https://example.org', 'converter')
            self.assertEqual(('tex', 2, 3), (witness['mode'], witness['usable'], witness['records']))
            self.assertIn('&lt;script&gt;text&lt;/script&gt;', text)
            self.assertIn('Not rendered: <code>test3</code>', text)
            self.assertNotIn('<script>', text)

    def test_recovered_preview_splits_conversion_without_losing_records(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'records.jsonl'
            path.write_text('\n'.join(json.dumps({'declaration': f'd{i}', 'proof': 'text'}) for i in range(1, 6)))

            def bounded(executable, tex, **kwargs):
                import re
                numbers = re.findall(r'Printer record (\d+)', tex)
                if len(numbers) > 2:
                    return None
                return ''.join(f'<h2>Printer record {i}</h2>' for i in numbers)

            with mock.patch.object(browse, 'conversion', side_effect=bounded):
                text, witness = browse.machine('t00A04', path, 'https://example.org', 'converter',
                                               recovery={'note': 'saved', 'preview_batch_records': 2})
            self.assertEqual('mathml', witness['mode'])
            self.assertEqual([2, 2, 1], witness['conversion_batches'])
            self.assertEqual(5, text.count('<h2>Printer record '))
            self.assertIn('Original printer TeX', text)

    def test_declaration_preview_joins_by_name_and_orders_by_lean(self):
        lean = b'lemma first : True := by\n  trivial\n\nlemma second : True := by\n  trivial\n'
        records = [(1, 'second', ''), (2, '_private.Main.0.first', '')]
        fragment = ('<article class="ltx_document">'
                    '<section class="ltx_subsection"><h2>Printer record 1</h2><p>Printer second</p></section>'
                    '<section class="ltx_subsection"><h2>Printer record 2</h2><p>Printer first</p></section>'
                    '</article>')
        output = browse.declaration_preview(records, fragment, lean, 'https://example.org')
        self.assertLess(output.index('Printer first'), output.index('Printer second'))
        self.assertIn('#L1-L2', output)
        self.assertIn('#L4-L5', output)
        self.assertEqual(4, output.count('Not yet authored'))
        self.assertIn('<th scope="col">Scholia</th>', output)
        with self.assertRaisesRegex(ValueError, 'unique Lean declaration'):
            browse.declaration_preview(records, fragment, lean.replace(b'lemma first', b'lemma wrong'), '')
        with self.assertRaisesRegex(ValueError, 'original printer headings'):
            browse.declaration_preview(records, fragment.replace('record 2', 'record 1'), lean, '')

    def test_reading_copy_does_not_change_index_proof_claim(self):
        rows = [{'page': 'a00J05', 'ordinal': 1, 'evidence': 'pending', 'workflow': '-',
                 'html': None, 'note': '', 'lean_browse': True, 'browse': {'kind': 'draft'}}]
        text = publisher.render_index(rows, 'fixture', publisher.Counter(pending=1))
        self.assertEqual({'a00J05': ('pending', '-')}, publisher.parse_index_claims(text)[1])
        self.assertIn('href="browse/a00J05.html">a00J05', text)
        self.assertIn(publisher.lean_browse_url('a00J05'), text)
        self.assertNotIn('href="pages/a00J05.html"', text)
