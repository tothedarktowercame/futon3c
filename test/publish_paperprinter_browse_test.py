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

    def test_preview_repairs_stacked_scripts_missing_base_and_prose_operator(self):
        raw = (r"\(\leanref{{i}^{\prime}^{[v_0]}}{Nat.iterate} "
               r"+ \operatorname{id}^{n}'(r) + x'_{5}_{x} "
               r"+ \leanref{\iota_{W}}{Subtype.val}_{q} + \leanref{\log^{*}}{logStar}'(x) "
               r"+ \sum_{n \geq 0} _n(p,\ldots,p)\), "
               r"\leanref{the definition of \operatorname{cycle\ sum}}{cycle_sum}. "
               r"\(x_{i}^{2} + \sum_{n \geq 0} p_n + \leanref{f(x_{i})}{foo}_{q}\)")
        expected = (r"\(\leanref{\left({i}^{\prime}\right)^{[v_0]}}{Nat.iterate} "
                    r"+ \left(\operatorname{id}^{n}\right)'(r) + \left(x'_{5}\right)_{x} "
                    r"+ \left(\leanref{\iota_{W}}{Subtype.val}\right)_{q} "
                    r"+ \left(\leanref{\log^{*}}{logStar}\right)'(x) "
                    r"+ \sum_{n \geq 0} \square_n(p,\ldots,p)\), "
                    r"\leanref{the definition of \(\operatorname{cycle\ sum}\)}{cycle_sum}. "
                    r"\(x_{i}^{2} + \sum_{n \geq 0} p_n + \leanref{f(x_{i})}{foo}_{q}\)")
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

    def test_fresh_records_convert_raw_tex_or_refuse(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'records.jsonl'
            proof = r'\(\leanref{K^{c}}{Compl.compl}^{c}\)'
            path.write_text('\n'.join(json.dumps({'declaration': f'd{i}', 'proof': proof}) for i in (1, 2)))
            headings = '<h2>Printer record 1</h2><h2>Printer record 2</h2>'
            errors = b'Error:unexpected:double-superscript Double superscript\n'

            def convert(_command, *, cwd, **kwargs):
                root = Path(cwd)
                self.assertIn(proof, (root / 'preview.tex').read_text())
                self.assertNotIn(r'\left(', (root / 'preview.tex').read_text())
                (root / 'preview.html').write_text(headings)
                return mock.Mock(returncode=0, stderr=errors)

            def fresh():
                return browse.machine('a00J05', path, 'https://example.org', 'converter', fresh_records=True)

            with mock.patch.object(browse.subprocess, 'run', side_effect=convert):
                with self.assertRaisesRegex(ValueError, 'fresh raw TeX requires zero converter errors'):
                    fresh()
                errors = b''
                headings = '<h2>Printer record 2</h2><h2>Printer record 1</h2>'
                with self.assertRaisesRegex(ValueError, 'all HTML headings in record order'):
                    fresh()
                headings = '<h2>Printer record 1</h2><h2>Printer record 2</h2>'
                _, witness = fresh()
                self.assertEqual('raw-producer', witness['tex_input'])
                self.assertEqual(0, witness['conversion_errors'])
                path.write_text(json.dumps({'declaration': 'd1', 'proof_error': 'not produced'}))
                with self.assertRaisesRegex(ValueError, 'every proof to be usable'):
                    fresh()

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

    def test_indexed_preview_uses_exact_lean_spans_and_refuses_wrong_inputs(self):
        page = 'a00J05'
        module = f'problems.{page}.lean.Main'
        lean = ('namespace A\n@[simp] lemma first : True := by\n  trivial\nend A\n'
                'namespace B\nlemma first : True := by\n  trivial\nend B\n').encode()
        decls = {'A.first': [1, 0, 2, 9, 1, 14, 1, 19], 'B.first': [5, 0, 7, 0, 5, 6, 5, 11]}
        index = {'version': 5, 'module': module, 'decls': decls}
        fragment = ('<article class="ltx_document">'
                    '<section class="ltx_subsection"><h2>Printer record 1</h2><p>Printer B</p></section>'
                    '<section class="ltx_subsection"><h2>Printer record 2</h2><p>Printer A</p></section>'
                    '</article>')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'records.jsonl'
            rows = [{'module': module, 'declaration': name, 'proof': 'Saved text'} for name in ('B.first', 'A.first')]

            def write_rows():
                path.write_text('\n'.join(map(json.dumps, rows)))

            def render():
                return browse.machine(page, path, 'https://example.org', 'converter', table_lean=lean,
                                      table_ilean=json.dumps(index).encode())

            write_rows()
            with mock.patch.object(browse, 'conversion', return_value=fragment):
                output, witness = render()
                self.assertLess(output.index('Printer A'), output.index('Printer B'))
                self.assertIn('#L2-L3', output)
                self.assertIn('#L6-L7', output)
                self.assertIn('@[simp] lemma first', output)
                self.assertIn('Original printer TeX', output)
                self.assertEqual(2, witness['declaration_table']['rows'])
                self.assertEqual(browse.sha(lean), witness['declaration_table']['lean_sha256'])
                rows[0]['declaration'] = 'C.first'
                write_rows()
                with self.assertRaisesRegex(ValueError, 'missing or invalid exact Lean declaration span'):
                    render()  # No fallback to a spelling match.
                rows[0]['declaration'] = 'B.first'
                rows[0]['proof_error'] = 'missing proof'
                write_rows()
                with self.assertRaisesRegex(ValueError, 'all usable Main records'):
                    render()
                with mock.patch.object(browse, 'conversion', return_value=(
                        '<article class="ltx_document"><section class="ltx_subsection">'
                        '<h2>Printer record 2</h2><p>Printer A</p></section></article>')):
                    archived, partial = browse.machine(
                        page, path, 'https://example.org', 'converter', table_lean=lean,
                        table_ilean=json.dumps(index).encode(), archived_lean_revision='a' * 40,
                        allow_missing_table_proofs=True)
                self.assertEqual(1, partial['usable'])
                self.assertEqual(2, partial['declaration_table']['rows'])
                self.assertEqual(1, partial['declaration_table']['missing_proof_rows'])
                self.assertEqual('a' * 40, partial['declaration_table']['archived_lean_revision'])
                self.assertIn('Archived Lean 6–7', archived)
                self.assertNotIn('https://example.org#L', archived)
                self.assertIn('No usable saved printer proof', archived)
                self.assertNotIn('Saved printer record 1', archived)
                del rows[0]['proof_error']
                write_rows()
                before = decls['B.first']
                decls['B.first'] = decls['A.first']
                with self.assertRaisesRegex(ValueError, 'line ranges overlap'):
                    render()
                decls['B.first'] = before

            def with_error(executable, tex, *, diagnostics, **kwargs):
                diagnostics.append(b'malformed:math')
                return fragment

            with mock.patch.object(browse, 'conversion', side_effect=with_error):
                with self.assertRaisesRegex(ValueError, 'requires zero converter errors'):
                    render()

    def test_source_range_explanations_stay_in_the_four_column_view(self):
        lean = b'def x := 1\n\ndef y := 2\n'
        fragment = ('<article class="ltx_document"><section class="ltx_subsection">'
                    '<h2>Printer record 1</h2><p>Machine x</p></section></article>')
        table = browse.declaration_preview([(1, 'x', 'x')], fragment, lean, 'https://example.org',
                                           ranges={'x': (0, 1)},
                                           source_notes=[(1, 1, 'Explanation of x <unsafe>'), (1, 3, 'Across declarations')])
        self.assertIn('Machine x</p></div></td><td><div', table)
        self.assertIn('Explanation of x &lt;unsafe&gt;', table)
        self.assertIn('No exact declaration pairing for this source range', table)
        self.assertIn('Across declarations', table)
        self.assertEqual(1, table.count('<th scope="col">Scholia</th>'))

    def test_indexed_bundle_changes_only_witnessed_reading_copies(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            supplier = root / 'supplier'; (supplier / 'browse').mkdir(parents=True)
            before = root / 'before'; before.mkdir()
            path = before / 'a00J05.html'; path.write_bytes(b'existing preview')
            draft = before / 'a00J06.html'; draft.write_bytes(b'authored draft')
            current = {'a00J05': {'kind': 'printer', 'source_sha256': 'a'*64, 'html_sha256': browse.sha(path.read_bytes())},
                       'a00J06': {'kind': 'draft', 'html_sha256': browse.sha(draft.read_bytes())}}
            data = (b'<table><tr><th>Lean</th><th>PaperPrinter</th>'
                    b'<th>Informal, following Lean</th><th>Scholia</th></tr></table>')
            (supplier / 'browse/a00J05.html').write_bytes(data)
            meta = current['a00J05'] | {'html_sha256': browse.sha(data), 'mode': 'mathml', 'conversion_errors': 0,
                                       'prior_html_sha256': current['a00J05']['html_sha256'],
                                       'declaration_table': {'rows': 1, 'lean_sha256': 'b'*64, 'ilean_sha256': 'c'*64}}
            raw = {'format': 'paperprinter-indexed-browse-v1', 'source_release': 'r', 'manifest_sha256': 'm',
                   'author_inventory_sha256': 'i', 'lean_revision': 'l', 'browse': {'a00J05': meta}}
            def apply():
                payload = json.dumps(raw).encode(); (supplier/'receipt.json').write_bytes(payload)
                return browse.apply_indexed_bundle(before, current, supplier, browse.sha(payload),
                                                   release='r', manifest='m', inventory='i', lean_revision='l')
            meta['source_sha256'] = 'd'*64
            with self.assertRaisesRegex(ValueError, 'changed records without'):
                apply()
            self.assertEqual(b'existing preview', path.read_bytes())
            meta['source_sha256'] = 'a'*64
            self.assertEqual(1, apply()['views'])
            self.assertEqual(data, path.read_bytes())
            self.assertEqual(b'authored draft', draft.read_bytes())

    def test_reading_copy_does_not_change_index_proof_claim(self):
        rows = [{'page': 'a00J05', 'ordinal': 1, 'evidence': 'pending', 'workflow': '-',
                 'html': None, 'note': '', 'lean_browse': True, 'browse': {'kind': 'draft'}}]
        text = publisher.render_index(rows, 'fixture', publisher.Counter(pending=1))
        self.assertEqual({'a00J05': ('pending', '-')}, publisher.parse_index_claims(text)[1])
        self.assertIn('href="browse/a00J05.html">a00J05', text)
        self.assertIn(publisher.lean_browse_url('a00J05'), text)
        self.assertNotIn('href="pages/a00J05.html"', text)
