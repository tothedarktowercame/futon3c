#!/usr/bin/env python3
"""Run the Account(FUTON) admission checks and controls in built Hazel."""
import argparse
from copy import deepcopy
from itertools import groupby
import json
from pathlib import Path
import runpy
import subprocess
import tempfile
import sys

HERE = Path(__file__).resolve().parent
DOCS = HERE.parents[1]
RECORD_FIELDS = [
    'subject scope material judgments receipts residuals'.split(),
    'lens facet standing source statement'.split(),
    'id subject scope lens kind target source'.split(),
    'id lens facet kind close_with question'.split(),
]


def hazel(value, depth=None):
    child_depth = None if depth is None else depth + 1

    def join(left, items, right):
        if depth is None or not items:
            return left + ', '.join(items) + right
        indent = '  ' * child_depth
        return left + '\n' + indent + (',\n' + indent).join(items) + '\n' + '  ' * depth + right

    if isinstance(value, str):
        return json.dumps(value, ensure_ascii=False)
    if isinstance(value, list):
        return join('[', [hazel(v, child_depth) for v in value], ']')
    if isinstance(value, dict):
        for keys in RECORD_FIELDS:
            if value.keys() == set(keys):
                return join('(', [f'{k}={hazel(value[k], child_depth)}' for k in keys], ')')
    raise ValueError(f'not an account literal: {value!r}')


STANDING_PREFIX = {
    'source': 'The source records that ',
    'reported': 'The operator reports that ',
    'historical': 'The historical record shows that ',
    'proposed': 'The account proposes that ',
    'open': 'It remains open whether ',
}


def summary_segments(entry):
    """Emit authored clauses with standing-controlled wording and field addresses."""
    out = []

    def emit(text, field=None, value=None, source=None, lens=None, facet=None):
        out.append(dict(text=text, field=field, value=value, source=source, lens=lens, facet=facet))

    for (standing, source), group in groupby(entry['judgments'], key=lambda j: (j['standing'], j['source'])):
        judgments = list(group)
        joiner = 'whether ' if standing == 'open' else 'that '
        for i, judgment in enumerate(judgments):
            prefix = STANDING_PREFIX[standing] if i == 0 else (' and ' if i == len(judgments) - 1 else ', ') + joiner
            emit(prefix + judgment['statement'] + ('. ' if i == len(judgments) - 1 else ''),
                 'lens', judgment['lens'], source, judgment['lens'], judgment['facet'])
    pending = [r for r in entry['residuals'] if not r['close_with']]
    if pending:
        emit('The account leaves open ')
        for i, residual in enumerate(pending):
            if i:
                emit('; and ' if i == len(pending) - 1 else '; ')
            emit(residual['question'], 'id', residual['id'], lens=residual['lens'], facet=residual['facet'])
        emit('. ')
    for residual in entry['residuals']:
        if residual['close_with']:
            emit(f"A discharge is proposed for {residual['id']} using {residual['close_with']}. ",
                 'id', residual['id'], lens=residual['lens'], facet=residual['facet'])
    return out


def controls():
    base = dict(subject='fixture:one-run', scope='fixture:window-one', material=['AIF', 'BenefitHarm'],
                judgments=[dict(lens=k, facet=f, standing='open', source='synthetic control', statement=f'{k} has evidence')
                           for k, f in (('AIF', 'enactment'), ('BenefitHarm', 'holder effect'))],
                receipts=[dict(id='w1', subject='fixture:one-run', scope='fixture:window-one', lens='AIF', kind='enactment',
                               target='exposure', source='synthetic control')],
                residuals=[dict(id=k, lens='BenefitHarm', facet=f, kind=k, close_with='', question=f'whether {k} is recorded')
                           for k, f in (('exposure', 'exposure'), ('outcome', 'holder effect'))])
    opened = [[], ['exposure', 'outcome']]
    yield 'open-account', base, opened
    reordered = deepcopy(base)
    reordered['material'].reverse()
    reordered['judgments'].reverse()
    yield 'reordered-labels', reordered, opened
    closed = deepcopy(base)
    closed['residuals'][0]['close_with'] = 'w1'
    yield 'explicit-enactment-to-exposure', closed, [[], ['outcome']]
    wrong = deepcopy(base)
    wrong['receipts'][0]['target'] = 'outcome'
    wrong['residuals'][1]['close_with'] = 'w1'
    yield 'rejected-enactment-to-outcome', wrong, [['unsupported-discharge', 'outcome'], opened[1]]
    other = deepcopy(closed)
    other['receipts'][0]['subject'] = 'fixture:another-run'
    yield 'rejected-different-run', other, [['unsupported-discharge', 'exposure'], opened[1]]
    stale = deepcopy(closed)
    stale['receipts'][0]['scope'] = 'fixture:window-zero'
    yield 'rejected-other-window', stale, [['unsupported-discharge', 'exposure'], opened[1]]
    cross_facet = deepcopy(base)
    cross_facet['residuals'][0]['facet'] = 'enactment'
    yield 'wrong-lens-facet', cross_facet, [['invalid-residual-facet', 'exposure'], opened[1]]
    missing = deepcopy(base)
    missing['judgments'].pop()
    yield 'missing-material-judgment', missing, [['material-judgment-mismatch'], ['exposure', 'outcome']]


def run(args):
    entries = json.loads(args.account.read_text())
    subjects = [a['subject'] for a in entries]
    if not subjects or len(set(subjects)) != len(subjects):
        raise ValueError('expected non-empty account with unique subjects')
    summary_subject = args.emit_summary or args.emit_summary_json
    if summary_subject is not None:
        if summary_subject not in subjects:
            raise ValueError(f'unknown account subject {summary_subject!r}')
        focus = entries[subjects.index(summary_subject)]
        segments = summary_segments(focus)
        if args.emit_summary_json is not None:
            print(json.dumps(dict(subject=summary_subject, scope=focus['scope'], segments=segments), ensure_ascii=False))
        else:
            print(''.join(s['text'] for s in segments).strip())
        return
    checker = (HERE / 'check.hz').read_text()
    if args.emit_program is not None:
        if args.emit_program not in subjects:
            raise ValueError(f'unknown account subject {args.emit_program!r}')
        focus = entries[subjects.index(args.emit_program)]
        print(checker + '\nlet focus : Entry = ' + hazel(focus, 0) + ' in\ncheck(focus)')
        return
    for entry in entries:
        for ref in entry['judgments'] + entry['receipts']:
            path = (DOCS / ref['source'].split('#', 1)[0]).resolve()
            if not ref['source'] or not path.is_relative_to(DOCS.parents[1]) or not path.is_file():
                raise ValueError(f"{entry['subject']}: missing/non-repo source {ref['source']!r}")
    tests = list(controls())
    cases = entries + [entry for _, entry, _ in tests]
    program = checker + '\nmap(' + hazel(cases) + ', check)\n'
    root = args.hazel_root.resolve()
    replay = runpy.run_path(str(HERE.parents[3] / 'scripts' / 'hazel_room.py'))['run_hazel']
    with tempfile.TemporaryDirectory(prefix='hazel-account-') as tmp:
        room = Path(tmp)
        (room / 'room.hz').write_text(program)
        (room / 'ops.ndjson').write_text('{"op":"look"}\n{"op":"snapshot"}\n')
        events, _ = replay(room, root / 'hazel', 60)
    if [e.get('status') for e in events] != ['looked', 'snapshot']:
        raise ValueError(f'unexpected Hazel protocol: {events!r}')
    looked, snapshot = events
    if looked.get('open_holes') is not False or looked.get('open') != []:
        raise ValueError(f"Hazel account contains holes: {looked.get('open')!r}")
    if looked.get('value') != snapshot.get('value'):
        raise ValueError('look/snapshot disagreement')
    try:
        results = json.loads(looked['value'])
    except (ValueError, TypeError, KeyError) as exc:
        raise ValueError(f"Hazel did not produce a closed result: {str(looked.get('value'))[:500]!r}") from exc
    if len(results) != len(cases):
        raise ValueError('wrong number of Hazel results')
    for (name, _, expected), actual in zip(tests, results[len(entries):]):
        if actual != expected:
            raise ValueError(f'{name}: expected {expected}, got {actual}')
    errors = []
    for subject, (problems, residuals) in zip(subjects, results):
        if problems:
            errors.append(f'{subject}: {problems}')
        else:
            print(f"{subject}: admitted; open: {', '.join(residuals) or '(none)'}")
    if errors:
        raise ValueError('\n'.join(errors))
    print(f'PASS Hazel account admission: {len(entries)} entries, {len(tests)} controls; no deployment qualification claimed')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--hazel-root', type=Path, default=Path.home() / 'hazel')
    parser.add_argument('--account', type=Path, default=HERE / 'account.json')
    view = parser.add_mutually_exclusive_group()
    view.add_argument('--emit-program', metavar='SUBJECT',
                      help='print the shared checker applied to one ledger entry; do not evaluate')
    view.add_argument('--emit-summary', metavar='SUBJECT', help='render qualified ledger text, not a CI verdict')
    view.add_argument('--emit-summary-json', metavar='SUBJECT', help='render text with its ledger field addresses')
    try:
        run(parser.parse_args())
    except (OSError, ValueError, TypeError, KeyError, RuntimeError, subprocess.SubprocessError) as exc:
        print(f'FAIL Hazel account admission: {exc}', file=sys.stderr)
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
