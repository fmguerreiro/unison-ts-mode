"""Compare two trusted mode commits and their pinned grammars in batch Emacs.

From the repo root: python3 scripts/corpus/compare-corpus.py main HEAD /tmp/new-report
Requires Python 3.10+, git, curl, tar, cc and Emacs with tree-sitter.
The report includes the inputs, changed cases and paired mode snapshots.
A pin change adds parse-only snapshots for both grammars. Ranges are 1-based
and end-exclusive. Only exceptions and newly broken parses fail the run.
"""

import argparse
import json
import re
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack
from pathlib import Path


# This snapshot includes the upstream record syntax examples in new-records.md.
# Pin it so reruns use the same Unison examples.
UNISON = 'e9b058fc14c54e514c0aaee68691ab5176fbb5ff'


def download(repo, revision, out):
    archive = out / f'{revision}.tar.gz'
    subprocess.run(['curl', '-fsSL', f'https://codeload.github.com/{repo}/tar.gz/{revision}',
                    '-o', archive], check=True)
    subprocess.run(['tar', '-xzf', archive, '-C', out], check=True)
    return out / f'{repo.split("/")[1]}-{revision}'


def prepare(ref, out):
    commit = subprocess.check_output(['git', 'rev-parse', '--verify', f'{ref}^{{commit}}'],
                                     text=True).strip()
    mode = out / commit
    if not mode.exists():
        mode.mkdir()
        archive = subprocess.check_output(['git', 'archive', commit, '*.el'])
        subprocess.run(['tar', '-xf', '-', '-C', mode], input=archive, check=True)
    install = (mode / 'unison-ts-install.el').read_text()
    pin = re.search(r'\(defcustom unison-ts-grammar-revision "([0-9a-f]{40})"', install)
    if not pin:
        raise ValueError(f'{commit} has no pinned grammar SHA')
    grammar = out / f'tree-sitter-unison-{pin[1]}'
    if not grammar.exists():
        download('kylegoetz/tree-sitter-unison', pin[1], out)
        ext = 'dylib' if sys.platform == 'darwin' else 'so'
        subprocess.run(['cc', '-shared', '-fPIC', '-I', 'src', 'src/parser.c', 'src/scanner.c',
                        '-o', f'libtree-sitter-unison.{ext}'], cwd=grammar, check=True)
    print(f'{ref}: {commit}, grammar {pin[1]}', flush=True)
    return mode, grammar


def fixtures(grammar, compiler, extra):
    for path in sorted((grammar / 'test/corpus').glob('*.txt')):
        sections = re.split(r'^={3,}$', path.read_text(), flags=re.M)
        if len(sections) % 2 == 0:
            raise ValueError(f'Unpaired corpus header in {path}')
        for i in range(1, len(sections), 2):
            # A fold can itself start with --- so use the last separator.
            source, _ = re.split(r'^-{3,}$(?!.*^-{3,}$)', sections[i+1], flags=re.M | re.S)
            yield f'{path.name}:{i//2+1}:{sections[i].strip()}', source.removeprefix('\n')
    for path in sorted(compiler.rglob('*.u')):
        yield str(path.relative_to(compiler)), path.read_text()
    fences = re.compile(r'^(`{3,})[ \t]*unison\b[^\n]*\n(.*?)^\1[ \t]*$', re.M | re.S)
    for path in sorted(compiler.rglob('*.md')):
        if 'transcript' not in str(path.relative_to(compiler)):
            continue
        for n, block in enumerate(fences.finditer(path.read_text()), 1):
            yield f'{path.relative_to(compiler)}:{n}', block[2]
    if extra:
        for path in sorted(extra.rglob('*.u')):
            yield f'extra/{path.relative_to(extra)}', path.read_text()


def snapshots(out, runs):
    runner = Path(__file__).with_name('corpus.el')
    cases = out / 'cases.jsonl'

    def capture(name):
        mode, grammar = runs[name]
        command = ['emacs', '-Q', '--batch']
        if mode is not None:
            command.extend(['-L', mode])
        command.extend(['-l', runner, grammar, cases])
        if mode is None:
            command.append('--parse-only')
        with (out / f'{name}.jsonl').open('w') as stream:
            subprocess.run(command, stdout=stream, check=True)

    with ThreadPoolExecutor(max_workers=len(runs)) as pool:
        jobs = [pool.submit(capture, name) for name in runs]
        for job in jobs:
            job.result()


def compare(out, names):
    pairs = [('base', 'head')]
    if 'grammar-base' in names:
        pairs.append(('grammar-base', 'grammar-head'))
    totals = {'base': 0.0, 'head': 0.0}
    broken = {name: 0 for name in names}
    failed = changed = regressions = 0
    with ExitStack() as stack:
        report = stack.enter_context((out / 'changes.jsonl').open('w'))
        cases = stack.enter_context((out / 'cases.jsonl').open())
        streams = [stack.enter_context((out / f'{name}.jsonl').open()) for name in names]
        for case, *rows in zip(cases, *streams, strict=True):
            data = json.loads(case)
            runs = dict(zip(names, map(json.loads, rows)))
            exceptions = 0
            for name, run in runs.items():
                if run['id'] != data['id']:
                    raise ValueError(f'Out of order snapshot: {run["id"]}')
                if name in totals:
                    totals[name] += run.pop('seconds', 0)
                broken[name] += bool(run.get('errors'))
                exceptions += 'exception' in run
            failed += exceptions
            if exceptions or any(runs[a] != runs[b] for a, b in pairs):
                changed += 1
                regressions += any(runs[a].get('errors') == [] and bool(runs[b].get('errors'))
                                   for a, b in pairs)
                print(json.dumps({**data, **runs}), file=report)
    for name in names:
        timing = f', {totals[name]:.3f}s fontifying' if name in totals else ''
        print(f'{name}: {broken[name]} inputs with parse errors{timing}')
    print(f'{changed} changed cases, {regressions} newly broken parses, {failed} exceptions')
    return bool(regressions or failed)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('base')
    parser.add_argument('head')
    parser.add_argument('out', type=Path, help='new output directory')
    parser.add_argument('--extra', type=Path, help='additional directory of .u files')
    parser.add_argument('--match', default='', help='limit cases to IDs matching this regex')
    args = parser.parse_args()
    if args.extra and not args.extra.is_dir():
        parser.error(f'Not a directory: {args.extra}')
    out = args.out.resolve()
    if args.extra and any(args.extra.samefile(parent) for parent in out.parents):
        parser.error('Choose an output directory outside --extra')
    out.mkdir()
    base, old = prepare(args.base, out)
    head, new = prepare(args.head, out)
    compiler = download('unisonweb/unison', UNISON, out)
    cases = out / 'cases.jsonl'
    selected = re.compile(args.match)
    count = 0
    with cases.open('w') as stream:
        for key, source in fixtures(new, compiler, args.extra):
            if selected.search(key):
                print(json.dumps({'id': key, 'source': source}), file=stream)
                count += 1
    if not count:
        parser.error('No cases selected')
    print(f'{count} cases, Unison {UNISON}', flush=True)
    runs = {'base': (base, old), 'head': (head, new)}
    if old != new:
        runs['grammar-base'] = (None, old)
        runs['grammar-head'] = (None, new)
    snapshots(out, runs)
    return compare(out, runs)


if __name__ == '__main__':
    sys.exit(main())
