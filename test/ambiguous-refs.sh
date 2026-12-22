#!/bin/sh
# Compare ambiguous revisions and UTF-8 ref output against Git.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${NGIT:-$root/bin/ngit} exec python3 - <<'PY'
import concurrent.futures
import os
import pathlib
import shutil
import subprocess
import sys
import tempfile

env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
env.update(LC_ALL='C.UTF-8', GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1',
           GIT_PAGER='cat', GIT_EDITOR='true', GIT_OPTIONAL_LOCKS='0')
for who in ('AUTHOR', 'COMMITTER'):
    env.update({f'GIT_{who}_NAME': 'Bé', f'GIT_{who}_EMAIL': 'b@e',
                f'GIT_{who}_DATE': '1700000000 +0000'})

def run(repo, program, args):
    p = subprocess.run([program, *args], cwd=repo, env=env, capture_output=True,
                       stdin=subprocess.DEVNULL, timeout=90)
    return p.returncode, *(part.replace(os.fsencode(repo), b"REPO") for part in (p.stdout, p.stderr))

def git(repo, *args):
    result = run(repo, 'git', args)
    if result[0]:
        raise RuntimeError((args, result))
    return result[1]

ambiguous = [
    ['rev-parse', 'dup'], ['rev-parse', 'dup~1'], ['rev-parse', 'dup^{commit}'],
    ['rev-parse', 'dup:f'], ['rev-parse', '--verify', 'dup'],
    ['rev-parse', '--verify', '-q', 'dup'], ['rev-parse', '--short', 'dup'],
    ['rev-parse', '--symbolic', 'dup'], ['rev-parse', '--symbolic-full-name', 'dup'],
    ['rev-parse', '--abbrev-ref', 'dup'], ['rev-parse', '--abbrev-ref=strict', 'dup'],
    ['rev-parse', '--abbrev-ref=loose', 'dup'], ['rev-parse', '@'], ['rev-parse', 'HEAD'],
    ['rev-parse', '--abbrev-ref', 'HEAD'], ['rev-parse', '--abbrev-ref', '@'],
    ['rev-parse', 'o/dup'], ['rev-parse', '--abbrev-ref', 'o/dup'],
    ['rev-list', '-1', 'dup'], ['log', '-1', 'dup'], ['log', '-1', 'dup~1'],
    ['show', '-s', 'dup'], ['show', '-s', 'HEAD'], ['show', '-s', 'o/dup'],
    ['log', '-1', '--source', '--all'], ['cat-file', '-t', 'dup'],
    ['reflog', 'dup'], ['reflog', 'o/dup'], ['reflog', 'dup@{0}'],
    ['log', '-g', 'dup'], ['describe', '--all', 'dup'], ['name-rev', 'dup'],
    ['branch', 'new', 'dup'], ['branch', 'new', 'o/dup'],
    ['checkout', '-b', 'new', 'dup'], ['switch', '-c', 'new', 'dup'],
    ['checkout', 'dup'], ['switch', 'dup'], ['checkout', '-'],
    ['for-each-ref', '--contains=dup', '--format=%(refname:short)'],
    ['branch', '--points-at=dup'], ['tag', '--merged=dup'],
]
unicode = [
    ['log', '-1', '--decorate'], ['log', '-1', '--decorate=full'],
    ['log', '-1', '--format=%h %an %s %d'], ['log', '-1', '--format=%an %s %D'],
    ['log', '-g', '-1', '--decorate'], ['reflog', '--decorate', '-1'],
    ['reflog', '--branches', '--decorate', '-3'], ['show', '-s', '--decorate'],
    ['show', '-s', '--format=%an %s %D'], ['log', '-1', '--source', '日本'],
    ['log', '-1', '--format=%S %an %s', '日本'],
    ['log', '-1', '--decorate-refs=refs/heads/日本', '--oneline'],
    ['log', '-1', '--decorate', '--decorate-refs=refs/heads/日本'],
    ['log', '-1', '--decorate', '--decorate-refs-exclude=refs/tags/名前'],
    ['branch', '--list', '日本'], ['branch', '-avv'], ['branch', '--format=%(refname:short) %(upstream) %(subject)'],
    ['status', '--short', '--branch'], ['status'], ['name-rev', 'HEAD'],
    ['describe', '--all', '日本'], ['worktree', 'list'], ['worktree', 'list', '--porcelain'],
    ['for-each-ref', '--format=長い %(refname:short) %(authorname) %(subject)'],
    ['tag', '-l'], ['tag', '-n1'],
]

def snapshot(repo):
    gitdir = repo / '.git'
    files = [gitdir / 'HEAD', *sorted((gitdir / 'logs').rglob('*'))]
    return (git(repo, 'for-each-ref', '--format=%(refname) %(objectname) %(symref)'),
            git(repo, 'ls-files', '-s'),
            [(str(p.relative_to(repo)), p.read_bytes()) for p in files if p.is_file()],
            [(p.name, p.read_bytes()) for p in sorted(repo.iterdir()) if p.is_file()])

with tempfile.TemporaryDirectory(prefix='ambiguous-refs-') as tmp:
    root = pathlib.Path(tmp)
    seed = root / 'seed'
    seed.mkdir()
    git(seed, 'init', '-qb', 'main')
    for n in range(4):
        (seed / 'f').write_text(f'変更 {n}\n', encoding='utf-8')
        git(seed, 'add', 'f')
        git(seed, 'commit', '-qm', f'件名 café {n}')
    git(seed, 'branch', 'dup', 'HEAD~1')
    git(seed, 'tag', '-am', 'tag', 'dup', 'HEAD~2')
    git(seed, 'update-ref', 'refs/remotes/o/dup', 'HEAD~1')
    git(seed, 'tag', 'o/dup', 'HEAD~2')
    git(seed, 'branch', 'o/dup', 'HEAD~3')
    git(seed, 'update-ref', 'refs/remotes/o/日本', 'HEAD~1')
    git(seed, 'config', 'remote.o.fetch', '+refs/heads/*:refs/remotes/o/*')
    git(seed, 'checkout', '-qb', '日本')
    git(seed, 'tag', 'HEAD', 'HEAD~1')
    git(seed, 'branch', '--set-upstream-to=o/日本')
    git(seed, 'tag', '名前', 'HEAD')
    oid = git(seed, 'rev-parse', 'refs/heads/日本').decode().strip()
    git(seed, 'tag', oid, 'HEAD~1')
    ambiguous += [['rev-parse', oid], ['rev-parse', '-q', '--verify', oid], ['show', '-s', oid],
                  ['-c', 'advice.objectNameWarning=false', 'rev-parse', oid]]
    # @{-N} after a detached HEAD, a branch named like an object, and an ambiguous one.
    hop = root / 'hop'
    hop.mkdir()
    git(hop, 'init', '-qb', 'main')
    for n in range(3):
        git(hop, 'commit', '-q', '--allow-empty', '-m', f'c{n}')
    short = git(hop, 'rev-parse', '--short', 'HEAD~1').decode().strip()
    git(hop, 'branch', 'twin', 'HEAD~1')
    git(hop, 'tag', 'twin', 'HEAD~2')
    git(hop, 'branch', short, 'HEAD~2')
    for name in ('twin', short):
        git(hop, 'checkout', '-q', name, '--')
        git(hop, 'checkout', '-q', 'main')
    git(hop, 'checkout', '-q', '--detach', 'HEAD~1')
    git(hop, 'checkout', '-q', 'main')
    prior = [[*command, name] for name in ('@{-1}', '@{-2}', '@{-3}')
             for command in (['rev-parse'], ['rev-parse', '--abbrev-ref'], ['log', '-1', '--oneline'],
                             ['checkout'], ['switch'], ['branch', 'new'], ['merge', '--no-edit'])]
    prior += [['rev-parse', '@{-1}~1'], ['rev-parse', short], ['checkout', '-']]
    cases = [(args, setting, seed) for setting in ('true', 'false') for args in ambiguous]
    cases += [(args, 'false', seed) for args in unicode]
    cases += [(args, setting, hop) for setting in ('true', 'false') for args in prior]

    def compare(job):
        index, (args, setting, source) = job
        results = []
        for side, prog in enumerate(('git', os.environ['NGIT'])):
            repo = root / f'{index}-{side}'
            shutil.copytree(source, repo)
            results.append((run(repo, prog, ['-c', f'core.warnAmbiguousRefs={setting}', *args]),
                            snapshot(repo)))
            shutil.rmtree(repo)
        return args, setting, results

    failed = 0
    with concurrent.futures.ThreadPoolExecutor(int(os.getenv('NGIT_JOBS', '4'))) as pool:
        for args, setting, (want, have) in pool.map(compare, enumerate(cases)):
            if want != have:
                failed += 1
                print('FAIL', setting, args)
                print('  git ', want[0], '\n  ngit', have[0])
                if want[1] != have[1]:
                    for label, expected, actual in zip(('refs', 'index', 'reflogs', 'files'),
                                                       want[1], have[1]):
                        if expected != actual:
                            print(f'  {label} differ', expected, actual)
    print(f'ambiguous-refs: {len(cases) - failed} passed, {failed} failed')
    sys.exit(bool(failed))
PY
