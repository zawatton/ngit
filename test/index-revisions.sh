#!/bin/sh
# Compare git and ngit on index revisions, :PATH, :N:PATH and :./PATH, and
# on the diagnostics for a bad :PATH or TREE:PATH (object-name.c's
# get_oid_with_context_1, diagnose_invalid_index_path and
# diagnose_invalid_oid_path), through the commands that take an object.
# Output, error output and exit status must agree.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/index-revisions.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:3]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', HOME=top, GIT_PAGER='cat',
           GIT_AUTHOR_NAME='A U', GIT_AUTHOR_EMAIL='a@e', GIT_COMMITTER_NAME='C M', GIT_COMMITTER_EMAIL='c@e',
           GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')
r = top + '/r'; os.makedirs(r + '/sub/deep')
def git(*a, ok=True, cwd=r):
    p = subprocess.run(['git', *a], cwd=cwd, env=env, capture_output=True); assert not ok or p.returncode == 0, (a, p.stderr)
def w(f, s): open(f'{r}/{f}', 'w').write(s)
git('init', '-q', '-b', 'main')
for f in ('f1', 'conf', 'gone', 'sub/g', 'sub/deep/d', 'é', 'x:y', '0:z', 'exe', 'same', 'sub/same', 'intree'): w(f, f'base {f}\n')
os.chmod(r + '/exe', 0o755); os.symlink('f1', r + '/link')
git('add', '-A'); git('commit', '-q', '-m', 'base'); git('checkout', '-q', '-b', 'side')
w('conf', 'side\n'); git('commit', '-qam', 'side'); git('checkout', '-q', 'main')
w('conf', 'main\n'); git('commit', '-qam', 'main'); git('merge', '-q', 'side', ok=False)
w('f1', 'staged\n'); w('new', 'new\n'); git('add', 'f1', 'new'); w('f1', 'work tree\n')
git('rm', '-q', '--cached', 'intree'); os.remove(r + '/gone'); w('untracked', 'u\n'); w('sub/untracked', 'su\n')
git('clone', '-q', '--bare', r, top + '/bare.git', cwd=top)
revs = [':f1', ':0:f1', ':1:f1', ':3:f1', ':4:f1', ':conf', ':0:conf', ':1:conf', ':2:conf', ':3:conf', ':gone', ':new', ':intree',
        ':untracked', ':nofile', ':0:nofile', ':2:nofile', ':sub', ':sub/', ':sub/g', ':g', ':0:g', ':./g', ':./f1', ':../f1', ':0:./f1', ':2:../conf',
        ':../../x', ':./nofile', ':./untracked', ':same', ':é', ':x:y', ':0:z', ':0:0:z', ':exe', ':link', ':', '::', ':0:', ':0', ':/f1/x', ':./', ':.',
        ':f1/x', ':sub//g', ':f1^{blob}', ':f1^{commit}', ':f1~1', '^:f1', ':f1..main', 'main..:f1',
        'HEAD:f1', 'HEAD:new', 'HEAD:nofile', 'HEAD:untracked', 'HEAD:g', 'HEAD:./g', 'HEAD:./nofile', 'HEAD:../f1', 'HEAD:../../x', 'HEAD:f1/x',
        'HEAD:', 'HEAD:sub', 'HEAD:sub/', 'nobranch:f1', 'nobranch:', 'HEAD~9:f1', 'HEAD^{tree}:f1', 'HEAD:é/x', 'nobranch']
cmds = [['rev-parse'], ['rev-parse', '--verify'], ['rev-parse', '-q', '--verify'], ['cat-file', '-t'], ['cat-file', '-p'], ['cat-file', '-e'],
        ['cat-file', '-s'], ['cat-file', 'blob'], ['show'], ['log', '-1', '--format=%s'], ['rev-list', '-1']]
cases = [(c + [v], d, b'') for c in cmds for v in revs for d in ('r', 'r/sub')]
some = [':f1', ':2:conf', ':nofile', ':./g', 'HEAD:f1', 'HEAD:nofile', 'nobranch:f1', ':new', ':f1~1']
cases += [(c + [v], d, b'') for v in some for d in ('bare.git', 'r/.git') for c in (['rev-parse'], ['cat-file', '-p'], ['show'])]
cases += [(['cat-file', b], d, '\n'.join(revs).encode() + b'\n') for b in ('--batch', '--batch-check') for d in ('r', 'r/sub')]
cases += [(a, 'r', b'') for a in (
    ['diff', ':f1', 'HEAD:f1'], ['diff', 'HEAD:f1', ':f1'], ['diff', ':1:conf', ':2:conf'], ['diff', ':2:conf', ':3:conf'], ['diff', ':new', ':exe'],
    ['diff', ':f1', 'f1'], ['diff', ':f1'], ['diff', ':nofile'], ['diff', ':conf', 'HEAD:f1'], ['diff', '--raw', ':f1', ':exe'],
    ['show', ':f1', ':new'], ['show', ':f1', '--'], ['show', ':nofile', '--'], ['show', 'HEAD:nofile', '--'], ['log', ':nofile', '--'],
    ['show', ':f1', ':nofile'], ['show', '--format=%s', '-s', 'HEAD', ':f1'], ['ls-tree', ':sub'], ['ls-tree', ':f1'], ['ls-tree', 'HEAD:sub'],
    ['ls-tree', 'HEAD:nofile'], ['grep', 'staged', ':f1'], ['grep', 'x', ':nofile'], ['grep', 'base', 'HEAD:sub'], ['cat-file', '--textconv', ':f1'],
    ['cat-file', '--textconv', ':nofile'], ['cat-file', '--textconv', 'HEAD:nofile'], ['cat-file', '--textconv', 'nobranch:f1'],
    ['cat-file', '--filters', ':f1'], ['rev-parse', ':f1', ':new', ':1:conf'], ['rev-parse', '--short', ':f1'], ['merge-base', ':f1', 'HEAD'],
    ['rev-parse', ':f1', 'nofile'], ['rev-parse', ':nofile', '--'], ['rev-parse', ':f1:x'])]
# A file named like the revision: both readings.
w(':f1', 'named\n'); cases += [([c, *o, ':f1', *t], 'r', b'') for c, o in (('show', []), ('log', ['-1', '--format=%s']), ('rev-parse', [])) for t in ([], ['--'])]
# Use an unambiguous file and a tag so describe reaches revision lookup.
diag = top + '/diagnostics'; os.mkdir(diag)
git('init', '-q', '-b', 'main', cwd=diag)
with open(diag + '/f1', 'w') as f: f.write('base f1\n')
git('add', 'f1', cwd=diag); git('commit', '-qm', 'base', cwd=diag)
git('tag', '-am', 'tag', 'ann', cwd=diag); git('branch', 'side', cwd=diag)
with open(diag + '/f1', 'w') as f: f.write('base staged f1\n')
git('add', 'f1', cwd=diag)
for v in ('nope', 'nope~1', 'HEAD:nofile', ':nofile', 'HEAD:f1', ':f1'):
    cases += [(a, 'diagnostics', b'') for a in (
        ['describe', v], ['describe', '--tags', v], ['name-rev', v],
        ['blame', v, '--', 'f1'], ['blame', v, 'f1'],
        ['stash', 'show', v], ['stash', 'apply', v], ['stash', 'drop', v], ['stash', 'store', '-m', 'm', v],
        ['branch', '--contains', v], ['branch', '--merged', v], ['branch', 'fresh', v], ['branch', '-f', 'side', v],
        ['restore', '--source', v, 'f1'], ['restore', '-s', v, '--staged', 'f1'],
        ['grep', '-n', 'base', v])]
def run(case, prog):
    p = subprocess.run([prog, *case[0]], cwd=f'{top}/{case[1]}', env=env, input=case[2], capture_output=True, timeout=120)
    return p.returncode, p.stdout, p.stderr
passed = failed = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as ex:
    for (a, where, i), want, got in zip(cases, ex.map(lambda x: run(x, 'git'), cases), ex.map(lambda x: run(x, ngit), cases)):
        # Git can describe a blob as a name and path. ngit diagnoses this gap.
        if where == 'diagnostics' and a[0] == 'describe' and a[-1] in ('HEAD:f1', ':f1'):
            want = (128, b'', b'fatal: describing blobs is not supported\n')
        if want == got: passed += 1
        else:
            failed += 1; print(f'FAIL {a} in {where}\n  git  {want}\n  ngit {got}'.replace(top, 'TOP'))
print(f'index-revisions: {passed} passed, {failed} failed')
sys.exit(1 if failed else 0)
P
