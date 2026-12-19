#!/bin/sh
# Files and directories whose names look like the pattern: `[z].c' beside z.c,
# `zz[1]/' beside zz1/.  Every command must touch the files that Git touches.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/pathspec-literal.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, re, shutil, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C',
           GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')
def run(cwd, *a): return subprocess.run(a, cwd=cwd, env=env, capture_output=True, stdin=subprocess.DEVNULL)
files = ['[z].c', 'z.c', 'a.c', '[z].d', 'd/[z].c', 'd/z.c', '*.q', 'a.q', 'b.q', 'A.Q', 'zz[1]/x', 'zz1/x']
def put(d, text, names=files):
    for f in names: open(d + '/' + f, 'w').write(text)
base = top + '/base'
for d in ('d', 'zz[1]', 'zz1'): os.makedirs(base + '/' + d)
put(base, '1\n'); run(base, 'git', 'init', '-q', '-b', 'main')
run(base, 'git', 'config', 'user.name', 't'); run(base, 'git', 'config', 'user.email', 't@e')
run(base, 'git', 'add', '.'); run(base, 'git', 'commit', '-qm', '1')
put(base, '1\n2\n'); run(base, 'git', 'commit', '-qam', '2')
clash = top + '/clash'; shutil.copytree(base, clash)
run(clash, 'git', 'checkout', '-qb', 'side'); put(clash, 'side\n'); run(clash, 'git', 'commit', '-qam', 'side')
run(clash, 'git', 'checkout', '-q', 'main'); put(clash, 'main\n'); run(clash, 'git', 'commit', '-qam', 'main')
run(clash, 'git', 'merge', 'side')

def plain(w): put(w, 'work\n')
def staged(w): plain(w); run(w, 'git', 'add', '.')
def both(w): staged(w); put(w, 'later\n')
def fresh(w): put(w, 'new\n', ['[n].c', 'n.c', 'd/[n].c', 'd/n.c'])
def nothing(w): pass

write = ['commit -qm x --', 'commit -qm x -i --', 'commit --dry-run --', 'checkout HEAD --', 'checkout --', 'restore --',
         'restore --staged --', 'restore -s HEAD --', 'restore -s HEAD --staged --worktree --', 'reset -q --',
         'add --', 'add -u --', 'stash push -q --', 'stash push -q -k --', 'stash push -q --staged --']
read = ['diff --name-only --', 'diff --name-only HEAD --', 'ls-files --', 'grep -l w --', 'status --porcelain --']
trees = ['log --format=%s --name-only --', 'log --follow --format=%s --', 'rev-list --count HEAD --', 'diff HEAD~1 HEAD --',
         'diff --name-only HEAD~1 --', 'diff --cached --name-only HEAD~1 --', 'show --format=%s --stat HEAD --',
         'grep -l 1 HEAD --', 'format-patch --stdout -1 HEAD --', 'checkout HEAD~1 --', 'restore -s HEAD~1 --staged --']
wild = [['[z].c'], ['*.q'], ['d/[z].c', 'a.c'], [':(icase)[Z].C'], [':(icase)A.Q'], [':(glob)[z].c']]
cases = []
def grid(source, state, where, commands, specs):
    for c in commands:
        for s in specs: cases.append((source, state, where, c, s))
grid(base, plain, '', write + read, wild)
grid(base, staged, '', write, wild[:4])
grid(base, both, '', ['stash push -q --', 'commit -qm x --', 'checkout HEAD --', 'add --'], wild[:2] + [['zz*']])
grid(base, plain, 'd', write, [['[z].c'], ['../*.q']])
grid(base, plain, '', ['commit -qm x --', 'add --', 'add -u --', 'checkout --', 'restore --', 'stash push -q --'],
     [['.', ':![z].c'], ['[z].c', ':!z.c'], ['zz[1]'], ['zz[1]/x']])
grid(base, fresh, '', ['add --', 'add -N --', 'stash push -q -u --', 'clean -n --'], [['[n].c'], ['d/[n].c', 'n.c'], ['.', ':![n].c']])
grid(base, nothing, '', trees, [['[z].c'], ['zz[1]'], ['zz[1]/*'], ['zz[1]/[x]'], [':(icase)ZZ[1]/*'], [':(glob)zz[1]/**'],
                                [':(literal)zz[1]/*'], ['zz*/*'], ['zz[1]/*', 'd'], ['a.q'], ['none*']])
grid(clash, nothing, '', ['checkout --ours --', 'checkout --theirs --', 'checkout -m --', 'add --', 'restore --ours --'],
     [['[z].c'], ['*.q'], ['zz[1]/*']])

def tree(w):
    out = {}
    for d, ds, fs in os.walk(w):
        if '.git' in ds: ds.remove('.git')
        for f in fs: out[os.path.relpath(d + '/' + f, w)] = open(d + '/' + f, 'rb').read()
    return out
def result(i, tag, program, case):
    source, state, where, command, spec = case
    w = f'{top}/{i}{tag}'; shutil.copytree(source, w); state(w)
    r = run(w + '/' + where, program, *command.split(), *spec)
    facts = [r.returncode, r.stdout, r.stderr] + [run(w, 'git', *a.split()).stdout for a in
             ('ls-files -s', 'ls-tree -r HEAD', 'ls-tree -r stash@{0}', 'ls-tree -r stash@{0}^2')] + [tree(w)]
    shutil.rmtree(w)
    return facts
names = ['status', 'output', 'errors', 'index', 'HEAD', 'stash', 'stashed index', 'work tree']
def compare(job):
    i, case = job
    a, b = result(i, 'g', 'git', case), result(i, 'n', ngit, case)
    return [] if a == b else [(n, x, y) for n, x, y in zip(names, a, b) if x != y]
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, enumerate(cases)))
bad = 0
for case, diff in zip(cases, found):
    if diff:
        bad += 1; print('FAIL', case[1].__name__, case[2], case[3], case[4])
        for n, x, y in diff: print('   ', n, '\n      git ', str(x)[-300:], '\n      ngit', str(y)[-300:])
good = len(cases) - bad

# Left out on purpose.  With --staged or --source Git does not find the excluded
# z.c in the source, finds it unexcluded in the index, and deletes it there
# (with --worktree also the file).  ngit leaves excluded files alone.
for command in ('restore --staged --', 'restore -s HEAD --staged --worktree --'):
    lost = {}
    for tag, program in (('g', 'git'), ('n', ngit)):
        w = f'{top}/x{tag}{len(command)}'; shutil.copytree(base, w); plain(w)
        run(w, program, *command.split(), '.', ':![z].c')
        lost[tag] = b'\tz.c\n' not in run(w, 'git', 'ls-files', '-s').stdout
        if tag == 'n': lost['file'] = open(w + '/z.c').read() != 'work\n'
    if lost == {'g': True, 'n': False, 'file': False}: good += 1
    else: bad += 1; print('FAIL excluded file', command, lost)
print(f'pathspec-literal-names: {good} passed, {bad} failed'); sys.exit(bad != 0)
P
