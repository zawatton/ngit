#!/bin/sh
# Compare Git and ngit where a name is both a revision and a file, for the
# objects "git show" selects without a walk, and for format-patch's
# --line-prefix between mails.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/rev-names.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, shlex, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_COMMITTER_DATE='1700009999 +0900')
r = top + '/r'; os.makedirs(r + '/sub'); tick = 1700000000
def run(d, program, *a, **k): return subprocess.run([program, *a], cwd=d, env=dict(env, **k), capture_output=True, stdin=subprocess.DEVNULL)
def git(*a):
    global tick
    tick += 60; p = run(r, 'git', *a, GIT_AUTHOR_DATE=f'{tick} +0900', GIT_COMMITTER_DATE=f'{tick} +0900'); assert p.returncode == 0, (a, p.stderr)
def write(name, data): open(f'{r}/{name}', 'w').write(data)
def commit(m): git('add', '-A'); git('commit', '-qm', m)
git('init', '-q', '-b', 'main'); git('config', 'user.name', 'T'); git('config', 'user.email', 't@e')
write('f', '1\n'); commit('c1'); write('f', '2\n'); commit('c2'); git('tag', '-am', 'note', 'ann'); git('tag', 'light'); git('tag', '-am', 'outer', 'nested', 'ann')
git('checkout', '-qb', 'side'); write('g', 's\n'); commit('s1'); git('checkout', '-q', 'main'); write('f', '3\n'); commit('c3')
git('checkout', '-q', 'side'); git('merge', '-qm', 'mrg', 'main'); git('checkout', '-q', 'main'); write('h', 'h\n'); commit('c4')
git('update-ref', 'refs/remotes/o/main', 'side'); git('tag', 'blob', 'HEAD:f'); git('tag', 'root', 'HEAD~3')
run(r, 'git', 'clone', '-q', '--bare', '.', top + '/bare')
git('branch', 'topic', 'side'); git('branch', 'dir')
for n in ('side', 'topic', 'ann', 'main..side', 'both', 'sub/side', 'sub/h'): write(n, n + '\n')
os.mkdir(r + '/dir')
cases = []
names = ['side', 'topic', 'ann', '^side', 'HEAD ^topic', 'side^!', 'side^@', 'side^-', 'side^-2', 'side^-9', '^side^!', 'side~1', 'side^{}', 'ann^{commit}', 'main..side', 'main...side', 'side..main', 'topic..', '..topic', 'main', 'dir', 'HEAD side', 'side HEAD', 'side f', 'HEAD f', 'f', 'f side', 'f nope', 'nope', 'both', 'HEAD both f', 'HEAD both nope', 'light side --', 'side --', '-- side', 'HEAD -- side', 'nope --', 'nope -- f', 'root^!', 'nope^!', 'nope..side', './side', 'nope f', 'nope side', 'nope..HEAD f', 'HEAD:f side', 'HEAD:nope', 'HEAD:nope --', 'blob', '^blob HEAD', './f', '..', '-- :/f', '-- sub/h', 'HEAD -- nope']
for v in names:
    for d in (r, r + '/sub', r + '/.git', top + '/bare'):
        cases += [(d, f'log --format=%s {v}'), (d, f'rev-list {v}'), (d, f'show -s --format=%s {v}')]
    cases += [(r, f'shortlog -s {v}'), (r, f'grep -n s {v}'), (r, f'log -n 1 --format=%s {v}'), (r, f'diff --stat {v}')]
    if 'blob' in v: cases = [c for c in cases if not c[1].startswith(('grep -n s ' + v, 'diff --stat ' + v))]
cases += [(d, f'grep -n s {v}') for v in ('side', 'topic', 'side f', 'f', 'HEAD side', 'side --', 'side -- g', '-- side', 'HEAD', 'side~1', 'HEAD:sub', 'dir') for d in (r, r + '/sub')]
picks = ['--all', '--branches', '--tags', '--remotes', '--branches=ma*', '--tags=a*', '--remotes=o', '--branches=zz', '--branches HEAD:f', '--tags --branches', 'ann ann', 'HEAD HEAD', 'HEAD:f HEAD:f', 'HEAD^{tree} HEAD^{tree}', 'ann ann^{}', 'ann^{} ann', 'nested ann', 'nested nested', 'blob', 'HEAD~1^@', 'main~1^@ HEAD', 'side^@ --', 'side^! --', 'HEAD^!', 'root^!', '--not HEAD~1 --not HEAD', '--not HEAD', '--not ^HEAD', '--not ^HEAD~1 HEAD', '^HEAD', '^HEAD~1', '--all -n 2',
         '--all ^HEAD~1', '--not --all', '--not --all --not HEAD', '--not HEAD~2 --not --all', '--not --branches=zz --not HEAD', 'light..HEAD', 'HEAD~1..HEAD HEAD:f', 'ann..HEAD', 'ann...HEAD', '^ann', '^ann HEAD', 'HEAD~1..HEAD~2', 'HEAD~2..HEAD~1', 'HEAD~2^..HEAD', 'HEAD~1 HEAD', 'side^-', 'side^- --', 'HEAD^-', 'root^-', 'root^@', 'HEAD^-0', '']
for v in picks:
    for m in ('', '--no-walk', '--do-walk', '--reverse'):
        if '-n' in v and m == '--no-walk': continue
        a, _, p = v.partition(' --') if v.endswith(' --') else (v, '', ''); tail = ' --' if v.endswith(' --') else ''
        cases += [(r, f'show -s --format=%h_%s {a} {m}{tail}'), (r, f'show -s --format=%h_%s {m} {a}{tail}')]
    cases += [(r, f'show {v}'), (r, f'show --stat --oneline {v}'), (r, f'show --graph --oneline -s {v}'), (top + '/bare', f'show -s --oneline {v}'), (r, f'show -s --format=%s {v[:-3] if v.endswith(" --") else v} -- f')]
for p in ('@', '"> "', ''):
    for v in ('-3 HEAD', '-1 HEAD', 'root..HEAD', '-2 HEAD --no-stat', '-2 HEAD -R', '-2 HEAD -k', '-2 HEAD --start-number=5'): cases.append((r, f'format-patch --stdout --line-prefix={p} {v}'))
def compare(case):
    argv = shlex.split(case[1]); a, b = run(case[0], 'git', *argv), run(case[0], ngit, *argv)
    return None if (a.returncode, a.stdout, a.stderr) == (b.returncode, b.stdout, b.stderr) else (a, b)
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, cases))
bad = 0
for (d, case), pair in zip(cases, found):
    if pair:
        bad += 1; g, n = pair; print('FAIL', os.path.relpath(d, top), case, g.returncode, n.returncode)
        x, y = (g.stdout + g.stderr).split(b'\n'), (n.stdout + n.stderr).split(b'\n')
        at = next((i for i, (p, q) in enumerate(zip(x, y)) if p != q), min(len(x), len(y)))
        print('    git ', x[at:at + 2], '\n    ngit', y[at:at + 2])
print(f'revision-names: {len(cases) - bad} passed, {bad} failed'); sys.exit(bad != 0)
P
