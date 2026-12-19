#!/bin/sh
# Compare Git and ngit on --no-walk and --do-walk (log, rev-list, show),
# log/show --binary and format-patch -R.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/no-walk.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, shlex, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_COMMITTER_DATE='1700009999 +0900')
r = top + '/r'; os.makedirs(r + '/d'); tick = 1700000000
def run(program, *a, stdin=b'', **k): return subprocess.run([program, *a], cwd=r, env=dict(env, **k), capture_output=True, input=stdin)
def git(*a):
    global tick
    tick += 60; p = run('git', *a, GIT_AUTHOR_DATE=f'{tick} +0900', GIT_COMMITTER_DATE=f'{tick} +0900'); assert p.returncode == 0, (a, p.stderr)
def write(name, data): open(f'{r}/{name}', 'wb').write(data)
body = b''.join(b'line %d\n' % i for i in range(12))
git('init', '-q', '-b', 'main'); git('config', 'user.name', 'T'); git('config', 'user.email', 't@e')
write('a', body); write('bin', bytes(range(200))); write('d/x', b'x\n'); write('gone', b'gone\n'); git('add', '-A'); git('commit', '-qm', 'one'); git('tag', 'v1')
git('checkout', '-qb', 'side'); write('s', b's\n'); git('add', '-A'); git('commit', '-qm', 'side')
git('checkout', '-q', 'main'); git('mv', 'a', 'b'); write('b', body + b'tail \n'); write('bin', bytes(range(199)) + b'\0z'); git('rm', '-q', 'gone'); os.chmod(r + '/d/x', 0o755)
write('new', b'n'); write('nb', b'\0new'); write('empty', b''); git('add', '-A'); git('commit', '-qm', 'two\n\nBody text.'); git('tag', '-am', 'note', 'v2')
write('copy', body + b'tail \n'); write('b', body.replace(b'3', b'three')); write('d/x', b'x\ny\n'); git('rm', '-q', 'nb'); git('add', '-A'); git('commit', '-qm', 'three')
git('merge', '-q', '--no-ff', '-m', 'merge', 'side'); write('bin', b'\0last'); git('commit', '-qam', 'five')
revs = ['', 'HEAD~1 HEAD', 'HEAD v1 side', 'v1 HEAD side HEAD', 'HEAD~2..HEAD', '^HEAD~2 HEAD', 'HEAD^!', 'HEAD~1^@', 'HEAD~1^-2', 'v2...side', '--all', '--branches', '--tags', '--not HEAD~2 --not HEAD', 'v2']
walk = ['--no-walk', '--no-walk=sorted', '--no-walk=unsorted', '--do-walk', '--no-walk --do-walk', '--do-walk --no-walk']
cases = []
for w in walk:
    for v in revs:
        cases += [f'log --format=%h_%s {w} {v}', f'log --format=%h_%s {v} {w}']
        if v and v not in ('--branches', '--tags'): cases += [f'rev-list {w} {v}', f'rev-list {v} {w}']
        if v in ('', 'HEAD~1 HEAD', 'HEAD~2..HEAD', 'HEAD^!', 'v2'): cases += [f'show -s --format=%h_%s {w} {v}', f'show -s --format=%h_%s {v} {w}']
for o in ['--reverse', '-n 1', '--skip=1', '--merges', '--no-merges', '--grep=two', '--author=T', '--topo-order', '--date-order', '--parents', '--boundary', '--left-right', '--cherry-pick', '--first-parent', '--since=2030-01-01',
          '--until=2000-01-01', '-p', '--stat', '-m --raw', '-c', '--decorate', '--oneline', '-Sthree', '--diff-filter=D --raw', '--graph', '--graph --reverse', '--graph --do-walk', '--simplify-merges', '--full-history', '--no-walk=x', '--no-walk=', '--do-walk=1', '--follow -- b', '-- b', '-- nothing', '-- b new', '--topo-order -- s', '--since=2001-01-01 -- s']:
    for v in ['', 'HEAD v2 side', 'v2 HEAD~1', 'HEAD~2..HEAD', 'v2...side']:
        a, _, p = o.partition('-- '); p = p and '-- ' + p
        cases.append(f'log --format=%h_%s --no-walk {a} {v} {p}')
        if v and a.strip() in ('', '--reverse', '-n 1', '--merges', '--no-merges', '--topo-order', '--date-order', '--parents', '--boundary', '--left-right', '--cherry-pick', '--first-parent', '--since=2030-01-01', '--until=2000-01-01', '--since=2001-01-01', '--graph', '--graph --do-walk', '--no-walk=x'): cases.append(f'rev-list --no-walk {a} {v} {p}')
for o in ['--binary', '--binary --stat', '--stat --binary', '--raw --binary', '--binary -s', '-s --binary', '--binary -R', '--binary --full-index', '--binary -c', '--binary --cc', '--binary -m', '--binary --color', '--binary --name-status', '--binary -z', '--binary -a', '--binary --graph', '--binary --reverse',
          '--binary --abbrev=12', '--binary -- bin', '--binary --follow -- bin', '--binary --no-renames', '--binary -D', '--binary -w', '--binary=x', '--no-binary', '--binary --diff-filter=A', '--binary --src-prefix=x/', '--binary --line-prefix=@', '--binary --word-diff', '--binary --oneline', '--binary --root', '--binary --no-patch --stat', '--binary -q', '--binary --summary --numstat']:
    cases += [f'log {o}', f'show {o}', f'log -2 {o}'] + ([f'show v2 {o}'] if o not in ('--binary=x', '--no-binary') else []) if '-- ' not in o else [f'log {o}', f'show {o}']
for o in ['', '-R', '--stat', '--no-stat', '-p', '--numstat', '--summary --shortstat', '--dirstat=files,0', '-M90%', '--no-renames', '-C', '--find-copies-harder', '--no-binary', '--full-index', '--relative=d', '--no-prefix', '--src-prefix=x/ --dst-prefix=y/', '-U0', '-W', '-D', '-w', '-a', '-a --binary', '--binary -a', '--no-binary -a', '--color', '--color --color-moved', '--word-diff',
          '--cover-letter', '--cover-letter --no-renames', '--cover-letter -C', '--cover-letter --relative=d', '--diff-filter=A', '--diff-filter=D', '-Sthree', '--base=v1', '--notes', '--patience', '-k', '--compact-summary', '--output-indicator-new=N', '-- b d', '--cover-letter -- b d']:
    a, _, p = o.partition('-- '); p = p and '-- ' + p
    cases += [f'format-patch --stdout -R {a} {v} {p}' for v in ['v1..HEAD', '-1 v2', '-1 v1']]
for o in ['--abbrev=12', '--no-abbrev', '--no-abbrev --abbrev=9', '--abbrev=9 --no-abbrev', '--abbrev=2', '--abbrev=0', '--abbrev=50', '--abbrev', '--abbrev=12 --abbrev']:
    cases += [f'log -2 HEAD~1 {o} {x}' for x in ('', '--oneline', '--format=%h_%p_%t_%H', '-c', '--raw', '-p', '--abbrev-commit', '--no-abbrev-commit --oneline', '--pretty=raw', '--parents --oneline', '--graph --oneline')] + [f'show HEAD~1 {o}']
def compare(case):
    argv = shlex.split(case); a, b = run('git', *argv), run(ngit, *argv)
    same = (a.returncode, a.stdout, a.stderr) == (b.returncode, b.stdout, b.stderr)
    return None if same else (a, b)
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, cases))
bad = 0
for case, pair in zip(cases, found):
    if pair:
        bad += 1; g, n = pair; print('FAIL', case, g.returncode, n.returncode)
        x, y = (g.stdout + g.stderr).split(b'\n'), (n.stdout + n.stderr).split(b'\n')
        at = next((i for i, (p, q) in enumerate(zip(x, y)) if p != q), min(len(x), len(y)))
        print('    git ', x[at:at + 2], '\n    ngit', y[at:at + 2])
print(f'no-walk-binary-reverse: {len(cases) - bad} passed, {bad} failed'); sys.exit(bad != 0)
P
