#!/bin/sh
# log --follow through renames, copies and merges: which commits are shown,
# with which diff, graph and count, must be as in Git.  The histories are
# generated; NGIT_FOLLOW_SEEDS sets how many.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/log-follow.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" "${NGIT_FOLLOW_SEEDS:-6}" <<'P'
import os, random, shlex, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top, seeds = sys.argv[1], sys.argv[2], int(sys.argv[3])
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top)
def run(r, program, *a, **k): return subprocess.run([program, *a], cwd=r, env=dict(env, **k), capture_output=True, stdin=subprocess.DEVNULL)
def build(seed):
    rnd = random.Random(seed); r = f'{top}/r{seed}'; os.makedirs(r + '/d'); tick = 1700000000
    def git(*a): return run(r, 'git', *a, GIT_AUTHOR_DATE=f'{tick} +0000', GIT_COMMITTER_DATE=f'{tick} +0000')
    git('init', '-q', '-b', 'b0'); git('config', 'user.name', 't'); git('config', 'user.email', 't@e')
    def write(name, lines): open(f'{r}/{name}', 'w').write(''.join(lines))
    def lines(name): return open(f'{r}/{name}').readlines()
    write('a', [f'line {i} of the followed file\n' for i in range(20)]); write('o', ['other\n'])
    git('add', '-A'); git('commit', '-qm', 'c0')
    branches = ['b0']; fresh = 0
    for step in range(1, 22):
        tick += rnd.choice([0, 60, 60, 60, -30])
        names = git('ls-files').stdout.decode().split(); files = [n for n in names if n != 'o'] or names
        act = rnd.choice(['edit', 'edit', 'edit', 'rename', 'rename', 'other', 'copy', 'branch', 'switch', 'merge', 'merge', 'delete', 'back'])
        name = rnd.choice(files)
        if act == 'edit':
            t = lines(name) or ['']; t[rnd.randrange(len(t))] = f'changed at step {step}\n'; write(name, t)
        elif act == 'rename':
            fresh += 1; os.makedirs(r + '/d', exist_ok=True); git('mv', name, rnd.choice(['', 'd/']) + f'n{fresh}')
            if rnd.random() < .4: n = git('ls-files', f'*n{fresh}').stdout.decode().split()[0]; write(n, lines(n) + [f'tail {step}\n'])
        elif act == 'back' and not os.path.exists(r + '/a'): git('mv', name, 'a')
        elif act == 'copy': fresh += 1; write(f'n{fresh}', lines(name) + ['copied\n'] * rnd.randrange(2))
        elif act == 'delete' and len(files) > 1: git('rm', '-q', name)
        elif act == 'branch' and len(branches) < 4: branches.append(f'b{len(branches)}'); git('checkout', '-q', '-b', branches[-1])
        elif act == 'switch': git('checkout', '-q', rnd.choice(branches))
        elif act == 'merge' and len(branches) > 1:
            git('merge', '-q', '--no-commit', '--no-ff', rnd.choice(branches))
            for n in git('diff', '--name-only', '--diff-filter=U').stdout.decode().split():
                if os.path.exists(f'{r}/{n}'): write(n, [x for x in lines(n) if x[0] not in '<=>'])
        else: write('o', lines('o') + [f'{step}\n'])
        git('add', '-A'); git('commit', '-qm', f'c{step} {act}')
    git('merge', '-q', '--no-edit', '-X', 'ours', rnd.choice(branches)); git('add', '-A'); git('commit', '-qm', 'end')
    files = git('ls-files').stdout.decode().split(); rnd.shuffle(files)
    return r, sorted(files[:2]) + ['a']
options = ['', '--graph', '--name-status', '--graph --name-status', '-m --name-status', '-m', '-m --graph --raw', '-c --name-status', '--cc', '-c --stat', '--cc --graph',
           '--first-parent --name-status', '--first-parent -m --raw', '--reverse --raw', '-n 3', '-3 --stat', '--skip=2 --raw', '-n 4 --reverse --raw', '-p', '-p --graph', '--topo-order --raw',
           '--date-order --raw', '--author-date-order', '--no-merges --raw', '--merges -m --raw', '--parents', '--all --raw', '--full-history --raw', '--simplify-merges --raw', '-R --raw', '-R -m --name-status', '--diff-filter=R --raw',
           '--diff-filter=M -m --raw', '-Schanged --raw', '-Stail -m --name-only', '-Schanged -n 2 --reverse', '--boundary HEAD~3..HEAD --raw', 'HEAD~2 --raw', '-B --raw', '-M90% --raw', '--no-renames --raw', '-C --find-copies-harder --raw', '--grep=edit --raw', '--oneline --decorate',
           '--stat --summary', '--left-right b0...HEAD', '-s', '--sparse', '--since=2020-01-01 --numstat', '--max-count=0', '--full-diff --raw']
repos = [build(s) for s in range(seeds)]
cases = [(r, ['log', '--follow', '--format=%h %s', *shlex.split(o), '--', f]) for r, fs in repos for f in fs for o in options]
cases += [(r, ['log', '--follow', *o, *s]) for r, fs in repos[:3] for o in (['--format=%h %s'], ['--oneline', '--name-status'], ['--graph', '--raw', '--oneline']) for s in (['--', 'd'], ['--', 'n*'], ['--', 'd/'], ['--', 'nope'], [fs[0]], ['--', ':/a'], ['--', ':(literal)n*'], ['--', '.'], ['--', 'a', 'o'], [])]
def compare(case):
    a, b = run(case[0], 'git', *case[1]), run(case[0], ngit, *case[1])
    return None if (a.returncode, a.stdout, a.stderr) == (b.returncode, b.stdout, b.stderr) else (a, b)
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, cases))
bad = 0
for (r, a), pair in zip(cases, found):
    if pair:
        bad += 1; g, n = pair; print('FAIL', os.path.basename(r), shlex.join(a), g.returncode, n.returncode)
        x, y = (g.stdout + g.stderr).split(b'\n'), (n.stdout + n.stderr).split(b'\n')
        at = next((i for i, (p, q) in enumerate(zip(x, y)) if p != q), min(len(x), len(y)))
        print('    git ', x[at:at + 2], '\n    ngit', y[at:at + 2])
print(f'log-follow: {len(cases) - bad} passed, {bad} failed'); sys.exit(bad != 0)
P
