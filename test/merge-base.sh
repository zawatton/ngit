#!/bin/sh
# Compare git merge-base with ngit: plain and --all bases, --octopus,
# --independent, --is-ancestor and --fork-point, options and errors.
# Output, error output and exit status must agree.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/merge-base.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:3]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_PAGER='cat',
           GIT_AUTHOR_NAME='A U', GIT_AUTHOR_EMAIL='a@e', GIT_COMMITTER_NAME='C M', GIT_COMMITTER_EMAIL='c@e')
r = top + '/r'; os.makedirs(r)
clock = [1700000000]
def git(*a):
    clock[0] += 100
    e = dict(env, GIT_AUTHOR_DATE=f'{clock[0]} +0000', GIT_COMMITTER_DATE=f'{clock[0]} +0000')
    p = subprocess.run(['git', *a], cwd=r, env=e, capture_output=True); assert p.returncode == 0, (a, p.stderr); return p.stdout
def c(msg, start=None):
    """Commit MSG on START (or the current branch) and name it by branch MSG."""
    if start: git('checkout', '-q', '--detach', start)
    open(f'{r}/f-{msg}', 'w').write(msg + '\n'); git('add', '-A'); git('commit', '-q', '-m', msg)
    git('branch', '-f', msg)
git('init', '-q', '-b', 'main')
c('root'); git('tag', 'v0'); git('tag', '-a', '-m', 'ann', 'ann'); git('tag', 'blobtag', 'HEAD:f-root')
c('a1', 'v0'); c('a2'); c('b1', 'v0'); c('b2'); c('c1', 'v0')
git('checkout', '-q', '--detach', 'a2'); git('merge', '-q', '--no-edit', 'b2'); git('branch', '-f', 'x')
git('checkout', '-q', '--detach', 'b2'); git('merge', '-q', '--no-edit', 'a2'); git('branch', '-f', 'y')
c('x2', 'x'); c('y2', 'y')
# Fork point: upstream u is rewritten after topic forked from it.
git('checkout', '-q', '-b', 'u', 'v0'); c('u1'); c('u2'); git('checkout', '-q', '-b', 'topic'); c('t2')
git('checkout', '-q', 'u'); git('reset', '-q', '--hard', 'u1'); c('u3'); c('u4')
git('tag', 'amb', 'a1'); git('branch', 'amb', 'b1')
git('checkout', '-q', '--orphan', 'lone-b'); git('rm', '-rqf', '.'); c('lone')
git('checkout', '-q', 'main')
args = '''x2 y2|-a x2 y2|--all y2 x2|a2 b2|a1 a2|a2 a1|a2 a2|v0 a2|ann a2|x2 y2 c1|-a x2 y2 c1|a2 b2 c1|lone main|-a lone main
--octopus a2 b2 c1|--octopus -a a2 b2 c1|--octopus x2 y2|-a --octopus x2 y2|--octopus a2|--octopus|--octopus lone a2
--independent a2 b2 c1|--independent x2 a2 b2|--independent a1 a2 a1|--independent|--independent lone main
--is-ancestor a1 a2|--is-ancestor a2 a1|--is-ancestor a2 a2|--is-ancestor ann a2|--is-ancestor lone main|--is-ancestor x2|--is-ancestor a b c
--fork-point u topic|--fork-point u t2|--fork-point u u2|--fork-point u|--fork-point u u4|--fork-point main a2|--fork-point v0 a1|--fork-point amb a2|--fork-point nosuch
--fork-point u nosuch|--fork-point|--fork-point a b c|--fork-point u HEAD:f-root|--fork-point lone main|--fork-point refs/heads/u topic|--fork-point HEAD
|-h|main|--bogus main|-x|--all --is-ancestor a1 a2|--independent --all a2|--octopus --independent a2|--independent --octopus a2
--fork-point --octopus u|nosuch main|main HEAD:f-root|main blobtag|--is-ancestor HEAD:f-root main|-a|--all|-ah main|--all=x a1 a2|--octopus=1 a2
--i a1 a2|--in a1 a2|--is a1 a2|--o a1 a2|--no a1 a2|--n a1 a2|--no-a a1 a2|--no-octopus a1 a2|--al a1 a2|-- a1 a2|a1 -- a2|--no-all -a x2 y2|-a --no-all x2 y2
main@{u} a1|@{-1} a1|a2^ b2~1'''.replace('\n', '|').split('|')
def run(a, prog, cwd=r):
    p = subprocess.run([prog, 'merge-base', *a.split()], cwd=cwd, env=env, capture_output=True, timeout=120)
    return p.returncode, p.stdout, p.stderr
cases = [(a, r) for a in args] + [(a, r + '/sub') for a in ('x2 y2', '--fork-point u topic')] + [('a1 a2', top)]
os.makedirs(r + '/sub', exist_ok=True)
passed = failed = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as ex:
    for (a, cwd), want, got in zip(cases, ex.map(lambda x: run(x[0], 'git', x[1]), cases), ex.map(lambda x: run(x[0], ngit, x[1]), cases)):
        if want == got: passed += 1
        else:
            failed += 1; print(f'FAIL [{a}] in {os.path.relpath(cwd, top)}\n  git  {want}\n  ngit {got}')
print(f'merge-base: {passed} passed, {failed} failed')
sys.exit(1 if failed else 0)
P
