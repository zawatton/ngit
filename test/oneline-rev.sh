#!/bin/sh
# Compare git and ngit on :/TEXT and REV^{/TEXT} revisions (object-name.c
# get_oid_oneline): the search order over refs, regexp syntax, negation,
# suffixes after the group, and failures, through several commands.
# Output, error output and exit status must agree.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/oneline-rev.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:3]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', HOME=top, GIT_PAGER='cat',
           GIT_AUTHOR_NAME='A U', GIT_AUTHOR_EMAIL='a@e', GIT_COMMITTER_NAME='C M', GIT_COMMITTER_EMAIL='c@e')
r = top + '/r'; os.makedirs(r)
def git(*a, when=None):
    e = env if when is None else dict(env, GIT_AUTHOR_DATE=f'{1700000000 + when} +0000', GIT_COMMITTER_DATE=f'{1700000000 + when} +0000')
    p = subprocess.run(['git', *a], cwd=r, env=e, capture_output=True); assert p.returncode == 0, (a, p.stderr); return p.stdout
n = [0]
def c(msg, when, start=None, branch=None):
    if start: git('checkout', '-q', '--detach', start)
    n[0] += 1; open(f'{r}/f{n[0]}', 'w').write(msg)
    git('add', '-A'); git('commit', '-q', '-m', msg, when=when)
    if branch: git('branch', '-f', branch)
git('init', '-q', '-b', 'main')
c('base commit\n\nbody line one\nfix in body', 1000)
git('tag', 'v0'); git('tag', '-a', '-m', 'ann', 'ann'); git('tag', 'treetag', 'HEAD^{tree}')
c('fix old', 1100, 'v0', 'a'); c('unrelated a', 1150)
git('branch', '-f', 'a')
c('fix new', 1200, 'v0', 'b'); c('feat: déjà vu', 1300); git('branch', '-f', 'b')
# Equal dates: the tie order is the ref order, reversed by git's copy.
c('tie one', 1400, 'v0', 't1'); c('tie two', 1400, 'v0', 't2')
c('(paren) a|b plus+ !bang', 1500, 'b', 'p')
git('checkout', '-q', '--detach', 'a'); git('merge', '-q', '--no-edit', '-m', 'merge fix b', 'b', when=1600)
git('branch', '-f', 'm'); git('tag', '-a', '-m', 'ann2', 'annm', 'm')
c('fix~1 literal', 1700, 'main', 'lit')
git('checkout', '-q', 'main')
cmds = [['rev-parse'], ['rev-parse', '--verify'], ['rev-parse', '-q', '--verify'],
        ['log', '-1', '--format=%s'], ['cat-file', '-t'], ['rev-list', '--count']]
revs = [':/fix', ':/fix new', ':/fix old', ':/base', ':/^fix', ':/^body', ':/one.fix', ':/body line', ':/tie', ':/déjà',
        ':/feat: d', ':/fix:x', ':/\\(paren\\)', ':/(paren)', ':/a|b', ':/plus+', ':/!-fix', ':/!-.', ':/!!bang', ':/!bang',
        ':/!', ':/(', ':/[', ':/nomatch', ':/', ':/fix~1', ':/merge', ':/^merge fix b$', ':/[[:alpha:]]+:',
        'HEAD^{/fix}', 'HEAD^{/}', 'b^{/fix}', 'b^{/base}', 'm^{/fix}', 'm^{/old}', 'annm^{/fix}', 'ann^{/base}',
        'b^{/fix}~1', 'b^{/feat}^', 'b^{/fix}^{tree}', 'b^{/fix}^{}', 'b^{/nomatch}', 'b^{/!-feat}', 'b^{/!x}',
        'lit^{/fix~1}', 'lit^{/fix}~1}', 'b^{/a}b}', 'm^{/fix}^{/base}', 'v0^{/(}', 'b~1^{/fix}',
        ':/fix..b', 'v0..:/merge', ':/fix^!', 'HEAD^{/base}:f1', ':/base:f1']
# Not here: a non-revision `:/' or wildcard before `--' as a log/rev-list
# pathspec, and cat-file's TREE:PATH diagnostics (both general gaps).
skip = {('log', ':/'), ('log', ':/['), ('rev-list', ':/'), ('rev-list', ':/['), ('cat-file', 'v0..:/merge')}
args = [cmd + [rv] for cmd in cmds for rv in revs if (cmd[0], rv) not in skip]
args += [['show', '-s', '--format=%H %s', ':/fix', 'b^{/feat}'], ['merge-base', ':/fix new', ':/fix old'],
         ['log', '--format=%s', 'v0..:/merge']]
def run(a, prog, cwd=r):
    p = subprocess.run([prog, *a], cwd=cwd, env=env, capture_output=True, timeout=120)
    return p.returncode, p.stdout, p.stderr
cases = [(a, r) for a in args] + [(['rev-parse', ':/fix'], r + '/sub')]
os.makedirs(r + '/sub', exist_ok=True)
passed = failed = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as ex:
    for (a, cwd), want, got in zip(cases, ex.map(lambda x: run(x[0], 'git', x[1]), cases), ex.map(lambda x: run(x[0], ngit, x[1]), cases)):
        if want == got: passed += 1
        else:
            failed += 1; print(f'FAIL {a} in {os.path.relpath(cwd, top)}\n  git  {want}\n  ngit {got}')
print(f'oneline-rev: {passed} passed, {failed} failed')
sys.exit(1 if failed else 0)
P
