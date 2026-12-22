#!/bin/sh
# Compare git and ngit on how log, rev-list, shortlog and show take arguments before
# (or without) "--": revision, pathspec or neither, as revision.c's
# setup_revisions and setup.c's verify_filename decide.  Covers pathspec
# magic, wildcards, existence relative to the current directory, names that
# are both, and the error messages.  Output, errors and status must agree.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/log-path-arguments.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:3]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', HOME=top, GIT_PAGER='cat',
           GIT_AUTHOR_NAME='A U', GIT_AUTHOR_EMAIL='a@e', GIT_COMMITTER_NAME='C M', GIT_COMMITTER_EMAIL='c@e')
r = top + '/r'; os.makedirs(r + '/sub/deep')
when = [1700000000]
def git(*a, cwd=r):
    when[0] += 100
    e = dict(env, GIT_AUTHOR_DATE=f'{when[0]} +0000', GIT_COMMITTER_DATE=f'{when[0]} +0000')
    p = subprocess.run(['git', *a], cwd=cwd, env=e, capture_output=True); assert p.returncode == 0, (a, p.stderr)
def c(msg, *files):
    for f in files:
        with open(f'{r}/{f}', 'a') as h: h.write(msg + '\n')
    git('add', '-A'); git('commit', '-q', '-m', msg)
git('init', '-q', '-b', 'main')
c('one f1', 'f1'); c('two el', 'a.el', 'sub/b.el'); c('three txt', 'sub/c.txt', 'top.txt')
c('four star', 'a*b', 'aXb'); c('five dup', 'dup', 'gone'); c('six deep', 'sub/deep/d.el')
os.remove(r + '/gone'); os.symlink('nowhere', r + '/dangling'); c('seven gone', 'f1')
c('eight caret', '^odd', ':colon', 'sub/f1')
git('branch', 'dup'); git('branch', 'side', 'HEAD~2')
git('clone', '-q', '--bare', r, top + '/bare.git', cwd=top)
paths = ['f1', 'nofile', 'gone', 'dangling', 'sub', 'sub/', 'f1/', 'f1/x', 'sub/../f1', 'no/../f1', '.', '..', '../f1', './f1',
         r + '/f1', r, '/nonexistent', '', '*.el', '*.none', 'a*b', 'a\\*b', 'a?b', '[ab].el', 'a\\b', 'sub/*.txt',
         ':/', ':/f1', ':/sub', ':/nofile', ':/[', ':/*.el', ':!', ':!f1', ':^', ':^f1', ':!nofile', ':^sub', ':!*.el',
         ':(top)f1', ':(top)nofile', ':(exclude)f1', ':(glob)*.el', ':(icase)F1', ':(bad)f1', ':(', ':', ':f1', ':colon', ':nofile',
         ':0:f1', '^odd', '^nofile', '^*.el', '^:/', 'dup', '^dup', 'dup~1', 'side', 'HEAD:f1', 'HEAD:nofile', 'nobranch:f1',
         'main..nope', 'nope..main', 'side..main', 'HEAD^{tree}', 'main^{/two}', '@{99}', 'c.txt', 'b.el', 'deep']
pre = {'log': ['log', '--format=%s'], 'rl': ['rev-list', '--abbrev-commit'], 'sl': ['shortlog'], 'show': ['show', '--format=%s', '--name-only']}
# Several arguments: only the first non-revision is diagnosed; each later
# one must be a path, "--" makes every earlier one a revision.
multi = [['main', p] for p in ('f1', '*.el', ':/f1', ':!f1', 'nofile', ':/nofile')]
multi += [['f1', p] for p in ('sub', '*.el', 'nofile', ':/', ':/sub', ':!sub', ':/nofile', 'main', '-1', '--', '--stat', ':(top)sub', 'HEAD:f1')]
multi += [['*.el', p] for p in ('f1', 'nofile', 'main', '-p')] + [[':/', ':!f1'], [':!f1', ':!sub'], [':/', 'nofile']]
multi += [[p, '--'] for p in ('main', 'dup', 'f1', '*.el', ':/', ':!f1', ':(top)f1', '^odd', 'nofile', 'HEAD^{tree}', ':/two')]
multi += [[p, '--', 'f1'] for p in ('main', 'dup', 'nofile', '*.el', ':(top)f1', ':/seven')]
multi += [['--', p] for p in ('f1', 'nofile', '*.el', ':/', ':!f1', ':(top)f1', ':(bad)f1', '--')]
multi += [[a, b] for a in ('nofile', 'nobranch:f1', 'HEAD:nofile', ':(top)f1', '^odd') for b in ('f1', 'main', 'nofile', '-p')]
multi += [['main', 'nofile', 'f1'], ['nofile', 'nofile2'], ['main', 'dup'], ['dup', 'nofile'], ['nofile', 'dup']]
multi += [['side', 'main', 'f1'], ['main', '^side', 'f1'], ['main', '*.el', '--'], ['main', '--', 'f1', '--'],
          ['f1', '--end-of-options']]
# Not here (general gaps): index revisions, :PATH and :N:PATH, and
# --end-of-options.
skip = {':f1', ':nofile', ':0:f1', ':colon'}
cases = []
for cmd in ('log', 'rl', 'sl', 'show'):
    for where in ('r', 'r/sub'):
        lists = [[p] for p in paths] + (multi if where == 'r' or cmd == 'log' else [])
        # rev-list has no default revision, and shortlog reads standard input.
        for a in lists:
            if skip & set(a): continue
            # shortlog's own option parser takes options after paths first.
            if cmd == 'sl' and '--' not in a and any(x.startswith('-') for x in a[1:]): continue
            cases.append((pre[cmd] + a, where))
            if cmd in ('rl', 'sl') and '--' not in a and a[0] != 'main': cases.append((pre[cmd] + ['main'] + a, where))
for p in ('f1', '*.el', ':/', ':!f1', 'HEAD', 'main', 'nofile', 'refs', ':/f1', ':/refs', ':/nofile', '', ':(top)f1', './HEAD'):
    cases += [(pre['log'] + [p], 'bare.git'), (pre['log'] + [p], 'r/.git')]
cases += [(['log', '--format=%s', '--follow', p], 'r') for p in ('f1', '*.el', ':/f1', ':!f1', ':(top)f1', 'nofile')]
def run(case, prog):
    p = subprocess.run([prog, *case[0]], cwd=f'{top}/{case[1]}', env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=120)
    return p.returncode, p.stdout, p.stderr
passed = failed = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as ex:
    for (a, where), want, got in zip(cases, ex.map(lambda x: run(x, 'git'), cases), ex.map(lambda x: run(x, ngit), cases)):
        if want == got: passed += 1
        else:
            failed += 1; print(f'FAIL {a} in {where}\n  git  {want}\n  ngit {got}'.replace(top, 'TOP'))
print(f'log-path-arguments: {passed} passed, {failed} failed')
sys.exit(1 if failed else 0)
P
