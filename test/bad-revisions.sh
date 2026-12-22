#!/bin/sh
# Commands given a name that is no revision, or names the wrong kind of object:
# message, status, output and every file of the repository against git.  The work
# tree is dirty, so a name taken for a path would lose changes.
# NGIT_ONLY=checkout,reset limits the commands; NGIT_JOBS sets the parallel runs.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${NGIT:-$root/bin/ngit} exec python3 - <<'PY'
import os, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
ngit = os.environ['NGIT']
only = set(filter(None, os.environ.get('NGIT_ONLY', '').split(',')))
tmp = tempfile.mkdtemp(prefix='bad-revisions-')
env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
env.update(HOME=tmp, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', GIT_PAGER='cat', GIT_EDITOR='true')
for who in ('AUTHOR', 'COMMITTER'):
    env.update({f'GIT_{who}_NAME': 'A', f'GIT_{who}_EMAIL': 'a@e', f'GIT_{who}_DATE': '1700000000 +0000'})
top = tmp + '/fixture'; os.makedirs(top + '/sub')
def git(*a): subprocess.run(['git', *a], cwd=top, env=env, capture_output=True, check=True)
def w(path, text, mode='a'):
    with open(top + '/' + path, mode) as f: f.write(text)
git('init', '-q', '-b', 'main')
for i in range(3):
    w('f1', f'{i}\n'); w('sub/é', f'{i}\n'); git('add', '-A'); git('commit', '-qm', f'c{i}')
git('branch', 'side', 'HEAD~1'); git('tag', '-a', '-m', 't', 'ann'); w('f1', 'stashed\n'); git('stash')
w('f1', 'precious\n'); w('sub/é', 'staged\n'); git('add', 'sub/é'); w('sub/é', 'precious\n'); w('new', 'untracked\n')
values = ['nope', 'nope~1', 'HEAD:nofile', 'HEAD:f1', ':f1', ':nofile', 'HEAD~9', 'HEAD^{tree}', 'HEAD:sub', 'nope:f1',
          ':/nomatch', 'deadbeef', '0' * 39 + '1', 'HEAD:sub/é', ':sub/é', 'HEAD:./f1', '', 'HEAD^2', 'ann^{blob}',
          'HEAD^{nope}', 'stash@{9}', 'HEAD@{99}', '@{-1}', 'HEAD..nope', '-']
commands = [x.split() for x in '''checkout V;checkout -q --detach V;checkout V -- f1;checkout -b n V;checkout -f V;checkout V f1
switch V;switch --detach V;switch -c n V;reset V;reset --hard V;reset --soft V;reset V -- f1;reset V f1
restore --source V f1;restore -s V --staged f1;branch x V;branch -f side V;branch --contains V;branch --merged V;branch -d V
tag x V;tag -a -m m x V;tag --points-at V;tag --contains V;tag --merged V;merge V;merge side V;rebase V;rebase --onto V side
cherry-pick V;cherry-pick side V;revert --no-edit V;describe V;describe --tags V;blame V -- f1;blame V f1;ls-tree V;ls-tree -r V
format-patch --stdout V;format-patch -1 --stdout V;worktree add ../w V;stash show V;stash apply V;stash drop V;stash pop V
stash branch n V;commit -C V;commit --fixup V;commit --squash V;bisect start V;bisect good V;rev-parse --short V;rev-parse --verify V
merge-base HEAD V;merge-base --is-ancestor V HEAD;log -1 --format=%H V;log -1 --format=%H V --;rev-list -1 V;rev-list --count HEAD ^V
shortlog -s V;show -s --format=%H V;diff --stat V;diff --cached --stat V;diff --stat HEAD V;grep -c 0 V;name-rev V;fsck V;cat-file -t V
cat-file -p V;fetch . V;push . V:refs/heads/z;push . V;for-each-ref --points-at V;for-each-ref --contains V;reflog show V'''.replace('\n', ';').split(';')]
cases = [([v if x == 'V' else x.replace('V:', v + ':') for x in c], c) for c in commands
         if not only or c[0] in only for v in values]
def snapshot(repo):
    out = {}
    for base, _, files in os.walk(os.path.dirname(repo)):
        for name in files:
            path = os.path.join(base, name); rel = path[len(repo):]
            if '/.git/objects/' in path or name in ('index', 'ngit-untracked-cache'): continue
            with open(path, 'rb') as f: out[rel] = f.read().replace(repo.encode(), b'TOP')
    out['index'] = subprocess.run(['git', 'ls-files', '-s'], cwd=repo, env=env, capture_output=True).stdout
    return out
def run(job):
    number, (args, _) = job; got = []
    for side, prog in enumerate(('git', ngit)):
        repo = f'{tmp}/{number}-{side}/r'; shutil.copytree(top, repo, symlinks=True)
        p = subprocess.run([prog, *args], cwd=repo, env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=120)
        stdout = p.stdout
        if args[0] == 'blame':
            import re
            stdout = re.sub(rb'(?m)^(0+ \(Not Committed Yet )\d{4}-\d\d-\d\d \d\d:\d\d:\d\d [+-]\d{4}(?= +\d+\))',
                            rb'\g<1>TIME', stdout)
        got.append((p.returncode, *[x.replace(repo.encode(), b'TOP') for x in (stdout, p.stderr)], snapshot(repo)))
        shutil.rmtree(os.path.dirname(repo))
    return got
passed = failed = lost = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as pool:
    for (args, _), (want, have) in zip(cases, pool.map(run, enumerate(cases))):
        # ngit does not describe blobs; index-revisions.sh checks its message.
        if want == have or args[0] == 'describe' and b'describing blobs' in have[2]: passed += 1; continue
        failed += 1; print('FAIL', args)
        for name, a, b in zip(('status', 'stdout', 'stderr'), want, have):
            if a != b: print(f'  {name}\n    git  {a!r:.400}\n    ngit {b!r:.400}')
        changed = sorted(k for k in {**want[3], **have[3]} if want[3].get(k) != have[3].get(k))
        if changed: print('  files', changed[:6])
        if any(not k.startswith('/.git/') for k in changed): lost += 1; print('  WORK TREE OR INDEX DIFFERS')
shutil.rmtree(tmp)
print(f'bad-revisions: {passed} passed, {failed} failed, {lost} with a different work tree or index')
sys.exit(failed != 0)
PY
