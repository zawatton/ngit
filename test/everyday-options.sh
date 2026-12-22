#!/bin/sh
# Everyday options of fetch, push, reflog, describe, checkout and bisect against
# git: message, status, output, work tree, state files and the refs of the
# repository and both of its remotes.
# "SETUP | COMMAND": SETUP is run by git on both sides.
# NGIT_ONLY=fetch,push limits the commands; NGIT_JOBS sets the parallel runs.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${NGIT:-$root/bin/ngit} exec python3 - <<'PY'
import os, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
ngit = os.environ['NGIT']
only = set(filter(None, os.environ.get('NGIT_ONLY', '').split(',')))
tmp = tempfile.mkdtemp(prefix='everyday-options-')
env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
env.update(HOME=tmp, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', GIT_PAGER='cat', GIT_EDITOR='true')
for who in ('AUTHOR', 'COMMITTER'):
    env.update({f'GIT_{who}_NAME': 'A', f'GIT_{who}_EMAIL': 'a@e', f'GIT_{who}_DATE': '1700000000 +0000'})
top = tmp + '/fixture'; os.makedirs(top)
def git(where, *a): subprocess.run(['git', *a], cwd=f'{top}/{where}', env=env, capture_output=True, check=True)
def w(path, text, mode='a'):
    with open(f'{top}/{path}', mode) as f: f.write(text)
def commit(where, name, text):
    w(f'{where}/{name}', text + '\n'); git(where, 'add', '-A'); git(where, 'commit', '-qm', text)
git('', 'init', '-q', '-b', 'main', 'src')
for i in range(5): commit('src', 'f' if i % 2 else 'g', f'c{i}')
for name, start in (('far', '~1'), ('gone', '~2'), ('日本', '~2'), ('a/b', '~3')): git('src', 'branch', name, 'main' + start)
git('src', 'tag', 'v1', 'main~3'); git('src', 'tag', '-am', 'two', 'v2', 'main~1'); git('src', 'tag', 'oldtag', 'main~4')
for name in ('one', 'two'): git('', 'clone', '-q', '--bare', 'src', name + '.git')
git('', 'clone', '-q', 'one.git', 'r'); git('r', 'remote', 'add', 'two', '../two.git'); git('r', 'fetch', '-q', 'two')
# The first remote moves on: a new commit, a rewritten, a new and a deleted branch, a new and a deleted tag.
commit('src', 'n', 'up'); git('src', 'tag', '-am', 'three', 'v3'); git('src', 'push', '-q', '../one.git', 'main', 'v3')
git('src', 'push', '-qf', '../one.git', 'main~4:far', 'main:fresh', ':gone', ':oldtag'); git('src', 'push', '-q', '../two.git', 'main~2:refs/heads/late')
git('r', 'checkout', '-q', '-b', 'topic', 'main~1'); commit('r', 't', 'topic one'); commit('r', 't', 'topic two')
git('r', 'tag', '-am', 'mine', 'mine'); git('r', 'tag', 'light', 'topic~1'); git('r', 'checkout', '-q', 'main')
git('r', 'branch', 'side', 'main~2'); git('r', 'merge', '-q', '--no-edit', 'topic'); w('r/g', 'dirty\n'); w('r/u', 'untracked\n')
cases = [line for line in '''
fetch --all;fetch --all --prune;fetch -p --all;fetch --all -q;fetch --all -v;fetch --all --tags;fetch --all --no-tags;fetch --all origin
fetch --all --append;fetch --all --force;fetch --all --dry-run;fetch --no-all;fetch --all origin main;fetch --multiple origin two
fetch --multiple;fetch --multiple origin nosuch;fetch --multiple two;config remotes.both "origin two" | fetch both
config remotes.default two | fetch --all;config remote.two.skipFetchAll true | fetch --all;config remote.two.skipDefaultUpdate true | fetch --all
config fetch.all true | fetch;config fetch.all true | fetch origin;config fetch.all true | fetch --no-all;config remote.two.url ../missing.git | fetch --all
config remote.origin.url ../missing.git | fetch --all;config fetch.prune true | fetch --all;config remote.origin.prune true | fetch
config remote.origin.prune true | fetch --no-prune;config remote.origin.pruneTags true | fetch --prune;config fetch.pruneTags true | fetch -p
fetch --dry-run;fetch --dry-run --prune;fetch --dry-run origin far;fetch --dry-run origin far:new;fetch --prune-tags;fetch --prune --prune-tags
fetch -P -p origin;fetch --porcelain;fetch --porcelain --prune;fetch --porcelain --dry-run;fetch --set-upstream origin far;fetch --no-write-fetch-head
fetch --no-auto-maintenance;fetch --no-auto-gc;fetch --no-progress;fetch --no-recurse-submodules;fetch --jobs=1 --all;fetch -j 1;fetch --atomic
fetch --refmap= origin far;fetch --refmap=refs/heads/*:refs/x/* origin far;fetch --keep;fetch --verbose --prune;fetch --update-head-ok origin main:main
push --dry-run;push --dry-run origin topic;push -n origin topic;push -n -v origin topic;push -nq origin topic;push --dry-run --delete origin far
push -n origin :far;push -n -f origin topic:far;push -n origin topic:far;push -n --tags;push -n --all;push -n -u origin topic;push -n origin nosuch
push --dry-run --porcelain origin topic;push --porcelain origin topic;push --porcelain origin topic:far;push --porcelain -d origin far
push --porcelain origin topic:refs/heads/x main~1:refs/heads/y;push --porcelain two main;push --porcelain two;push -v two;push -v two topic
push --prune two refs/heads/*;push --prune two;push --prune two topic;push --prune two refs/heads/*:refs/heads/*;push --prune --all two
push --prune two refs/heads/*:refs/heads/x/*;push -n --prune two refs/heads/*;push --prune two refs/tags/*;push --prune two refs/remotes/origin/*:refs/heads/*
push --mirror two;push -n --mirror two;push --mirror two main;push --mirror --all two;push --branches two;push --all two main;push --all --tags two
push --tags two;push --tags two topic;push --no-tags two topic;push --follow-tags two topic;push --follow-tags two main;push --no-follow-tags two topic
config push.followTags true | push two topic;config push.default current | push two;config push.default nothing | push two;config push.default simple | push two
config push.default matching | push two;config push.default upstream | push origin;config push.default upstream | push two
config push.default bogus | push two;checkout -q --detach | push two;checkout -q --detach | push two HEAD:refs/heads/d
config remote.pushDefault two | push;config branch.main.pushRemote two | push;config push.autoSetupRemote true | push two
push --no-progress two topic;push --thin two topic;push --no-thin two topic;push --ipv4 two topic;push --repo=two;push --repo two topic
push --signed=no two topic;push --no-signed two topic;push --no-recurse-submodules two topic;push --recurse-submodules=no two topic
push --no-force-with-lease two topic;push --force-with-lease two topic:far;push --force-if-includes two topic;push -d two;push --delete --all two
config remote.two.push refs/heads/topic:refs/heads/cfg | push two;config remote.two.mirror true | push two;push nosuch topic;push --no-verify -n two topic
reflog;reflog -1;reflog -2;reflog -n 2;reflog -n2;reflog --max-count=1;reflog main;reflog topic;reflog refs/heads/topic;reflog origin/main;reflog two/main
reflog HEAD;reflog @;reflog side;reflog v1;reflog nosuch;reflog -- f;reflog main -- f;reflog main topic;reflog --oneline;reflog --all;reflog --all -3
reflog --format=%gd:%gs;reflog --pretty=oneline -2;reflog --date=iso;reflog --date=relative -1;reflog --stat -1;reflog -p -1 topic;reflog --no-abbrev -1
reflog --no-abbrev-commit -2 main;reflog --abbrev=12 -1;reflog --grep-reflog=commit;reflog --grep-reflog=merge -1;reflog --grep=topic;reflog --skip=1
reflog --reverse;reflog main@{0};reflog HEAD@{1};reflog topic@{1};reflog main~1;reflog HEAD~1;reflog --since=2023-01-01;reflog --until=2020-01-01
reflog show;reflog show main;reflog show -2;reflog show main -1;reflog show --all;reflog show topic -- t;reflog show --oneline topic;reflog list
reflog list main;reflog list --all;reflog exists;reflog exists HEAD;reflog exists refs/heads/topic;reflog exists main;reflog exists refs/heads/none
reflog exists refs/tags/v1;reflog exists HEAD main;reflog exists refs/heads/a..b;reflog exists -- HEAD;reflog exists --bogus HEAD;reflog --bogus;reflog -z
reflog nosuch show;reflog HEAD^{tree};reflog main:f;update-ref -d refs/heads/side | reflog side;log -g --oneline topic;log -g -2;log --walk-reflogs --oneline main
update-ref -m note HEAD HEAD~1 | reflog;branch -m side moved | reflog moved;branch show topic | reflog show;tag expire | reflog show expire
describe --all;describe --all HEAD;describe --all topic;describe --all topic~1;describe --all main~1;describe --all v1;describe --all v2;describe --all side
describe --all origin/far;describe --all --long;describe --all --long v2;describe --all --abbrev=4 topic~1;describe --all --abbrev=0;describe --all --exact-match
describe --all --exact-match HEAD~1;describe --all --match=v*;describe --all --match=main;describe --all --match=origin/*;describe --all --exclude=main
describe --all --match=to* topic~1;describe --all --contains main~1;describe --all --contains v1;describe --all --dirty;describe --all --always side~2
describe --all --debug;describe --all --tags;describe --tags --all v1;describe --no-all;describe --all --no-all;describe --all --candidates=0 side~1
describe --all --first-parent;describe --all --exclude=origin/* --exclude=two/* side~1;describe --all side topic;checkout -q --detach side~1 | describe --all
tag -f topic side | describe --all side;branch v2 side | describe --all side
checkout -b n;checkout -b n HEAD;checkout -b n main;checkout -b n side;checkout -b n topic;checkout -B side;checkout -B main;checkout -B main HEAD
checkout -l -b n;checkout -l -b n side;checkout -l side;checkout -lb n;checkout -l -B side;checkout -b n -l topic;checkout --detach;checkout --detach HEAD
checkout -f -b n;checkout -m -b n;checkout -b n --track origin/far;checkout -t origin/far;checkout -q -b n;checkout HEAD;checkout main;checkout
checkout -b n --;checkout -b n HEAD~0;checkout --orphan o;config core.logAllRefUpdates false | checkout -l -b n;checkout --no-track -b n origin/far
switch -c n;switch -c n HEAD;switch -c n main;switch -c n topic;switch -C side;switch -C main;switch --detach;switch main;switch -c n --track origin/far
add g | checkout -b n;add g | switch -c n;reset -q --hard | checkout -b n;reset -q --hard | checkout -b n side;checkout -q --detach | checkout -b n
checkout -q --detach | checkout main;config core.sparseCheckout true | checkout -b n;merge --no-commit --no-ff side | checkout -b n
for-each-ref --contains v1;for-each-ref --contains main~2;for-each-ref --no-contains v1;for-each-ref --merged main;for-each-ref --no-merged topic
for-each-ref --points-at main~2;for-each-ref --contains v1 --format=%(refname);for-each-ref --contains v1 --sort=-refname refs/remotes
for-each-ref --contains v1 --format=%(refname:short) refs/remotes/origin/日本;branch -r --contains v1;branch -a --merged main;tag --contains v1
branch 日本 side | branch --contains v1;branch 日本 side | for-each-ref --merged main refs/heads;tag é side | tag --contains v1
reset -q --hard | bisect start HEAD HEAD~1;bisect start main HEAD~1 topic
'''.replace('\n', ';').split(';') if line.strip()]
# The first bad commit is a merge: every step up to it is compared.
MERGE = [['reset', '-q', '--hard'], ['merge', '-q', '--no-edit', '--no-ff', 'side~0']]
def parse(line):
    import shlex
    *setup, command = [shlex.split(part) for part in line.split(' | ')]
    return setup, [command], line
cases = [parse(line) for line in cases]
for paths in ([], ['--', 't']):
    cases.append(([['reset', '-q', '--hard']], [['bisect', 'start', 'HEAD', 'HEAD^1', 'HEAD^2', *paths], ['bisect', 'reset']], f'bisect merge {paths}'))
cases.append(([['reset', '-q', '--hard']], [['bisect', 'start', 'HEAD', 'HEAD^1'], ['bisect', 'good'], ['bisect', 'good'], ['bisect', 'reset']], 'bisect to a merge'))
if only: cases = [c for c in cases if c[1][0][0] in only]
def snapshot(home):
    out = {}
    for base, _, files in os.walk(home):
        for name in files:
            path = os.path.join(base, name); rel = path[len(home):]
            if '/objects/' in path or name in ('index', 'ngit-untracked-cache', 'packed-refs') or '/refs/' in path and '/logs/' not in path: continue
            with open(path, 'rb') as f: out[rel] = f.read().replace(home.encode(), b'TOP')
    for repo in ('r', 'one.git', 'two.git'):
        for name, args in (('refs', ['for-each-ref', '--format=%(refname) %(objectname) %(symref)']), ('index', ['ls-files', '-s'])):
            if name == 'refs' or repo == 'r':
                out[f'{repo} {name}'] = subprocess.run(['git', *args], cwd=f'{home}/{repo}', env=env, capture_output=True).stdout
    # A fetch or push must leave every object its refs need.
    out['fsck'] = subprocess.run(['git', 'fsck', '--connectivity-only', '--no-dangling'], cwd=home + '/r', env=env, capture_output=True).returncode
    return out
def run(job):
    number, (setup, commands, _) = job; got = []
    for side, prog in enumerate(('git', os.environ.get('NGIT_SELF') and 'git' or ngit)):
        home = f'{tmp}/{number}-{side}'; shutil.copytree(top, home, symlinks=True); result = []
        subprocess.run(['git', 'config', 'remote.origin.url', '../one.git'], cwd=home + '/r', env=env, check=True)
        for args in setup: subprocess.run(['git', *args], cwd=home + '/r', env=env, capture_output=True)
        for args in commands:
            p = subprocess.run([prog, *args], cwd=home + '/r', env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=120)
            result.append((p.returncode, *[x.replace(home.encode(), b'TOP') for x in (p.stdout, p.stderr)]))
        got.append((result, snapshot(home))); shutil.rmtree(home)
    return got
passed = failed = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as pool:
    for (_, commands, label), (want, have) in zip(cases, pool.map(run, enumerate(cases))):
        if want == have: passed += 1; continue
        failed += 1; print('FAIL', label)
        for args, one, two in zip(commands, want[0], have[0]):
            for name, a, b in zip(('status', 'stdout', 'stderr'), one, two):
                if a != b: print(f'  {" ".join(args)}: {name}\n    git  {a!r:.500}\n    ngit {b!r:.500}')
        changed = sorted(k for k in {**want[1], **have[1]} if want[1].get(k) != have[1].get(k))
        for k in changed[:4]: print(f'  {k}\n    git  {want[1].get(k)!r:.300}\n    ngit {have[1].get(k)!r:.300}')
shutil.rmtree(tmp)
print(f'everyday-options: {passed} passed, {failed} failed')
sys.exit(failed != 0)
PY
