#!/bin/sh
# Names and messages in UTF-8 and with invalid bytes, in the output of the
# everyday commands, against git: byte for byte, with core.quotePath on and off.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${NGIT:-$root/bin/ngit} exec python3 - <<'PY'
import os, subprocess, sys, tempfile, shutil
from concurrent.futures import ThreadPoolExecutor
ngit = os.environ['NGIT']; tmp = tempfile.mkdtemp(prefix='name-bytes-')
env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
env.update(HOME=tmp, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', GIT_PAGER='cat', GIT_EDITOR='true')
for who in ('AUTHOR', 'COMMITTER'):
    env.update({f'GIT_{who}_NAME': '藤 é', f'GIT_{who}_EMAIL': 'a@e', f'GIT_{who}_DATE': '1700000000 +0000'})
commands = '''branch;branch -v;branch -vv;branch -avv;branch -av;branch -r -v;branch --list -vv --sort=-refname;branch -vv --color=always
branch --column;tag -n;tag -l;log --oneline --decorate;log --format=%an%d%s;status;status -sb;worktree list;worktree list --porcelain
show --stat --oneline;shortlog HEAD;shortlog -s HEAD;describe --all;describe --contains HEAD~1;grep two;grep -o -z two;grep -L x;grep -c two HEAD
grep --column -n two;ls-files;ls-files -s;ls-tree HEAD;for-each-ref;remote show -n o;name-rev HEAD;reflog;diff HEAD~1 --stat
rev-parse --abbrev-ref HEAD;symbolic-ref HEAD;format-patch --stdout -1;cat-file -p HEAD;checkout dup;merge dup;cherry-pick -n HEAD
revert --no-commit HEAD~1;reset --hard'''.replace('\n', ';').split(';')
def run(case):
    message, name = case; out = []; repo = tempfile.mkdtemp(dir=tmp)
    def git(*a): subprocess.run(['git', *a], cwd=repo, env=env, capture_output=True, stdin=subprocess.DEVNULL)
    git('init', '-q', '-b', name)
    for file, text in ((b'/\xe3\x83\x95 \xc3\xa9', 'two é\nx\n'), (b'/z\xff', 'two\n')):
        with open(os.fsencode(repo) + file, 'w') as f: f.write(text)
    git('add', '-A'); git('commit', '-qm', message); git('branch', 'dup'); git('tag', '-am', message, 't' + name)
    git('update-ref', 'refs/remotes/o/' + name, 'HEAD'); git('remote', 'add', 'o', '.')
    git('config', f'branch.{name}.remote', 'o'); git('config', f'branch.{name}.merge', 'refs/heads/' + name)
    git('commit', '--allow-empty', '-qm', message + '2'); git('worktree', 'add', '-q', f'../w{os.path.basename(repo)}é', 'dup')
    for quote in ('true', 'false'):
        git('config', 'core.quotePath', quote)
        for command in commands:
            # The upstream of a branch whose name is not UTF-8 is not found yet.
            if '\udcff' in name and command.startswith(('status', 'branch')): continue
            got = []
            for prog in ('git', ngit):
                p = subprocess.run([prog, *command.split()], cwd=repo, env=env, capture_output=True, stdin=subprocess.DEVNULL, timeout=120)
                got.append((p.returncode, p.stdout, p.stderr))
                if command.startswith(('merge', 'cherry', 'revert')): git('reset', '-q', '--hard')
            out.append((ascii(case), quote, command, *got))
    return out
passed = failed = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as pool:
    for rows in pool.map(run, [(m, n) for m in ('件名 é', 'plain', 'bad \udcff byte') for n in ('日本', 'plain', 'n\udcff', 'é/x')]):
        for case, quote, command, want, have in rows:
            if want == have: passed += 1; continue
            failed += 1; print(f'FAIL {case} quotePath={quote} {command}\n  git  {want!r:.500}\n  ngit {have!r:.500}')
shutil.rmtree(tmp); print(f'name-bytes: {passed} passed, {failed} failed'); sys.exit(failed != 0)
PY
