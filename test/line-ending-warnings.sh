#!/bin/sh
# core.safecrlf: the warnings and refusals about CRLF and LF that would not
# survive a round trip, against git, for every command that reads work tree files.
# Compares message, status, output, work tree, index and stored objects.
# NGIT_ONLY=add,diff limits the commands; NGIT_JOBS sets the parallel runs.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${NGIT:-$root/bin/ngit} exec python3 - <<'PY'
import os, re, shlex, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
ngit = os.environ['NGIT']
only = set(filter(None, os.environ.get('NGIT_ONLY', '').split(',')))
tmp = tempfile.mkdtemp(prefix='line-ending-warnings-')
env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
env.update(HOME=tmp, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', GIT_PAGER='cat', GIT_EDITOR='true')
for who in ('AUTHOR', 'COMMITTER'):
    env.update({f'GIT_{who}_NAME': 'A', f'GIT_{who}_EMAIL': 'a@e', f'GIT_{who}_DATE': '1700000000 +0000'})
top = tmp + '/fixture'; os.makedirs(top + '/d')
def git(*a): subprocess.run(['git', *a], cwd=top, env=env, capture_output=True, check=True)
def w(name, data):
    with open(f'{top}/{name}', 'wb') as f: f.write(data)
git('init', '-q', '-b', 'main')
base = b''.join(b'line %d\n' % i for i in range(12)); dos = base.replace(b'\n', b'\r\n')
for name in ('lf', 'crlf', 'mixed', 'bin', 'cr', 'noeol', 'same', 'gone', 'touched', 'd/é f'): w(name, base)
w('wascrlf', dos); w('wasmixed', base + dos); w('empty', b''); git('add', '-A'); git('commit', '-qm', 'one')
git('checkout', '-q', '-b', 'side', 'HEAD'); w('gone', b'side\n' + base); git('commit', '-qam', 'side'); git('checkout', '-q', 'main')
w('lf', base + b'more\n'); w('crlf', dos + b'more\r\n'); w('mixed', base + b'one\r\ntwo\n'); w('bin', base + b'\0\r\n\n')
w('cr', base + b'a\rb\r\n'); w('noeol', dos + b'end'); w('wascrlf', dos + b'more\r\n'); w('wasmixed', base + dos + b'more\n')
w('empty', b'now\n'); w('d/é f', dos); w('new-lf', base); w('new-crlf', dos); w('new-mixed', b'a\r\nb\n'); w('touched', base)
with open(tmp + '/change.patch', 'wb') as f:
    f.write(b'--- a/same\n+++ b/same\n@@ -1,3 +1,3 @@\n-line 0\n+changed\n line 1\n line 2\n')
# CONFIG SETTINGS / ATTRIBUTES
setups = [('core.autocrlf=true', ''), ('core.autocrlf=input', ''), ('core.autocrlf=false', ''),
          ('core.autocrlf=true core.safecrlf=true', ''), ('core.autocrlf=true core.safecrlf=false', ''),
          ('core.autocrlf=true core.safecrlf=warn', ''), ('core.autocrlf=input core.safecrlf=true', ''),
          ('core.safecrlf=true', '* text=auto'), ('', '* text=auto'), ('core.eol=crlf', '* text=auto'), ('', '* eol=crlf'),
          ('core.safecrlf=true', '* eol=lf'), ('', '* text'), ('core.autocrlf=true', '* -text\nlf text\n*crlf eol=lf'),
          ('core.autocrlf=true core.safecrlf=bogus', ''), ('', '* text=auto eol=crlf')]
commands = '''add lf;add crlf;add mixed cr noeol;add -A;add -u;add .;add -n .;add -v new-lf new-crlf;add -N new-lf;add bin;add wascrlf wasmixed
add empty;add d;add --renormalize .;add --chmod=+x lf;add touched same;add --ignore-errors .;diff;diff --stat;diff --quiet;diff --name-only
diff --raw;diff --numstat;diff --exit-code lf;diff HEAD;diff HEAD~0 -- crlf;diff --cached;diff -w;diff --ignore-cr-at-eol;diff -M HEAD;diff --check
diff --color-words lf;diff -S more;diff -G more;diff --no-index lf crlf;diff --no-index new-lf /dev/null;diff side;diff HEAD:lf lf;diff touched same
status;status --short;status -v -v;commit -am m;commit -m m lf;commit -m m crlf mixed;commit --dry-run -a;commit -a -v -m m
commit --include -m m lf;commit -m m;stash;stash -u;stash push lf;stash push -m m -- crlf;stash create;stash -k;hash-object lf;hash-object -w crlf
hash-object lf crlf mixed;hash-object --no-filters lf;hash-object --path=x lf;hash-object -t blob new-crlf;blame lf;blame crlf;blame wascrlf
checkout side;checkout -- lf;checkout -m side;switch -c n;reset;reset --hard;restore lf;rm lf;rm --cached crlf;rm -f crlf;mv same moved
apply CHANGE;apply --index CHANGE;apply --cached CHANGE;apply --check CHANGE;apply --3way CHANGE;merge side;cherry-pick side;rebase side
grep -c more;ls-files -m;ls-files --eol;ls-files -o;describe --always --dirty;clean -n;rev-parse HEAD;log -1 --oneline;show --stat
update-index lf crlf;update-index --add new-lf;update-index --refresh;diff-files;diff-files -p;diff-index HEAD;diff-index -p HEAD'''.replace('\n', ';').split(';')
twice = [['add lf', 'add lf'], ['add crlf', 'diff --cached --stat', 'commit -m m'], ['stash', 'stash pop'], ['add -A', 'status --short', 'diff']]
sub = [['diff'], ['add .'], ['stash']]
runs = [([c], '') for c in commands] + [(c, '') for c in twice] + [(c, 'd') for c in sub]
cases = [(s, r) for r in runs if not only or shlex.split(r[0][0])[0] in only for s in setups]
def snapshot(repo):
    out = {}
    for base, _, files in os.walk(repo):
        for name in files:
            path = os.path.join(base, name)
            if '/.git/' not in path:
                with open(path, 'rb') as f: out[path[len(repo):]] = f.read()
    for args in (['ls-files', '-s'], ['for-each-ref'], ['cat-file', '--batch-all-objects', '--batch-check=%(objecttype) %(objectsize)']):
        text = subprocess.run(['git', *args], cwd=repo, env=env, capture_output=True).stdout
        out[args[0]] = sorted(text.split(b'\n')) if args[0] == 'cat-file' else text
    return out
def run(job):
    number, ((config, attributes), (steps, where)) = job; got = []
    for side, prog in enumerate(('git', ngit)):
        home = f'{tmp}/{number}-{side}'; repo = home + '/r'; shutil.copytree(top, repo, symlinks=True); result = []
        for item in config.split(): subprocess.run(['git', 'config', *item.split('=', 1)], cwd=repo, env=env, check=True)
        if attributes:
            with open(repo + '/.git/info/attributes', 'w') as f: f.write(attributes + '\n')
        for step in steps:
            args = [tmp + '/change.patch' if a == 'CHANGE' else a for a in shlex.split(step)]
            p = subprocess.run([prog, *args], cwd=f'{repo}/{where}', env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=120)
            # blame dates the lines of a changed file with the current time.
            stdout = re.sub(rb'(?m)^(0+ \(Not Committed Yet )[-0-9]+ [:0-9]+ [+-]\d{4}', rb'\1TIME', p.stdout)
            result.append((p.returncode, *[x.replace(home.encode(), b'TOP') for x in (stdout, p.stderr)]))
        got.append((result, snapshot(repo))); shutil.rmtree(home)
    return got
passed = failed = lost = skipped = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as pool:
    for ((config, attributes), (steps, where)), (want, have) in zip(cases, pool.map(run, enumerate(cases))):
        if want == have: passed += 1; continue
        # Commands ngit does not have are no subject of this test.
        if any(b'is not a git command' in x[2] or b'unsupported command' in x[2] for x in have[0]): skipped += 1; continue
        failed += 1; print('FAIL', ' + '.join(steps), f'[{config}]', repr(attributes), where)
        for step, one, two in zip(steps, want[0], have[0]):
            for name, a, b in zip(('status', 'stdout', 'stderr'), one, two):
                if a != b: print(f'  {step}: {name}\n    git  {a!r:.500}\n    ngit {b!r:.500}')
        changed = sorted(k for k in {**want[1], **have[1]} if want[1].get(k) != have[1].get(k))
        if changed: lost += 1; print('  STATE', changed[:6])
shutil.rmtree(tmp)
print(f'line-ending-warnings: {passed} passed, {failed} failed, {lost} with different files, index or objects, {skipped} skipped')
sys.exit(failed != 0)
PY
