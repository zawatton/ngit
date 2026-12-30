#!/bin/sh
# Compare low-level merge drivers (merge-ll.c) of git and ngit: the merge
# attribute, merge.default, merge.<name>.driver and .recursive, the built-in
# text, union and binary drivers, and every command that merges contents.
# Output, exit status, index, work tree and repository state must agree.
# NGIT_MERGE_DRIVER_FILTER picks cases by substring.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/merge-driver.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" "${NGIT_MERGE_DRIVER_FILTER:-}" <<'P'
import os, shutil, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top, only = sys.argv[1:4]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_PAGER='cat', GIT_EDITOR=':',
           GIT_AUTHOR_NAME='A U', GIT_AUTHOR_EMAIL='a@e', GIT_COMMITTER_NAME='C M', GIT_COMMITTER_EMAIL='c@e',
           GIT_COMMITTER_DATE='1700009999 +0900', GIT_AUTHOR_DATE='1700000000 -0330')
tpl = top + '/tpl'; os.makedirs(tpl + '/sub')
def git(*a, cwd=tpl):
    p = subprocess.run(['git', *a], cwd=cwd, env=env, capture_output=True); assert p.returncode == 0, (a, p.stderr); return p.stdout
def write(name, data): open(f'{tpl}/{name}', 'wb').write(data if isinstance(data, bytes) else data.encode())
def commit(name, files, start=None, parents=()):
    if start: git('checkout', '-q', '-B', name, start)
    for f, data in files.items(): write(f, data)
    git('add', '-A'); git('commit', '-q', '-m', name)
# The driver records its arguments, cwd, GIT_PREFIX and the mode of %A, then
# writes DRV_TEXT (default "merged") to %A and exits with DRV_RC.
drv = top + '/drv'
open(drv, 'w').write('''#!/bin/sh
printf 'driver:' ; for a in "$@"; do printf ' [%s]' "$a"; done | sed 's/\\.merge_file_....../TMP/g'; echo
echo "cwd=$(if [ -d .git ]; then echo top; else basename "$(pwd)"; fi) prefix=${GIT_PREFIX-unset} mode=$(stat -c %a "$2" 2>/dev/null)"
echo "driver stderr" >&2
if [ -z "$6" ] && [ -n "${DRV_RR-}" ]; then printf 'replayed\n' > "$2"; exit $DRV_RR; fi
case "${DRV_ACT-}" in markers) printf 'a\n<<<<<<< x\nours\n=======\ntheirs\n>>>>>>> y\n' > "$2" ;; rm) rm -f "$2" ;; kill) kill -9 $$ ;; keep) ;; *) printf '%s\\n' "${DRV_TEXT:-merged}" > "$2" ;; esac
exit ${DRV_RC:-0}
''')
os.chmod(drv, 0o755)
L = ''.join(f'line {i}\n' for i in range(1, 21))
def ln(**k): return ''.join(k.get('l%d' % i, f'line {i}\n') for i in range(1, 21))
q = "it's!"
base = {'f': ln(), 'g': 'one\ntwo\nthree\n', 'sub/h': ln(), 'bin': b'\0' + bytes(range(1, 200)), 'p': '1\n}\n2\n', q: 'a\n', 'other': 'o\n'}
git('init', '-q', '-b', 'main')
os.makedirs(tpl + '/.git/info', exist_ok=True)
for f, data in base.items(): write(f, data)
git('add', '-A'); git('commit', '-q', '-m', 'base'); git('tag', 'base')
sides = lambda w: {'f': ln(l3=f'{w} three\n'), 'g': f'one\n{w}\nthree\n', 'sub/h': ln(l9=f'{w}\n'), 'bin': b'\0' + w.encode(), 'p': f'{w}a\n}}\n{w}b\n', q: f'{w}\n'}
commit('side', sides('side'), 'base'); commit('main', sides('main'), 'main')
commit('lone', {'other': 'p\n', 'f': ln(l3='side three\n')}, 'base')
# Criss-cross history: two merge bases whose f conflicts.
commit('a1', {'f': ln(l5='a1\n')}, 'base'); commit('b1', {'f': ln(l5='b1\n')}, 'base')
git('checkout', '-q', '-B', 'A', 'a1'); subprocess.run(['git', 'merge', '-q', 'b1'], cwd=tpl, env=env, capture_output=True)
write('f', ln(l5='A\n')); git('add', '-A'); git('commit', '-q', '-m', 'A')
git('checkout', '-q', '-B', 'B', 'b1'); subprocess.run(['git', 'merge', '-q', 'a1'], cwd=tpl, env=env, capture_output=True)
write('f', ln(l5='B\n')); git('add', '-A'); git('commit', '-q', '-m', 'B')
commit('A2', {'f': ln(l5='A\n', l15='A2\n')}, 'A'); commit('B2', {'f': ln(l5='B\n', l17='B2\n')}, 'B')
git('checkout', '-q', 'main')
commit('gonly', {'g': 'one\nside\nthree\n', 'bin': b'\0side'}, 'base'); git('checkout', '-q', 'main')
open(top + '/m1', 'wb').write(git('format-patch', '--stdout', '-1', 'gonly'))
open(top + '/d1', 'wb').write(git('diff', '--full-index', '--binary', 'base', 'gonly'))

drivers = {'ok': {}, 'conflict': {'DRV_RC': '1'}, 'rc128': {'DRV_RC': '128'}, 'error': {'DRV_RC': '129'}, 'rc200': {'DRV_RC': '200'},
           'kill': {'DRV_ACT': 'kill'}, 'rm': {'DRV_ACT': 'rm'}, 'keep': {'DRV_ACT': 'keep'}}
cmds = {'merge': ['merge side'], 'merge sub': [('sub', 'merge side')], 'pick': ['cherry-pick side'], 'revert': ['revert --no-edit side'],
        'rebase': ['rebase side'], 'am': ['am -3 ../m1'], 'apply': ['apply -3 ../d1'], 'apply union': ['apply -3 --union ../d1'],
        'stash': [('', 'SH printf "stash\\n" > g; git stash -q; git checkout -q side'), 'stash pop'],
        'checkout -m': [('', 'SH git -c merge.my.driver=false merge -q side >/dev/null 2>&1; true'), 'checkout -m -- g f', 'checkout --conflict=diff3 -- g'],
        'switch -m': [('', 'SH printf "local\\n" > g'), 'checkout -m side']}
rerere = [('', 'SH git config rerere.enabled true; DRV_RC=1 DRV_ACT=markers git merge -q side >/dev/null 2>&1; printf "fixed\\n" > g; git add -A; git commit -q --no-edit; git reset -q --hard HEAD~1'), 'merge side', 'rerere status', 'rerere diff']
cases = []
def add(name, attrs, config, steps, extra=None):
    cases.append((name, attrs, config, steps, extra or {}))
my = ['merge.my.driver=%s %%O %%A %%B %%L %%P %%S %%X %%Y %%%% %%Z' % drv]
for c, steps in cmds.items():
    for d, e in drivers.items():
        if c != 'merge' and d in ('rc128', 'rc200', 'keep'): continue
        add(f'{c} / {d}', 'g merge=my\n', my, steps, e)
for c in ('merge', 'pick', 'am', 'apply', 'checkout -m'):
    add(f'{c} / union', 'g merge=union\nf merge=union\n', [], cmds[c])
    add(f'{c} / binary attr', 'g merge=binary\nf -merge\n', [], cmds[c])
    add(f'{c} / text on binary', 'bin merge\n', [], cmds[c])
    add(f'{c} / named text on binary', 'bin merge=text\n', [], cmds[c])
    add(f'{c} / union on binary', 'bin merge=union\n', [], cmds[c])
    add(f'{c} / binary', '', [], cmds[c])
    add(f'{c} / zealous', '', [], cmds[c])
    add(f'{c} / marker size', 'g conflict-marker-size=3 merge=my\nf conflict-marker-size=12\n', my, cmds[c], {'DRV_RC': '1', 'DRV_ACT': 'keep'})
for rr in ('0', '1', '129'):
    add(f'rerere / replay {rr}', 'g merge=my\n', my, rerere, {'DRV_RC': '1', 'DRV_ACT': 'markers', 'DRV_RR': rr})
add('rerere / replay text', '', [], rerere)
add('merge / default', '', ['merge.default=my'] + my, cmds['merge'])
add('merge / default with attr', 'g merge\n', ['merge.default=my'] + my, cmds['merge'])
add('merge / default binary', '', ['merge.default=binary'], cmds['merge'])
add('merge / default unknown', '', ['merge.default=nosuch'], cmds['merge'])
add('merge / unknown driver', 'g merge=nosuch\n', [], cmds['merge'])
add('merge / no command line', 'g merge=my\n', ['merge.my.name=mine'], cmds['merge'])
add('merge / other variable', 'g merge=my\n', ['merge.my.foo=bar'], cmds['merge'])
add('merge / user text', 'g merge=text\n', ['merge.text.driver=%s %%A' % drv], cmds['merge'])
add('merge / missing program', 'g merge=my\n', ['merge.my.driver=nonexistent-merge-program'], cmds['merge'])
add('merge / shell syntax', 'g merge=my\n', ['merge.my.driver=echo shell && cp %B %A'], cmds['merge'])
add('merge / quoted path', f'{q} merge=my\n', my, cmds['merge'])
add('merge / stdout order', 'g merge=my\nf merge=my\nsub/h merge=my\n', my, cmds['merge'])
for r in ('', 'binary', 'text', 'union', 'my', 'nosuch'):
    conf = ['merge.my.driver=%s %%O %%A %%B %%L %%S %%X %%Y' % drv] + ([f'merge.my.recursive={r}'] if r else [])
    add(f'criss-cross / recursive {r or "unset"}', 'f merge=my\n', conf, [('', 'SH git checkout -q B2'), 'merge A2'], {'DRV_RC': '1', 'DRV_ACT': 'keep'})
add('criss-cross / text', '', [], [('', 'SH git checkout -q B2'), 'merge A2'])
add('criss-cross / binary', 'f merge=binary\n', [], [('', 'SH git checkout -q B2'), 'merge A2'])
add('lone / driver ok', 'f merge=my\n', my, [('', 'SH git checkout -q lone'), 'merge main'])

def run(case, kind):
    name, attrs, config, steps, extra = case
    d = f'{top}/{abs(hash(name))}-{kind}'
    shutil.copytree(tpl, d, symlinks=True)
    open(d + '/.git/info/attributes', 'w').write(attrs)
    subprocess.run(['git', 'update-index', '-q', '--refresh'], cwd=d, env=env)
    for c in config:
        k, v = c.split('=', 1); subprocess.run(['git', 'config', k, v], cwd=d, env=env, check=True)
    e = dict(env, **extra)
    log = []
    for step in steps:
        cwd, cmd, more = (step + ({},))[:3] if isinstance(step, tuple) else ('', step, {})
        if 'HEAD' in more: subprocess.run(['git', 'reset', '-q', '--hard', more['HEAD']], cwd=d, env=env)
        if cmd.startswith('SH '):
            p = subprocess.run(['sh', '-c', cmd[3:]], cwd=d, env=env, capture_output=True); continue
        prog = 'git' if kind == 'git' else ngit
        p = subprocess.run([prog, *cmd.split()], cwd=os.path.join(d, cwd), env=e, capture_output=True, timeout=120)
        o = p.stdout.decode(errors='replace').replace(d, 'D'); r = p.stderr.decode(errors='replace').replace(d, 'D')
        log.append(f'$ {cmd}\nrc={p.returncode}\n--stdout\n{o}--stderr\n{r}')
    st = lambda *a: subprocess.run(['git', *a], cwd=d, env=env, capture_output=True).stdout.decode(errors='replace')
    files = ''.join(f'== {f}\n' + (open(f'{d}/{f}', 'rb').read().decode(errors='replace') if os.path.exists(f'{d}/{f}') else '<missing>\n')
                    for f in ['f', 'g', 'sub/h', 'p', q, 'bin'])
    state = [x for x in ('MERGE_HEAD', 'CHERRY_PICK_HEAD', 'REVERT_HEAD', 'REBASE_HEAD', 'rebase-merge', 'rebase-apply', 'MERGE_RR') if os.path.exists(f'{d}/.git/{x}')]
    rb = ''.join(f'-- {x}\n' + open(f'{d}/.git/rebase-merge/{x}').read() for x in ('done', 'git-rebase-todo') if os.path.exists(f'{d}/.git/rebase-merge/{x}'))
    temps = [x for x in os.listdir(d) if x.startswith('.merge_file_')]
    return '\n'.join(log) + '\n' + st('ls-files', '-s') + st('status', '--porcelain') + st('rev-parse', 'HEAD') + st('stash', 'list') + files + f'state={state}\n{rb}temps={temps}\n'

def one(case):
    if only and only not in case[0]: return case[0], None
    return case[0], (run(case, 'git'), run(case, 'ngit'))
passed = failed = 0
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as ex:
    for name, res in ex.map(one, cases):
        if res is None: continue
        if res[0] == res[1]: passed += 1
        else:
            failed += 1
            import difflib
            print(f'FAIL {name}'); print(''.join(list(difflib.unified_diff(res[0].splitlines(True), res[1].splitlines(True), 'git', 'ngit', n=2))[:60]))
print(f'merge-driver: {passed} passed, {failed} failed')
sys.exit(1 if failed else 0)
P
