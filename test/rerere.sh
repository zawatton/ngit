#!/bin/sh
# Compare recorded conflict resolutions (rerere) of git and ngit.  Each case
# is a list of steps; after each the output, history, index, work tree,
# MERGE_RR and rr-cache must agree.  NGIT_RERERE_FILTER picks cases;
# NGIT_RERERE_FULL=1 runs every combination instead of a sample.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/rerere.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" "${NGIT_RERERE_FILTER:-}" <<'P'
import os, re, shutil, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor
ngit, top, only = sys.argv[1:4]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_PAGER='cat', GIT_EDITOR=':', GIT_AUTHOR_NAME='A U', GIT_AUTHOR_EMAIL='a@e',
           GIT_COMMITTER_NAME='Com Mitter', GIT_COMMITTER_EMAIL='c@e', GIT_COMMITTER_DATE='1700009999 +0900', GIT_AUTHOR_DATE='1700000000 -0330')
r = top + '/r'; os.makedirs(r + '/sub')
def git(*a):
    p = subprocess.run(['git', *a], cwd=r, env=env, capture_output=True); assert p.returncode == 0, (a, p.stderr); return p.stdout
def write(name, data): open(f'{r}/{name}', 'wb').write(data if isinstance(data, bytes) else data.encode())
def branch(name, start, files, gone=()):
    git('checkout', '-q', '-b', name, start)
    for f, data in files.items(): write(f, data)
    for f in gone: git('rm', '-q', f)
    git('add', '-A'); git('commit', '-q', '-m', name + ' work')
L = [f'line {i}\n' for i in range(1, 31)]
def lines(**k): return ''.join(k.get('l%d' % i, x) for i, x in enumerate(L, 1))
U = '\u65e5\u672c.txt'
base = {'f': lines(), 'g': 'one\ntwo\nthree\n', 'sub/h': lines(), U: 'a\nb\nc\n', 'tail': 'x\ny', 'wide': 'a\nb\nc\n', 'bin': bytes(range(256)), 'same1': 'a\nb\nc\n', 'same2': 'a\nb\nc\n', 'gone': 'a\nb\n', 'crlf': b'a\r\nb\r\nc\r\n', 'other': 'o\n',
        '.gitattributes': 'wide conflict-marker-size=12\nuni merge=union\nnomerge -merge\n', 'uni': 'a\n', 'nomerge': 'a\n', 'nul': b'a\n' * 5000 + b'x\0y\nb\nc\n'}
git('init', '-q', '-b', 'main')
os.makedirs(r + '/.git/info', exist_ok=True)
for f, data in base.items(): write(f, data)
os.symlink('f', r + '/link'); git('add', '-A'); git('commit', '-q', '-m', 'base'); git('tag', 'base')
branch('ours', 'base', {'f': lines(l3='ours three\n')}); branch('theirs', 'base', {'f': lines(l3='theirs three\n')}); branch('next', 'theirs', {'f': lines(l3='theirs three\n', l25='twenty-five\n'), 'other': 'p\n'})
branch('ours-far', 'base', {'f': 'top\n' + lines(l3='ours three\n', l20='twenty\n')}); branch('ours-near', 'base', {'f': lines(l3='ours three\n', l1='first\n')})
branch('two-ours', 'base', {'f': lines(l3='ours three\n', l15='ours fifteen\n'), 'g': 'one\nours\nthree\n', 'sub/h': lines(l9='ours\n')})
branch('two-theirs', 'base', {'f': lines(l3='theirs three\n', l15='theirs fifteen\n'), 'g': 'one\ntheirs\nthree\n', 'sub/h': lines(l9='theirs\n')})
side = lambda w: {U: f'a\n{w}\nc\n', 'tail': f'x\n{w}', 'wide': f'a\n<<<<<<< {w}\n=======\nc\n', 'bin': bytes([len(w)]) + bytes(range(256)), 'same1': f'a\n{w}\nc\n', 'same2': f'a\n{w}\nc\n', 'crlf': f'a\r\n{w}\r\nc\r\n', 'new': f'{w}\n', 'uni': f'a\n{w}\n', 'nomerge': f'{w}\n', 'nul': b'a\n' * 5000 + b'x\0y\n' + w.encode() + b'\nc\n'}
branch('odd-ours', 'base', dict(side('ours'), gone='a\nc\n')); os.remove(r + '/link'); os.symlink('g', r + '/link'); git('add', '-A'); git('commit', '-q', '--amend', '--no-edit')
branch('odd-theirs', 'base', side('theirs'), ['gone']); os.remove(r + '/link'); os.symlink('tail', r + '/link'); git('add', '-A'); git('commit', '-q', '--amend', '--no-edit')
marked = 'a\n<<<<<<< x\n1\n=======\n2\n>>>>>>> y\n'
branch('nest-ours', 'base', {'g': marked + 'ours\n'}); branch('nest-theirs', 'base', {'g': marked + 'theirs\n'}); branch('lone-ours', 'base', {'g': 'one\n<<<<<<< lone\nours\n'}); branch('lone-theirs', 'base', {'g': 'one\n=======\ntheirs\n'})
branch('series', 'theirs', {'g': 'one\ntheirs\nthree\n'}); branch('s-ours', 'ours', {'g': 'one\nours\nthree\n'})
git('checkout', '-q', 'main')
for name, rng in {'m1': ('-1', 'theirs'), 'm2': ('base..series',)}.items(): open(f'{top}/{name}', 'wb').write(git('format-patch', '--stdout', *rng))
open(top + '/d1', 'wb').write(git('diff', '--full-index', 'base', 'theirs')); open(top + '/d2', 'wb').write(git('diff', '--full-index', 'base', 'two-theirs'))
cases = []
def add(name, start, *steps): cases.append((name, start, [('cmd',) + tuple(s.split()) if isinstance(s, str) else s for s in steps]))
def sh(text): return ('sh', text)
def mix(*files): return sh(''.join(f"sed -i -E '/^([<|=>])\\1{{6}}/d' '{f}'; " for f in files) + 'git add -A')
def own(*files): return sh(''.join(f"sed -i -E '/^<<<<<<</d; /^=======/,/^>>>>>>>/d' '{f}'; " for f in files) + 'git add -A')
on = ('sh', 'git config rerere.enabled true'); auto = ('sh', 'git config rerere.autoupdate true'); old = ('sh', 'mkdir .git/rr-cache'); off = ('sh', 'mkdir .git/rr-cache; git config rerere.enabled false')
def back(b): return sh(f'git reset -q --hard {b}; git clean -fdq')
ops = {'merge': ('ours', 'merge theirs', 'commit -q --no-edit', 'merge --abort'), 'merge squash': ('ours', 'merge --squash theirs', 'commit -q --no-edit', 'reset -q --hard'), 'continue': ('ours', 'merge theirs', 'merge --continue', 'reset --merge'),
       'pick': ('ours', 'cherry-pick theirs', 'cherry-pick --continue', 'cherry-pick --abort'), 'picks': ('s-ours', 'cherry-pick base..series', 'cherry-pick --continue', 'cherry-pick --skip'), 'pick -n': ('ours', 'cherry-pick -n theirs', 'commit -q -m x', 'reset -q --hard'), 'pick quit': ('ours', 'cherry-pick theirs', 'commit -q --no-edit', 'cherry-pick --quit'),
       'revert': ('next', 'revert --no-edit theirs', 'revert --continue', 'revert --abort'), 'rebase': ('ours', 'rebase theirs', 'rebase --continue', 'rebase --abort'), 'rebases': ('s-ours', 'rebase series', 'rebase --continue', 'rebase --skip'),
       'am': ('ours', 'am -3 ../m1', 'am --continue', 'am --abort'), 'ams': ('s-ours', 'am -3 ../m2', 'am --continue', 'am --skip'), 'am quit': ('ours', 'am -3 ../m1', 'am --resolved', 'am --quit'), 'apply': ('ours', 'apply -3 ../d1', 'commit -q -m x', 'reset -q --hard'), 'apply -q': ('ours', 'apply -q -3 ../d1', 'commit -q -m x', 'checkout -q -f')}
for how, conf in {'on': [on], 'auto': [on, auto], 'dir': [old], 'off': [off], 'none': []}.items():
    for name, (start, op, done, stop) in ops.items():
        add(f'{how} {name} twice', start, *conf, op, mix('f'), done, mix('g'), done, back(start), op, 'rerere', 'rerere status', 'rerere remaining', done, stop)
        add(f'{how} {name} stop', start, *conf, op, 'rerere status', stop, 'rerere status', op, own('f'), stop, op)
for name, (start, op, done, stop) in ops.items():
    if 'apply' in name: continue
    for o in ('--rerere-autoupdate', '--no-rerere-autoupdate'):
        for how, conf in {'on': [on], 'auto': [on, auto], 'none': []}.items():
            w = op.split(); w.insert(1, o); add(f'{how} {name} {o}', start, *conf, op, mix('f'), done, mix('g'), done, back(start), ' '.join(w), done, mix('g'), done, stop)
            add(f'{how} {name} {o} first', start, *conf, ' '.join(w), 'rerere status', mix('f'), done, mix('g'), done, back(start), ' '.join(w), stop)
    if len(done.split()) == 2:
        for o in ('--rerere-autoupdate', '--no-rerere-autoupdate'): add(f'control {name} {o}', start, on, op, mix('f'), done + ' ' + o, stop + ' ' + o)
stash = sh('git show two-theirs:f > f; git show two-theirs:g > g; echo new > untracked')
for how, conf in {'on': [on], 'auto': [on, auto], 'none': []}.items():
    for o in ('', ' --index', ' -q'):
        add(f'{how} stash{o}', 'base', *conf, stash, 'stash push -q -u', sh('git checkout -q -B work two-ours'), 'stash apply' + o, mix('f', 'g'), 'commit -q -m x', back('two-ours'), 'stash pop' + o, 'rerere status')
add('stash dirty', 'base', on, stash, 'stash push -q', sh('git checkout -q -B work two-ours; echo x >> f'), 'stash apply', 'rerere status')
add('apply cached', 'ours', on, 'apply -3 --cached ../d1', 'rerere'); add('apply two', 'two-ours', on, 'apply -3 ../d2', mix('f', 'g', 'sub/h'), 'rerere', back('two-ours'), 'apply -3 ../d2'); add('apply auto two', 'two-ours', on, 'apply -3 ../d2', mix('f', 'g'), 'rerere', back('two-ours'), auto, 'apply -3 ../d2', 'rerere status', 'status')
# Where a recorded resolution does and does not fit.
for second in ('ours-far', 'ours-near', 'two-ours', 'theirs'):
    for other in ('next', 'two-theirs', 'ours'):
        for style in ('merge', 'diff3', 'zdiff3'):
            for res in (mix('f'), own('f'), sh('printf "all\\nnew\\n" > f; git add f'), sh('sed -i -E "/^[<=>]{7}/d; s/line 6/six/" f; git add f')):
                add(f'again {second} {other} {style} {res[1][:40]}', 'ours', on, sh('git config merge.conflictstyle ' + style), 'merge theirs', res, 'commit -q -m m', sh(f'git checkout -q -B work {second}'), 'merge ' + other, 'rerere diff', 'rerere status', 'rerere remaining', mix('f', 'g', 'sub/h'), 'commit -q -m m', back(second), 'merge ' + other)
odd = [U, 'tail', 'wide', 'same1', 'same2', 'crlf', 'new', 'nul']
for c in ([on], [on, auto], [on, sh('git config merge.conflictstyle diff3')], [on, sh('git config core.autocrlf input')]):
    k = ' '.join(x[1][11:] for x in c)
    add('odd ' + k, 'odd-ours', *c, 'merge odd-theirs', 'rerere diff', 'rerere remaining', 'rerere', mix(*odd), 'rerere', 'commit -q -m m', back('odd-ours'), 'merge odd-theirs', 'rerere remaining', 'rerere diff')
    add('variants ' + k, 'odd-ours', *c, 'merge odd-theirs', mix('same1'), own('same2'), 'rerere', 'commit -q -m m', back('odd-ours'), 'merge odd-theirs', 'rerere forget same1', 'rerere forget same2', 'rerere diff', 'rerere')
    add('swapped ' + k, 'odd-ours', *c, 'merge odd-theirs', mix(*odd), 'commit -q -m m', sh('git checkout -q -B work odd-theirs'), 'merge odd-ours')
for a, b in (('nest-ours', 'nest-theirs'), ('lone-ours', 'lone-theirs'), ('lone-theirs', 'lone-ours')): add(f'markers {a}', a, on, 'merge ' + b, 'rerere', 'rerere diff', own('g'), 'rerere', 'commit -q -m m', back(a), 'merge ' + b)
# The command in every state of a merge.
verbs = ('rerere', 'rerere --rerere-autoupdate', 'rerere --no-rerere-autoupdate', 'rerere --rerere', 'rerere --no-rer', 'rerere status', 'rerere remaining', 'rerere diff', 'rerere clear', 'rerere gc', 'rerere forget', 'rerere forget f', 'rerere forget g f', 'rerere forget .', 'rerere forget nope', 'rerere forget sub', 'rerere forget *', 'rerere forget -- f', 'rerere status extra', 'rerere odd', 'rerere -h', 'rerere --odd', 'rerere -x', 'rerere --no-no-rerere-autoupdate', 'rerere --rerere-autoupdate=1')
states = {'idle': [], 'conflict': ['merge two-theirs'], 'resolved': ['merge two-theirs', mix('f')], 'partly': ['merge two-theirs', sh('sed -i "/^[<=>]/d" f; git rm -q --cached g; rm g')], 'replayed': ['merge two-theirs', mix('f', 'g', 'sub/h'), 'commit -q -m m', back('two-ours'), 'merge two-theirs'],
          'staged': ['merge two-theirs', mix('f', 'g', 'sub/h'), 'commit -q -m m', back('two-ours'), 'merge two-theirs', sh('git add -A')], 'done': ['merge two-theirs', mix('f', 'g', 'sub/h'), 'commit -q -m m'], 'missing': ['merge two-theirs', sh('rm f')], 'directory': ['merge two-theirs', sh('rm f; mkdir f')], 'no preimage': ['merge two-theirs', sh('rm .git/rr-cache/*/preimage')],
          'no cache': ['merge two-theirs', sh('rm -r .git/rr-cache')], 'no postimage': ['merge two-theirs', mix('f', 'g', 'sub/h'), 'commit -q -m m', sh('rm .git/rr-cache/*/postimage'), back('two-ours'), 'merge two-theirs'], 'broken': ['merge two-theirs', sh('sed -i "/^=======/d" f')], 'locked': ['merge two-theirs', sh('touch .git/MERGE_RR.lock')], 'index locked': ['merge two-theirs', mix('f', 'g', 'sub/h'), 'commit -q -m m', back('two-ours'), 'merge two-theirs', sh('git checkout -q -m f g; touch .git/index.lock')],
          'corrupt': [sh('echo junk > .git/MERGE_RR')], 'corrupt hash': [sh('printf "0123456789012345678901234567890123456789 f\\0" > .git/MERGE_RR')], 'empty file': ['merge two-theirs', sh(': > f; git add f')]}
for c in ('-n', '-x', '-m 1', '-x --rerere-autoupdate', '-n -x'):
    for v in ('cherry-pick', 'revert'):
        for x in ('--continue', '--abort', '--skip', '--quit'):
            if v + c != 'revert-x' and not (v == 'revert' and 'x' in c): add(f'control {v} {c} {x}', 'ours', on, 'cherry-pick theirs', f'{v} {c} {x}')
for v in ('merge --abort -q', 'merge --continue theirs', 'merge --abort --continue', 'merge --continue', 'merge --abort', 'rebase --continue theirs', 'rebase --skip --no-verify'): add('control ' + v, 'ours', on, ('rebase' if 'rebase' in v else 'merge') + ' theirs', v)
add('fetch head', 'ours', on, sh('git fetch -q . theirs'), 'merge FETCH_HEAD'); add('fetch head squash', 'ours', on, sh('git fetch -q . theirs'), 'merge --squash FETCH_HEAD')
for p in ('. theirs', '../r theirs', '../r', '../r refs/tags/t', '../r theirs:refs/heads/z', '. refs/odd/x'):
    for c in ('', 'git config merge.suppressDest "w*"', 'git config merge.log true', 'git config merge.log 1', 'git config merge.log no', 'git config merge.suppressDest ""; git checkout -q -B main', 'git checkout -q --detach'):
        add(f'pull {p} {c}', 'ours-far', on, sh('git tag t theirs; git update-ref refs/odd/x theirs'), sh(c or ':'), 'pull -q --no-rebase ' + p, mix('f'), 'commit -q --no-edit'); add(f'fetch {p} {c}', 'ours-near', sh('git tag t next; git update-ref refs/odd/x next'), sh(c or ':'), sh('git fetch -q ' + p), 'merge -q FETCH_HEAD')
for s, before in states.items():
    for v in verbs:
        for how, conf in {'on': [on], 'none': []}.items():
            if how == 'none' and s not in ('idle', 'conflict'): continue
            add(f'state {s} {how} {v}', 'two-ours', *conf, *before, v, 'rerere status', 'rerere')
for v in ('rerere status', 'rerere diff', 'rerere forget h', 'rerere forget .', 'rerere remaining', 'rerere'): add('below ' + v, 'two-ours', on, *states['replayed'], ('in',) + tuple(v.split()), 'rerere status')
add('outside', 'base', ('out', 'rerere')); add('worktree', 'two-ours', on, sh('git worktree add -q ../w -b w two-ours'), ('w', 'merge', 'two-theirs'), ('w', 'rerere', 'diff'), ('w', 'rerere', 'status'), 'rerere status', ('w', 'merge', '--abort'))
age = lambda days, what: sh(f'touch -d "{days} days ago" .git/rr-cache/*/{what}')
for c in ([], ['gc.rerereresolved 5'], ['gc.rerereunresolved 5'], ['gc.rerereresolved now', 'gc.rerereunresolved now'], ['gc.rerereresolved never'], ['gc.rerereresolved 3.days.ago']):
    for s in ('replayed', 'conflict', 'done', 'no postimage'):
        for d in (1, 10, 20, 70): add(f'gc {c} {s} {d}', 'two-ours', on, *[sh('git config ' + x) for x in c], *states[s], age(d, '*'), 'rerere gc', 'rerere status', 'rerere')
add('gc command', 'two-ours', on, *states['conflict'], age(20, 'pre*'), 'gc -q'); add('gc command idle', 'base', on, 'gc -q'); add('gc command none', 'base', 'gc -q')
add('commit', 'base', on, sh('echo x >> f; git add f'), 'commit -q -m x', 'commit -q --amend -m y'); add('commit off', 'base', sh('echo x >> f; git add f; echo stale > .git/MERGE_RR'), 'commit -q -m x', 'checkout -q ours', 'rerere status'); add('commit hook', 'ours', on, 'merge theirs', mix('f'), sh('mkdir -p .git/hooks; printf "#!/bin/sh\\nls .git/rr-cache/*\\n" > .git/hooks/post-commit; chmod +x .git/hooks/post-commit'), 'commit -q -m m')
add('merge clean', 'next', on, 'merge --no-edit ours-far', 'merge --abort'); add('merge dirty', 'ours', on, sh('echo x >> f'), 'merge theirs', 'cherry-pick theirs', 'am -3 ../m1'); add('merge untracked', 'base', on, sh('echo x > new'), 'cherry-pick odd-ours'); add('pull', 'ours', on, 'pull -q --no-rebase . theirs', mix('f'), 'commit -q -m m', back('ours'), 'pull -q --no-rebase . theirs')
add('bad bool', 'ours', sh('git config rerere.enabled maybe'), 'rerere', 'merge theirs'); add('bad auto', 'ours', on, sh('git config rerere.autoupdate maybe'), 'rerere', 'merge theirs')
add('executable', 'ours', on, 'merge theirs', mix('f'), 'commit -q -m m', back('ours'), sh('chmod +x f; git commit -qam x'), 'merge theirs'); add('ignored', 'ours', on, auto, 'merge theirs', mix('f'), 'commit -q -m m', back('ours'), sh('echo f > .git/info/exclude'), 'merge theirs'); add('checkout drops', 'ours', on, 'merge theirs', 'checkout -q -f next', 'rerere status')
if only: cases = [c for c in cases if re.search(only, c[0])]
elif not os.environ.get('NGIT_RERERE_FULL'): cases = [c for i, c in enumerate(cases) if i % 4 == 0 or not re.match('again |state |gc |pull |fetch ', c[0])]
def result(program, i, tag):
    name, start, steps = cases[i]; d = f'{top}/{tag}{i}'; shutil.copytree(r, d + '/r', symlinks=True); seen = []; w = d + '/r'
    for f in ('m1', 'm2', 'd1', 'd2'): os.symlink(f'{top}/{f}', f'{d}/{f}')
    def g(*a): return subprocess.run(['git', *a], cwd=w, env=env, capture_output=True).stdout
    g('checkout', '-q', '-B', 'work', start); began = time.time()
    for step in steps:
        if step[0] == 'sh': subprocess.run(step[1], shell=True, cwd=w, env=env, capture_output=True); continue
        cwd = {'cmd': w, 'in': w + '/sub', 'out': d, 'w': d + '/w'}[step[0]]
        p = subprocess.run([program, *step[1:]], cwd=cwd, env=dict(env, GIT_CEILING_DIRECTORIES=d + '/..'), capture_output=True, stdin=subprocess.DEVNULL)
        tree, state, cache = {}, {}, {}
        for base, dirs, files in os.walk(w):
            if '.git' in dirs: dirs.remove('.git')
            for f in files:
                p1 = f'{base}/{f}'; tree[os.path.relpath(p1, w)] = os.readlink(p1) if os.path.islink(p1) else (os.stat(p1).st_mode, open(p1, 'rb').read())
        for base, dirs, files in os.walk(w + '/.git/rr-cache'):
            cache[os.path.relpath(base, w)] = None
            for f in files: p1 = f'{base}/{f}'; cache[os.path.relpath(p1, w)] = (os.stat(p1).st_mode, os.stat(p1).st_mtime > began - 3600, open(p1, 'rb').read())
        for f in ('MERGE_RR', 'MERGE_RR.lock', 'index.lock', 'MERGE_MSG', 'MERGE_HEAD', 'sequencer/opts', 'sequencer/todo', 'rebase-merge/allow_rerere_autoupdate', 'rebase-apply/rerere-autoupdate', 'worktrees/w/MERGE_RR'):
            p1 = f'{w}/.git/{f}'; state[f] = open(p1, 'rb').read() if os.path.exists(p1) else None
        fix = lambda x: x.replace(d.encode(), b'TOP')
        seen.append((step, p.returncode, fix(p.stdout), fix(p.stderr), fix(g('log', '-3', '--format=%T%n%an %ad%n%B', '--date=raw')), g('reflog', '-3', '--format=%gs'), g('ls-files', '-s'), g('ls-files', '--resolve-undo'), g('status', '--porcelain'), tree, state, cache))
    shutil.rmtree(d); return seen
names = ('step', 'rc', 'out', 'err', 'log', 'reflog', 'index', 'undo', 'status', 'tree', 'state', 'cache')
def compare(i):
    a, b = result('git', i, 'g'), result(ngit, i, 'n'); return None if a == b else (a, b)
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, range(len(cases))))
bad = 0
for case, pair in zip(cases, found):
    if not pair: continue
    step = next((x, y) for x, y in zip(*pair) if x != y); bad += 1
    print('FAIL', case[0], '@', ' '.join(step[0][0]))
    for what, x, y in zip(names, *step):
        if isinstance(x, dict): x, y = [{k: v for k, v in p.items() if q.get(k, 0) != v} for p, q in ((x, y), (y, x))]
        if x != y: print(f'    {what}\n      git  {str(x)[:500]}\n      ngit {str(y)[:500]}')
print(f'rerere: {len(cases) - bad} passed, {bad} failed'); sys.exit(bad != 0)
P
