#!/usr/bin/env python3
"""tools-peer-random.py NGIT SEED COUNT [WORKERS]: random difftool, mergetool, subtree, filter-branch cases, git against ngit.
KIND=0..3 limits to one command. SHOW=n differing cases printed, CHARS=n per case."""
import os, random, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
NGIT, SEED, COUNT = os.path.abspath(sys.argv[1]), int(sys.argv[2]), int(sys.argv[3])
WORK = int(sys.argv[4]) if len(sys.argv) > 4 else 6
SHOW, CHARS = int(os.environ.get('SHOW', 10)), int(os.environ.get('CHARS', 600))
GIT = shutil.which('git'); NAMES = ('difftool', 'mergetool', 'subtree', 'filter-branch')
def ch(r, *l): return list(r.choice(l))
def difftool(r):
    c = []
    for _ in range(r.randint(0, 2)): c += ch(r, ['-c', 'diff.tool=mine'], ['-c', 'merge.tool=other'], ['-c', 'difftool.prompt=false'], ['-c', 'difftool.trustExitCode=true'], ['-c', 'diff.guitool=other'], ['-c', 'difftool.guiDefault=true'], ['-c', 'difftool.mine.path=/nonexistent'], ['-c', 'difftool.meld.path=PATHD/meld'])
    a = []
    for _ in range(r.randint(1, 3)): a += ch(r, ['-y'], ['--no-prompt'], ['--prompt'], ['-t', 'mine'], ['--tool=other'], ['--tool=fail'], ['--tool=nosuch'], ['--tool=meld'], ['--tool=kdiff3'], ['--tool=vimdiff'], ['--extcmd=show'], ['-x', 'show --opt'], ['-d'], ['--dir-diff'], ['--no-symlinks'], ['--symlinks'], ['-g'], ['--no-gui'], ['--trust-exit-code'], ['--no-trust-exit-code'], ['--rotate-to=b c'], ['--skip-to=d/x'], ['--cached'], ['-M'], ['--diff-filter=M'], ['--tool-help'], ['--nosuch'], ['-h'])
    return c + ['difftool', *a, *ch(r, [], [], ['HEAD~1'], ['HEAD~1', 'HEAD'], ['HEAD~2..HEAD'], ['zz'], ['--no-index', 'a', 'd/x']), *ch(r, [], [], ['--', 'a'], ['--', 'd'], ['--', '.'])]
def mergetool(r):
    c = []
    for _ in range(r.randint(0, 2)): c += ch(r, ['-c', 'merge.tool=take'], ['-c', 'merge.guitool=take'], ['-c', 'mergetool.keepBackup=false'], ['-c', 'mergetool.keepTemporaries=true'], ['-c', 'mergetool.writeToTemp=true'], ['-c', 'mergetool.prompt=false'], ['-c', 'mergetool.hideResolved=true'], ['-c', 'mergetool.take.trustExitCode=true'], ['-c', 'mergetool.guiDefault=true'], ['-c', 'mergetool.take.hideResolved=true'])
    a = []
    for _ in range(r.randint(1, 3)): a += ch(r, ['-y'], ['--no-prompt'], ['--prompt'], ['-t', 'take'], ['--tool=take'], ['--tool=failm'], ['--tool=nosuch'], ['--tool=meld'], ['-g'], ['--no-gui'], ['-Oorder'], ['--tool-help'], ['-h'], ['--nosuch'])
    return c + ['mergetool', *a, *ch(r, [], [], [], ['a'], ['d'], ['--', 'b c'], ['none'], ['a', 'del'])]
def subtree(r):
    pre = r.choice(['--prefix=lib', '--prefix=lib', '--prefix=lib/', '-Plib', '--prefix=d', '--prefix=new', '--prefix=none', '--prefix='])
    o = []
    for _ in range(r.randint(0, 2)): o += ch(r, ['-q'], ['-d'], ['--squash'], ['-m', 'my message'], ['--annotate=X '], ['--rejoin'], ['--ignore-joins'], ['-b', 'out'], ['--branch=main'], ['--onto=side'], ['--no-squash'], ['--nosuch'])
    return ['subtree', *r.choice([['add', 'side'], ['merge', 'side'], ['pull', '.', 'side'], ['add', '.', 'side'], ['split'], ['split'], ['split', 'HEAD~1'], ['push', './up.git', 'refs/heads/x'], ['push', 'up.git', 'x'], ['merge'], ['nosuch'], []]), pre, *o]
def filterb(r):
    a = []
    for _ in range(r.randint(1, 2)):
        a += ch(r, ['--env-filter', 'GIT_AUTHOR_NAME="N $GIT_AUTHOR_NAME"; export GIT_AUTHOR_NAME'], ['--msg-filter', 'sed s/c/C/'], ['--msg-filter', 'cat; echo "$GIT_COMMIT"'], ['--tree-filter', 'rm -f a; echo t >new'], ['--tree-filter', 'false'], ['--index-filter', 'git rm -q --cached --ignore-unmatch a'],
                ['--subdirectory-filter', 'd'], ['--subdirectory-filter', 'none'], ['--parent-filter', 'cat'], ['--commit-filter', 'git_commit_non_empty_tree "$@"'], ['--commit-filter', 'if [ "$GIT_AUTHOR_NAME" = B ]; then skip_commit "$@"; else git commit-tree "$@"; fi'], ['--commit-filter', 'map $2 >/dev/null; git commit-tree "$@"'],
                ['--tag-name-filter', 'cat'], ['--tag-name-filter', 'sed s/^/n-/'], ['--prune-empty'], ['--original', 'refs/o'], ['-f'], ['-d', 'TMPX'], ['--setup', 'x=1'], ['--state-branch', 'st'], ['--nosuch', 'x'])
    return ['filter-branch', *a, *ch(r, [], ['HEAD'], ['main'], ['--', '--all'], ['HEAD~2..HEAD'], ['main', 'side'], ['zz'], ['--', 'main', '--', 'd'], ['v1'], ['--', '--all', '--', 'a'])]
KINDS = (difftool, mergetool, subtree, filterb)
def env(t, tick=0):
    e = {'PATH': t + '/path:' + os.environ['PATH'], 'HOME': t + '/home', 'LC_ALL': 'C', 'GIT_CONFIG_NOSYSTEM': '1', 'GIT_AUTHOR_NAME': 'A', 'GIT_AUTHOR_EMAIL': 'a@example.com', 'GIT_COMMITTER_NAME': 'K', 'GIT_COMMITTER_EMAIL': 'k@example.com',
         'GIT_AUTHOR_DATE': f'{1700000000+tick} +0900', 'GIT_COMMITTER_DATE': f'{1700000000+tick} +0900', 'TZ': 'UTC', 'TMPDIR': t + '/tmp', 'FILTER_BRANCH_SQUELCH_WARNING': '1', 'TERM': 'dumb'}
    for k in ('NGIT_NELISP', 'NGIT_NELISP_ROOT', 'NGIT_NO_IMAGE', 'NGIT_NELISP_COMPILER_ROOT'):
        if k in os.environ: e[k] = os.environ[k]
    e['XDG_CACHE_HOME'] = CACHE; return e
def base(root):
    t = root + '/T'; r = t + '/r'
    for d in ('r/d', 'home', 'path', 'tmp'): os.makedirs(f'{t}/{d}')
    def tool(n, s): open(f'{t}/path/{n}', 'w').write(s); os.chmod(f'{t}/path/{n}', 0o755)
    s = '#!/bin/sh\necho "tool ${0##*/} $# args"\nfor a; do case $a in -*) echo "opt $a";; *) echo "file ${a##*/}" | sed "s/_[0-9][0-9]*/_N/;s/[.][A-Za-z0-9]\\{6\\}_/.R_/;s/^file [A-Za-z0-9]\\{6\\}_/file R_/"; [ -f "$a" ] && cat "$a"; [ -d "$a" ] && (cd "$a" && find . | sort);; esac; done\nexit ${TOOLRC:-0}\n'
    for n in ('show', 'meld', 'kdiff3', 'vim', 'gvim', 'nvim'): tool(n, s)
    open(t + '/home/.gitconfig', 'w').write('''[init]
	defaultBranch = main
[gc]
	auto = 0
[maintenance]
	auto = false
[advice]
	defaultBranchName = false
[difftool "mine"]
	cmd = echo "mine $GIT_DIFF_PATH_COUNTER/$GIT_DIFF_PATH_TOTAL $BASE $MERGED"; cat "$LOCAL" "$REMOTE"
[difftool "other"]
	cmd = show \\"$LOCAL\\" \\"$REMOTE\\"
[difftool "fail"]
	cmd = echo fail "$MERGED"; exit 3
[mergetool "take"]
	cmd = echo "take $MERGED"; cat "$LOCAL" "$BASE" "$REMOTE" > "$MERGED"
[mergetool "failm"]
	cmd = echo "failm $MERGED"; false
	trustExitCode = true
''')
    n = [0]
    def g(*a, ok=True):
        n[0] += 60; p = subprocess.run([GIT, *a], cwd=r, env=env(t, n[0]), capture_output=True)
        if ok and p.returncode: raise SystemExit(f'{a}: {p.stderr}')
    def w(p, s): os.makedirs(os.path.dirname(f'{r}/{p}'), exist_ok=True); open(f'{r}/{p}', 'w').write(s)
    g('init', '-q'); w('a', '1\n2\n3\n'); w('b c', 'x\n'); w('d/x', 'dx\n'); w('del', 'gone\n'); w('order', 'd/*\na\n'); g('add', '.'); g('commit', '-qm', 'c1')
    g('checkout', '-q', '--orphan', 'side'); g('rm', '-rfq', '.'); w('lib.c', 'l1\n'); g('add', '.'); g('commit', '-qm', 'lib 1'); w('lib.c', 'l1\nl2\n'); w('s/t', 't\n'); g('add', '.'); g('commit', '-qm', 'lib 2'); g('checkout', '-q', 'main')
    w('a', '1\n2b\n3\n'); w('d/x', 'dx\nmore\n'); g('commit', '-qam', 'c2'); g('tag', '-am', 'tag one', 'v1'); g('init', '-q', '--bare', 'up.git')
    w('.git/info/exclude', 'up.git\n'); return t, r, g, w
def templates(root):
    t, r, g, w = base(root); T = {}
    def keep(k): shutil.copytree(t, f'{root}/T{k}', symlinks=True)
    g('subtree', 'add', '--prefix=lib', '-q', 'side~1'); w('lib/lib.c', 'l0\nl1\n'); g('commit', '-qam', 'c3 lib'); w('d/y', 'y\n'); g('add', '.'); g('commit', '-qm', 'c4'); keep(3)
    keep(2); w('a', '1\n2w\n3\n'); w('b c', 'xw\n'); w('d/y', 'y staged\n'); g('add', 'd'); os.symlink('a', r + '/ln'); g('add', 'ln'); keep(0)
    g('reset', '-q', '--hard'); g('checkout', '-q', '-b', 'other', 'v1'); w('a', '1\n2o\n3\n'); w('b c', 'o\n'); g('rm', '-q', 'del'); w('both', 'o\n'); os.symlink('a', r + '/lk'); g('add', '.'); g('commit', '-qm', 'o1')
    g('checkout', '-q', 'main'); w('a', '1\n2m\n3\n'); w('b c', 'm\n'); w('del', 'changed\n'); w('both', 'm\n'); os.symlink('b c', r + '/lk'); g('add', '.'); g('commit', '-qm', 'm1'); g('merge', '-q', 'other', ok=False); keep(1)
def state(t):
    out = {}
    for b, ds, fs in os.walk(t):
        if '/.git' in b[len(t):] or b.endswith(('/path', '/home')) or '/up.git' in b: continue
        for f in fs + [d for d in ds if os.path.islink(f'{b}/{d}')]:
            p = f'{b}/{f}'; q = re.sub(r'\d{3,}', 'N', p[len(t):]); q = re.sub(r'git-mergetool-\w{6}|\.[A-Za-z0-9]{6}(?=/|$)', 'R', q)
            out[q] = os.readlink(p) if os.path.islink(p) else (os.lstat(p).st_mode, open(p, 'rb').read())
    e = env(t)
    for k, a in (('refs', ['for-each-ref']), ('index', ['ls-files', '-s']), ('up', ['--git-dir=up.git', 'for-each-ref']), ('head', ['symbolic-ref', '-q', 'HEAD']), ('log', ['log', '-1', '--format=raw'])): out[k] = subprocess.run([GIT, *a], cwd=t + '/r', env=e, capture_output=True).stdout
    return out
def one(n):
    r = random.Random(n); kind = int(os.environ.get('KIND', n % 4)); args = KINDS[kind](r); inp = r.choice([b'', b'y\n' * 9, b'\n' * 9, b'n\n' * 9, b'm\nd\nl\nr\ny\n', b'l\nl\nl\nl\nl\n', b'r\na\nc\ny\n']); d = f'{ROOT}/c{n}'; res = []
    rc = r.choice(['0', '0', '1', '130']); sub = r.choice(['', '', '', '/d'])
    for who, exe in (('git', GIT), ('ngit', NGIT)):
        t = f'{d}/x'; shutil.copytree(f'{ROOT}/T{kind}', t, symlinks=True)
        a = [x.replace('PATHD', t + '/path').replace('TMPX', t + '/tmp/fb') for x in args]
        try: p = subprocess.run([exe, *a], cwd=t + '/r' + sub, env={**env(t, 9000), 'TOOLRC': rc}, capture_output=True, input=inp, timeout=60); o = [p.returncode, p.stdout, p.stderr]
        except subprocess.TimeoutExpired: o = ['timeout', b'', b'']
        def fix(b):
            b = b.replace(t.encode(), b'<T>').replace(b'ngit', b'git')
            b = re.sub(rb'(_(?:BASE|LOCAL|REMOTE|BACKUP)_)\d+', rb'\1N', b); b = re.sub(rb'git-difftool\.\w{6}|git-mergetool-\w{6}|(?<=subtree-cache/)\d+|git-blob-\w{6}|(?<=/tmp/)\w{6}(?=_)', b'RND', b)
            return re.sub(rb'Rewrite [0-9a-f]+ \(\d+/\d+\) *|\(\d+ seconds passed, remaining \d+ predicted\)|[^\r\n]*\r', b'', b)
        res.append((o[0], fix(o[1]), fix(o[2]), {k: v if isinstance(v, (str, bytes)) else (v[0], fix(v[1])) for k, v in state(t).items()})); shutil.rmtree(d)
    g, m = res
    if g == m or (isinstance(g[0], int) and g[0] < 0): return None  # git itself crashes in some difftool cases
    what = [w for w, i in (('exit', 0), ('stdout', 1), ('stderr', 2)) if g[i] != m[i]] + [k for k in sorted(set(g[3]) | set(m[3])) if g[3].get(k) != m[3].get(k)][:3]
    return n, kind, f'{args} in{inp[:4]!r} rc{rc} {sub}', what, f'git {g[0]} {g[1][-200:]!r} {g[2][-200:]!r}\n  ngit {m[0]} {m[1][-200:]!r} {m[2][-200:]!r}'
ROOT = tempfile.mkdtemp(prefix='tpeer.'); CACHE = ROOT + '/xdg'; os.mkdir(CACHE)
try:
    templates(ROOT); subprocess.run([NGIT, 'version'], env=env(ROOT + '/T'), capture_output=True)
    with ThreadPoolExecutor(WORK) as ex: bad = [x for x in ex.map(one, range(SEED, SEED + COUNT)) if x]
    for n, k, a, w, t in bad[:SHOW]: print(f'{n} {a} {w}\n  {t}'[:CHARS])
    print(f'{COUNT} cases, {len(bad)} differ; ' + ' '.join(f'{NAMES[i]} {sum(b[1]==i for b in bad)}' for i in range(4)))
finally: shutil.rmtree(ROOT)
sys.exit(1 if bad or not COUNT else 0)
