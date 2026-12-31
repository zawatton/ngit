#!/usr/bin/env python3
"""global-peer-random.py NGIT SEED COUNT [WORKERS]: random config / global option / subdirectory cases, git against ngit.
Independent of the worker's own test. env SHOW=n differing cases printed, CHARS=n per case."""
import os, random, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
NGIT, SEED, COUNT = os.path.abspath(sys.argv[1]), int(sys.argv[2]), int(sys.argv[3])
WORK = int(sys.argv[4]) if len(sys.argv) > 4 else 6
SHOW, CHARS = int(os.environ.get('SHOW', 10)), int(os.environ.get('CHARS', 500))
GIT = shutil.which('git')
KEYS = ['user.name', 'a.b', 'a.sub.b', 'a.Sub.b', 'x.y', 'http.https://h.example/p.proxy', 'http.proxy', 'core.filemode', 'color.ui', 'gc.pruneExpire', 'x.path', 'nosection', 'a.b_c', '.b', 'a.', 'a.b c']
VALS = ['1', '0', 'true', 'no', '', '2k', '3g', 'red', 'bold blue', '#ff0000', '~/x', 'a b', ' lead', 'q"q', 'b\\s', 'h#h', 's;s', 'now', '2.weeks.ago', 'never', 'x\ny', 'é', 'bad-int']
TYPES = ['bool', 'int', 'bool-or-int', 'bool-or-str', 'path', 'expiry-date', 'color', 'nonsense']
PATS = ['1', '^t', '!t', '.*', '!.*', '[', 'a b', 'o$', '']
FILES = ['[a]\n\tb = 1\n\tb = two ; c\n[a "sub"]\n  b=yes\n# note\n[x] y = 2k\n\ty\n\tpath = ~/p\n',
         '[a]\nb = "q ;x" # c\nb = one \\\n two\n[A "Sub"]\nB = 3\n[http]\n\tproxy = p0\n[http "https://h.example"]\n\tproxy = p1\n[http "https://h.example/p"]\n\tproxy = p2\n',
         '[a]\n\tb = true\n[x]\n\ty = never\n\ty = red\n[include]\n\tpath = inc\n[includeIf "onbranch:ma*"]\n\tpath = inc2\n[includeIf "gitdir:**/r/"]\n\tpath = inc2\n',
         '[a\nb = 1\n', '[a]\nb = "open\n', '[a]\n\t1b = 2\n', '', '[a.sub]\n b = old\n[a.sub]\n b = older\n']
def config_case(r):
    k, v, p = r.choice(KEYS[:11] if r.random() < .85 else KEYS), r.choice(VALS), r.choice(PATS)
    scope = r.choice([[], [], ['--local'], ['--global'], ['--system'], ['--file', 'f.cfg'], ['--file', 'none.cfg'], ['--worktree'], ['--blob', 'HEAD:f.cfg']])
    ty = r.choice([[], [], ['--type=' + r.choice(TYPES)], ['--' + r.choice(['bool', 'int', 'path', 'expiry-date', 'bool-or-int'])], ['--no-type']])
    show = [o for o in ['--show-origin', '--show-scope', '-z', '--name-only', '--includes', '--no-includes', '--fixed-value'] if r.random() < .13]
    new = r.random() < .45
    if new:
        sub = r.choice(['get', 'get', 'list', 'set', 'unset', 'rename-section', 'remove-section'])
        if sub == 'get': a = ['get', *scope, *ty, *show, *r.choice([[], ['--all'], ['--regexp'], ['--all', '--regexp', '--show-names'], ['--url=https://h.example/p/q'], ['--default', v]]), *r.choice([[], ['--value=' + p]]), k]
        elif sub == 'list': a = ['list', *scope, *ty, *show]
        elif sub == 'set': a = ['set', *scope, *ty, *r.choice([[], ['--all'], ['--append'], ['--comment', 'why'], ['--value=' + p], ['--all', '--value=' + p]]), k, v]
        elif sub == 'unset': a = ['unset', *scope, *r.choice([[], ['--all'], ['--value=' + p]]), k]
        elif sub == 'rename-section': a = [sub, *scope, r.choice(['a', 'a.sub', 'zz']), r.choice(['n', 'n.m', 'bad_x', '1'])]
        else: a = [sub, *scope, r.choice(['a', 'a.sub', 'x', 'zz'])]
    else:
        act = r.choice(['', '--get', '--get-all', '--get-regexp', '--get-urlmatch', '--add', '--replace-all', '--unset', '--unset-all', '--list', '--get-color', '--get-colorbool', '--rename-section', '--remove-section', 'set2', 'set3'])
        base = [*scope, *ty, *show]
        a = {'': [k], '--get': ['--get', *r.choice([[], ['--default', v]]), k, *r.choice([[], [p]])], '--get-all': ['--get-all', k, *r.choice([[], [p]])],
             '--get-regexp': ['--get-regexp', r.choice(['a', '^x', 'A.*b', '[', 'user.*']), *r.choice([[], [p]])], '--get-urlmatch': ['--get-urlmatch', r.choice(['http', 'http.proxy', 'x']), r.choice(['https://h.example/p/', 'https://other/', 'junk'])],
             '--add': ['--add', k, v], '--replace-all': ['--replace-all', k, v, *r.choice([[], [p]])], '--unset': ['--unset', k, *r.choice([[], [p]])], '--unset-all': ['--unset-all', k, *r.choice([[], [p]])],
             '--list': ['--list'], '--get-color': ['--get-color', k, *r.choice([[], ['red'], ['bogus']])], '--get-colorbool': ['--get-colorbool', 'color.ui', *r.choice([[], ['true'], ['false']])],
             '--rename-section': ['--rename-section', 'a', 'n.o'], '--remove-section': ['--remove-section', r.choice(['a', 'zz'])], 'set2': [k, v], 'set3': [k, v, p]}[act]
        a = base + a
    g = []
    for _ in range(r.choice([0, 0, 0, 1, 2])): g += r.choice([['-c', 'a.b=cmd'], ['-c', 'a.sub.b'], ['-c', 'x.y='], ['--config-env=a.b=VAR'], ['-c', 'bad'], ['-c', 'color.ui=always']])
    return g + ['config', *a]
def global_case(r):
    g = []
    for _ in range(r.randint(0, 3)):
        g += r.choice([['--no-pager'], ['-P'], ['-p'], ['--literal-pathspecs'], ['--icase-pathspecs'], ['--glob-pathspecs'], ['--noglob-pathspecs'], ['--no-optional-locks'], ['--no-replace-objects'], ['--no-advice'],
                       ['--namespace=n'], ['--namespace', 'n/m'], ['--git-dir=.git'], ['--work-tree=.'], ['-C', 'd'], ['-C', 'd/e'], ['-C', 'none'], ['--attr-source=HEAD'], ['--attr-source=zz'], ['--config-env=a.b=VAR'],
                       ['--config-env=a.b=UNSET'], ['--config-env=a.b'], ['-c', 'pager.log=false'], ['-c', 'alias.q=status -s'], ['-c', 'alias.loop=loop2', '-c', 'alias.loop2=loop'], ['-c', 'alias.sh=!echo "$GIT_PREFIX" "$@"'], ['--bare'], ['--nosuch'], ['--no-lazy-fetch']])
    c = r.choice([['status', '-s'], ['log', '--oneline', '-2'], ['ls-files'], ['q'], ['loop'], ['sh', 'a b', '$x'], ['statuss'], ['stats'], ['zzzzzz'], ['ext', '1'], ['ls-remote', '.'], ['rev-parse', '--show-toplevel', '--show-prefix', '--show-cdup'], ['rev-parse', '--git-dir'],
                  ['var', 'GIT_PAGER'], ['ls-files', '*F'], ['ls-files', ':(icase)G'], ['ls-files', ':/g'], ['check-attr', '-a', 'g'], ['--list-cmds=' + r.choice(['alias', 'main', 'others', 'nohelpers', 'config', 'parseopt', 'list-guide', 'junk'])], ['status', '-h'], ['q', '-h'], ['help', '-c'], ['help', '-a'], ['help', '-g'],
                  ['help', '--user-interfaces'], ['help', '--developer-interfaces'], ['help', 'q'], ['upload-pack', '--advertise-refs', '.'], []])
    return g + c
PATHC = [['add', '-n', 'P'], ['ls-files', 'P'], ['ls-files', '--full-name', 'P'], ['ls-files', '-o', 'P'], ['status', '-s', 'P'], ['diff', '--stat', 'P'], ['diff', '--relative', 'P'], ['diff', '--name-only', 'P'], ['log', '--oneline', '--name-only', '--', 'P'], ['checkout', 'HEAD~1', '--', 'P'],
         ['restore', '--source=HEAD~1', 'P'], ['restore', '--staged', 'P'], ['reset', 'HEAD~1', '--', 'P'], ['rm', '-n', 'P'], ['rm', '-rf', 'P'], ['mv', '-n', 'P', 'new'], ['mv', 'P', 'new'], ['clean', '-nd', 'P'], ['grep', '-n', '2', '--', 'P'], ['ls-tree', '-r', 'HEAD', 'P'], ['ls-tree', '--full-name', 'HEAD', 'P'],
         ['blame', '-s', 'P'], ['stash', 'push', '-q', '--', 'P'], ['commit', '-qm', 'x', 'P'], ['commit', '-qm', 'x', '-o', 'P'], ['check-ignore', '-v', 'P'], ['check-attr', '-a', 'P'], ['hash-object', 'P'], ['update-index', '--chmod=+x', 'P'], ['rev-parse', 'HEAD:./P'], ['show', 'HEAD:./P'], ['cat-file', '-p', 'HEAD:P'],
         ['archive', '--format=tar', 'HEAD', 'P'], ['diff', '--no-index', 'P', 'P2'], ['rev-list', '--count', 'HEAD', '--', 'P'], ['shortlog', '-s', 'HEAD', '--', 'P'], ['describe', '--always'], ['format-patch', '--stdout', '-1', '--no-signature', '--', 'P'], ['checkout-index', '-f', 'P'], ['diff-index', 'HEAD', 'P'], ['diff-files', 'P'], ['whatchanged', '-1', '--oneline', 'P'],
         ['apply', '--stat', 'P'], ['sparse-checkout', 'set', 'P'], ['bisect', 'start', '--', 'P'], ['merge-file', '-p', 'P', 'P', 'P2']]
PS = ['f', '.', '..', '../g', '../d/f', './f', 'e', 'e/', 'e/h', '../../d/f', '*', '../*', ':/g', ':(top)d', ':(exclude)f', ':!e', ':(icase)F', ':(glob)**/h', ':(literal)*', 'none', 'new.txt', '../o ut', ':(attr:text)', ':(prefix:2)x', '/', 'ABS/g', 'ABS', 'ABS/../r/g', '']
def path_case(r):
    P, P2 = r.choice(PS), r.choice(PS)
    c = [P if a == 'P' else P2 if a == 'P2' else a.replace('P', P) if a.endswith(':P') or a.endswith('./P') else a for a in r.choice(PATHC)]
    if r.random() < .2 and P not in c: pass
    return ['-C', r.choice(['d', 'd', 'd/e', '.', 'o ut'])] + [g for g in r.choice([[], [], [], ['--icase-pathspecs'], ['--literal-pathspecs'], ['--glob-pathspecs'], ['--noglob-pathspecs'], ['-c', 'status.relativePaths=false'], ['--work-tree=ABS', '--git-dir=ABS/.git'], ['-c', 'diff.relative=true']])] + c
def env(home):
    e = {'PATH': home + '/path:' + os.environ['PATH'], 'HOME': home + '/home', 'LC_ALL': 'C', 'VAR': 'from env', 'GIT_CONFIG_NOSYSTEM': '1', 'GIT_AUTHOR_DATE': '1700000000 +0900', 'GIT_COMMITTER_DATE': '1700000000 +0900', 'GIT_CEILING_DIRECTORIES': home, 'TZ': 'UTC'}
    for k in ('NGIT_NELISP', 'NGIT_NELISP_ROOT', 'NGIT_NO_IMAGE', 'XDG_CACHE_HOME', 'NGIT_NELISP_COMPILER_ROOT'):
        if k in os.environ: e[k] = os.environ[k]
    e.setdefault('XDG_CACHE_HOME', CACHE); return e
def sh(cwd, e, *a): subprocess.run([GIT, *a], cwd=cwd, env=e, check=True, capture_output=True)
def template(root):
    t = root + '/T'; r = t + '/r'; os.makedirs(r + '/d/e'); os.makedirs(r + '/o ut'); os.makedirs(t + '/home'); os.makedirs(t + '/path'); e = env(t)
    open(t + '/path/git-ext', 'w').write('#!/bin/sh\necho ext "$@" "$GIT_PREFIX"\n'); os.chmod(t + '/path/git-ext', 0o755)
    open(t + '/home/.gitconfig', 'w').write('[user]\n\tname = U\n\temail = u@example.com\n[a]\n\tb = glob\n[advice]\n\tdefaultBranchName=false\n[gc]\n\tauto=0\n')
    sh(r, e, 'init', '-q', '-b', 'main')
    def w(p, s): open(r + '/' + p, 'w').write(s)
    for p in ('g', 'd/f', 'd/e/h', 'o ut/i', 'd/s'): w(p, '1\n')
    w('.gitattributes', 'g text\n*.t text\n'); w('.gitignore', '*.o\n'); w('f.cfg', FILES[0])
    sh(r, e, 'add', '.'); sh(r, e, 'commit', '-qm', 'one')
    for p in ('g', 'd/f', 'd/e/h'): w(p, '1\n2\n')
    sh(r, e, 'commit', '-qam', 'two'); sh(r, e, 'update-ref', 'refs/namespaces/n/refs/heads/main', 'HEAD~1'); sh(r, e, 'symbolic-ref', 'refs/namespaces/n/HEAD', 'refs/namespaces/n/refs/heads/main')
    w('d/f', '1\n2\n3\n'); w('g', '0\n2\n'); sh(r, e, 'add', 'g'); w('d/new.txt', 'n\n'); w('d/x.o', 'o\n')
    return t
def state(t):
    out = {}
    for b, ds, fs in os.walk(t):
        if '/.git/objects' in b or '/path' in b: continue
        for f in fs:
            p = os.path.join(b, f); q = p[len(t):]
            if '/.git/logs' in q or q.endswith('/.git/index') or '/.cache' in q: continue
            out[q] = (os.lstat(p).st_mode, open(p, 'rb').read()) if not os.path.islink(p) else os.readlink(p)
    e = env(t); out['index'] = subprocess.run([GIT, 'ls-files', '-s'], cwd=t + '/r', env=e, capture_output=True).stdout
    return out
def one(n):
    r = random.Random(n); kind = n % 3
    args = [config_case, path_case, global_case][kind](r); extra = r.choice(FILES); d = f'{ROOT}/c{n}'; res = []
    for who, exe in (('git', GIT), ('ngit', NGIT)):
        t = f'{d}/{who}'; shutil.copytree(TPL, t, symlinks=True, copy_function=shutil.copy2)
        if kind == 0:
            open(t + '/r/f.cfg', 'w').write(extra); open(t + '/r/.git/inc', 'w').write('[a]\n\tb = included\n'); open(t + '/r/.git/inc2', 'w').write('[x]\n\ty = cond\n')
            if r_local[n % 2] and extra.count('[a') and '[a\n' not in extra and 'open' not in extra and '1b' not in extra: open(t + '/r/.git/config', 'a').write(extra)
        a = [x.replace('ABS', t + '/r') for x in args]
        try: p = subprocess.run([exe, *a], cwd=t + '/r', env=env(t), capture_output=True, stdin=subprocess.DEVNULL, timeout=40); o = [p.returncode, p.stdout, p.stderr]
        except subprocess.TimeoutExpired: o = ['timeout', b'', b'']
        fix = lambda b: re.sub(rb'agent=[^ \n]*', b'agent=X', b.replace(t.encode(), b'<T>')).replace(b'ngit', b'git')
        res.append((o[0], fix(o[1]), fix(o[2]), {k: (v if isinstance(v, (str, bytes)) else (v[0], fix(v[1]))) for k, v in state(t).items()}))
    shutil.rmtree(d)
    g, m = res
    if g == m: return None
    what = [w for w, i in (('exit', 0), ('stdout', 1), ('stderr', 2)) if g[i] != m[i]] + [k for k in sorted(set(g[3]) | set(m[3])) if g[3].get(k) != m[3].get(k)][:3]
    return n, kind, args, what, f'git {g[0]} {g[1][-150:]!r} {g[2][:200]!r}\n  ngit {m[0]} {m[1][-150:]!r} {m[2][:200]!r}'
r_local = (False, True)
ROOT = tempfile.mkdtemp(prefix='gpeer.'); CACHE = ROOT + '/xdg'; os.mkdir(CACHE); TPL = template(ROOT)
try:
    subprocess.run([NGIT, 'version'], env=env(TPL), capture_output=True)
    with ThreadPoolExecutor(WORK) as ex: bad = [x for x in ex.map(one, range(SEED, SEED + COUNT)) if x]
    for n, k, a, w, t in bad[:SHOW]: print(f'{n} {a} {w}\n  {t}'[:CHARS])
    print(f'{COUNT} cases, {len(bad)} differ; config {sum(b[1]==0 for b in bad)} path {sum(b[1]==1 for b in bad)} global {sum(b[1]==2 for b in bad)}')
finally: shutil.rmtree(ROOT)
sys.exit(1 if bad or not COUNT else 0)
