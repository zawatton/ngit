"""Random diff-index -c/--cc (c), --line-prefix -z (z), grep (g) and log --grep (m) runs against git.  diff-grep-random.py NGIT KIND SEED COUNT [WORKERS]"""
import os, random, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
NG, K, SEED, N = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4]); W = int(sys.argv[5]) if len(sys.argv) > 5 else 6
E = dict(os.environ, LC_ALL='C', GIT_CONFIG_GLOBAL='/dev/null', GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x', GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')
TOP = tempfile.mkdtemp()
WORDS = ['alpha', 'beta', 'foo bar', 'Foo', 'x1', '  y', 'end', '', 'a.b', 'int f(void)', '{', '}', 'caf\u00e9']
def text(r, n): return [r.choice(WORDS) + (str(i % 4) if r.random() < .4 else '') for i in range(n)]
def edit(r, L):
    L = L[:]
    for _ in range(r.randint(1, 3)):
        i = r.randrange(len(L) + 1); q = r.random()
        if q < .4: L.insert(i, r.choice(WORDS))
        elif i < len(L): L[i:i+1] = [] if q < .6 else [r.choice(WORDS) + '!']
    return L
def repo(r, s):
    d = f'{TOP}/{s}'; os.makedirs(d + '/sub')
    g = lambda *a: subprocess.run(['git', *a], cwd=d, env=E, capture_output=True)
    put = lambda n, L: open(f'{d}/{n}', 'w').write('\n'.join(L) + ('\n' if L and r.random() < .95 else ''))
    g('init', '-q', '-b', 'main'); F = {n: text(r, r.randint(3, 25)) for n in ('a', 'sub/b', 'sp c', 'd\u00e9')}
    for n in F: put(n, F[n])
    g('add', '.'); g('commit', '-qm', 'base'); g('checkout', '-q', '-b', 'o')
    H = {}
    for b in ('o', 'main'):
        g('checkout', '-q', b)
        for n in F:
            q = r.random()
            if q < .5: put(n, edit(r, F[n]))
            elif q < .58: g('rm', '-q', n)
            elif q < .64: g('mv', n, n + '.m')
            elif q < .7: os.chmod(f'{d}/{n}', 0o755)
        if r.random() < .2: put('new', text(r, 4))
        g('add', '-A'); g('commit', '-qm', b)
    if r.random() < .75: g('merge', '-q', 'o')
    for n in F:
        q = r.random(); p = f'{d}/{n}'
        if os.path.exists(p):
            if q < .2: open(p, 'a').write('more\n')
            elif q < .27: os.remove(p)
            if r.random() < .15: g('add', n)
    return d
def messages(r, s):
    d = f'{TOP}/{s}'; os.makedirs(d); subprocess.run(['git', 'init', '-q', '-b', 'main'], cwd=d, env=E)
    for i in range(r.randint(3, 9)):
        t = '\n'.join(text(r, r.randint(1, 5)))
        subprocess.run(['git', 'commit', '-q', '--allow-empty', '--allow-empty-message', '--cleanup=verbatim', '-F', '-'], cwd=d, input=(t + r.choice(['', '\n', '\n\n'])).encode(), env=dict(E, GIT_AUTHOR_NAME=r.choice(['A', 'foo b', 'Foo']), GIT_COMMITTER_NAME=r.choice(['C', 'alpha'])))
    return d
def args(r):
    if K == 'm':
        pat = lambda: r.choice(['foo', 'al.*a', '^$', '^', '$', '\\Aal', 'a\\z', 'a\\Z', '\\d', 'fo(?=o)', '(?<=o)o', 'a\\s', '\\s', 'o\nb', '(?i)foo', '[^a]$', '(?!f)o', '\\bfoo\\b', 'x|y', 'end$', '^  y', '(', 'a{2', '\\w+ \\w+', '', '\\Bo$', '(?s)a.b', '(?m)^e', '(a)\\1', '[[:upper:]]', 'caf.'])
        o = [x for x in ['-i', '--all-match', '--invert-grep', '--reverse', '-1'] if r.random() < .15] + r.choice([['-P'], ['-P'], ['-P'], ['-E'], ['-F'], []])
        return ['log', '--format=%h', *o, *(f'--grep={pat()}' for _ in range(r.choice([1, 1, 2]))), *r.choice([[], [], [], [f'--author={pat()}'], [f'--committer={pat()}']])]
    if K == 'c':
        return ['diff-index', r.choice(['-c', '--cc', '--cc'])] + r.choice([[], ['-p'], ['--raw'], ['--name-only'], ['--name-status'], ['--stat'], ['-p', '--raw'], ['-U1'], ['--abbrev']]) + r.choice([[], [], ['--cached'], ['-M']]) + ['HEAD'] + r.choice([[], [], ['--', 'sub'], ['a']])
    if K == 'z':
        c = r.choice([['diff', 'main~1', 'main'], ['diff', 'HEAD'], ['diff-tree', '-r', 'main~1', 'main'], ['diff-index', 'HEAD'], ['log', '-2'], ['log', '--format=%h', '-3'], ['show', 'o'], ['diff-files']])
        return c[:1] + ['--line-prefix=' + r.choice(['> ', 'x', '']), *r.choice([['-z'], ['-z'], []]), *r.choice([['--raw'], ['--name-only'], ['--name-status'], ['--numstat'], ['--stat'], ['-p'], ['--shortstat'], ['--summary'], ['--raw', '--numstat'], ['--raw', '-p'], []]), *r.choice([[], ['-M'], ['-R']])] + c[1:]
    o = [x for x in ['-n', '-i', '-v', '-w', '-l', '-L', '-c', '-o', '-h', '-H', '--column', '-z', '--heading', '--break', '-W', '-p', '-C1', '-A1', '-B2', '--full-name', '--name-only', '--color', '--untracked', '--no-index', '--cached', '-a', '-I', '-q', '-m2', '--max-depth=0', '-r', '--all-match', '--textconv'] if r.random() < .09]
    pat = r.choice([['-e', 'foo', '--or', '-e', 'al'], ['-e', 'o', '--and', '-e', 'f'], ['--not', '-e', 'a'], ['-e', 'a', '--and', '--not', '-e', 'b'], ['(', '-e', 'a', '--or', '-e', 'b', ')', '--and', '-e', '1'], ['-F', 'a.b'], ['-E', 'a|e+'], ['-G', 'a\\|e'], ['^f'], ['d$'], ['o*'], [''], ['f[ou]*'], ['-P', '\\d'], ['-P', 'fo(?=o)'], ['-e', 'x', '-e', 'e']])
    return ['grep'] + o + pat + r.choice([[], [], ['main'], ['main', 'o'], ['main:sub'], ['--', 'sub'], ['--', '*b'], ['HEAD', '--', 'a']])
def one(s):
    r = random.Random(s); d = (messages if K == 'm' else repo)(r, s); a = args(r); L = []
    for p in ('git', NG):
        x = subprocess.run([p, *a], cwd=d, env=E, capture_output=True, stdin=subprocess.DEVNULL); L.append((x.returncode, x.stdout, x.stderr.replace(b'ngit', b'git')))
        subprocess.run(['git', 'update-index', '-q', '--refresh'], cwd=d, env=E, capture_output=True)
    return s, d, a, L
bad = 0; show = int(os.environ.get('SHOW', 4)); C = int(os.environ.get('CHARS', 400))
with ThreadPoolExecutor(W) as ex:
    for s, d, a, L in ex.map(one, range(SEED, SEED + N)):
        if L[0] != L[1]:
            bad += 1
            if bad <= show:
                print('##', s, d, a); print(' G', L[0][0], L[0][1][-C:], L[0][2][-200:]); print(' N', L[1][0], L[1][1][-C:], L[1][2][-200:])
print(f'{K}: {N} runs, {bad} differ')
