#!/usr/bin/env python3
"""Random range-diff (r), format-patch (f), log -L (l) and grep -P (p) cases against git.

Usage: history-random.py NGIT KIND SEED COUNT [WORKERS]
"""
import os, random, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
ng, kind, seed, count = os.path.abspath(sys.argv[1]), sys.argv[2], int(sys.argv[3]), int(sys.argv[4])
top = tempfile.mkdtemp()
ENV = dict(os.environ, HOME=top, LC_ALL='C', TZ='UTC', GIT_CONFIG_NOSYSTEM='1', GIT_PAGER='cat', GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x', GIT_COMMITTER_DATE='1700900000 +0000')
ENV.pop('GIT_CONFIG_GLOBAL', None)
W = ['alpha', 'beta', 'gamma', '\tif (x)', '\treturn 0;', '}', 'int f(void)', 'static g()', '{', '', 'x = 1', '\ty++;', 'end']
def repo(s):
    d = f'{top}/{s}'; subprocess.run(['git', 'init', '-q', '-b', 'main', d], env=ENV, check=True)
    clock = [1700000000]
    def g(*a, inp=None):
        clock[0] += 60; e = dict(ENV, GIT_AUTHOR_DATE=f'{clock[0]} +0000', GIT_COMMITTER_DATE=f'{clock[0]} +0000')
        return subprocess.run(['git', *a], cwd=d, env=e, capture_output=True, input=inp)
    return d, g
def put(d, n, L, r=None):
    open(f'{d}/{n}', 'w').write('\n'.join(L) + ('\n' if not r or r.random() < .95 else ''))
def edit(r, L, k):
    L = L[:]
    for _ in range(k):
        i = r.randrange(len(L) + 1); q = r.random()
        if q < .45: L[i:i] = [r.choice(W) + r.choice(['', ' ' + str(r.randint(0, 9))]) for _ in range(r.randint(1, 3))]
        elif q < .75 and i < len(L): L[i] = r.choice(W) + ' ' + str(r.randint(0, 99))
        elif i < len(L) and len(L) > 2: del L[i:i + r.randint(1, 3)]
    return L or ['x']
def base(r, n): return [r.choice(W) + (' ' + str(i) if r.random() < .5 else '') for i in range(n)]
def rangediff(r, s):
    d, g = repo(s); files = {n: base(r, r.randint(5, 40)) for n in ('f.c', 'g', 'sp ace')[:r.randint(1, 3)]}
    for n in files: put(d, n, files[n])
    g('add', '.'); g('commit', '-qm', 'base'); g('checkout', '-q', '-b', 'one'); steps = []
    for i in range(r.randint(1, 5)):
        n = r.choice(sorted(files)); q = r.random(); msg = f'topic {r.choice("abc")}' + r.choice(['', f'\n\nbody {i}\n  more\n\nlast'])
        if q < .1: files[f'new{i}'] = base(r, 5); steps.append((f'new{i}', files[f'new{i}'], msg, None))
        elif q < .17 and len(files) > 1: files.pop(n); steps.append((n, None, msg, None))
        elif q < .24: steps.append((n, files[n], msg, f'mv{i}')); files[f'mv{i}'] = files.pop(n)
        else: files[n] = edit(r, files[n], r.randint(1, 3)); steps.append((n, files[n], msg, None))
    def play(steps, drift):
        for n, L, msg, mv in steps:
            if L is None: g('rm', '-qf', n)
            elif mv: g('mv', n, mv)
            else: put(d, n, edit(r, L, r.randint(1, 2)) if r.random() < drift else L)
            g('add', '-A'); a = [] if r.random() < .8 else ['--author', 'Z <z@z>']; g('commit', '-q', '--allow-empty', '-m', msg, *a)
    play(steps, 0); g('checkout', '-q', '-b', 'two', 'main')
    if r.random() < .4: put(d, 'other', base(r, 3)); g('add', '.'); g('commit', '-qm', 'other')
    s2 = steps[:]
    if r.random() < .4 and len(s2) > 1: s2.pop(r.randrange(len(s2)))
    if r.random() < .4: r.shuffle(s2)
    if r.random() < .3: s2.append((r.choice(sorted(files)), base(r, 6), 'extra', None))
    if r.random() < .3: s2 = [(a, b, m + r.choice(['', ' changed']), c) for a, b, m, c in s2]
    play(s2, r.choice([0, .3, .8]))
    a = r.choice([['one...two'], ['main..one', 'main..two'], ['main', 'one', 'two']])
    o = r.choice([[], [], [], ['--color'], ['--color', '--no-dual-color'], [f'--creation-factor={r.choice([1, 20, 60, 90, 200])}'], ['-s'], ['--stat'], ['--left-only'], ['--right-only'], ['-U1'], ['--no-notes'], ['--no-patch'], ['-w'], ['--color', '--creation-factor=90']])
    return d, ['range-diff'] + o + a
def series(r, s):
    d, a = rangediff(r, s); c = lambda *x: r.choice([[], [], list(x)])
    prev = r.choice(['one', 'one', 'main..one', 'one~1', 'main'])
    how = r.choice([['--range-diff=' + prev], ['--range-diff=' + prev], ['--interdiff=' + prev.split('.')[-1]], ['--interdiff=one', '--range-diff=' + prev]])
    return d, ['format-patch', '--stdout'] + how + c('--cover-letter') + c('-v2') + c(f'--creation-factor={r.choice([1, 30, 60, 99, 150])}') + c('--no-signature') + c('--no-stat') + c('-s') + r.choice([['main..two'], ['main..two'], ['-1', 'two'], ['-2', 'two'], ['two~1..two']])
def logL(r, s):
    d, g = repo(s); L = base(r, r.randint(4, 30)); put(d, 'f.c', L, r); g('add', '.'); g('commit', '-qm', 'c0')
    n = 'f.c'
    for i in range(r.randint(1, 7)):
        L = edit(r, L, r.randint(1, 3)); put(d, n, L, r)
        if r.random() < .1: g('mv', n, 'h.c'); n = 'h.c'
        g('add', '-A'); g('commit', '-qm', f'c{i + 1}')
        if r.random() < .2: g('branch', f'b{i}')
    if r.random() < .3:
        b = g('branch', '--list', 'b*').stdout.decode().split()
        if b: g('checkout', '-q', b[0]); M = [*open(f'{d}/{n}').read().split('\n')] if os.path.exists(f'{d}/{n}') else L; put(d, n, ['top'] + M); g('commit', '-qam', 'side'); g('checkout', '-q', 'main'); g('merge', '-q', '-X', 'ours', b[0])
    def rng():
        x = r.randint(1, len(L)); return r.choice([f'{x},{r.randint(1, len(L))}', f'{x},+{r.randint(1, 5)}', f'{x},-{r.randint(1, 5)}', f'{x}', f',{x}', f'{x},', '/' + r.choice(['alpha', 'x', 'ret', '^}']) + '/' + r.choice(['', ',+3', ',/end/', f',{len(L)}']), ':' + r.choice(['f', 'g', 'int', 'alpha'])])
    a = ['log'] + [f'-L{rng()}:{n}' for _ in range(r.choice([1, 1, 1, 2, 3]))]
    return d, a + r.choice([[], [], ['--oneline'], ['-s', '--format=%s'], ['--graph', '--oneline'], ['--reverse'], ['-2'], ['-U1'], ['--color'], ['--stat'], ['--no-patch'], ['-M'], ['--first-parent'], ['--parents']])
AT = ['a', 'b', 'foo', '.', '\\d', '\\w', '\\s', '\\W', '[a-c]', '[^b ]', '[[:alpha:]]', '\\b', '\\B', '\\D', '\\S', 'x', '\\.', '-', '\\x61', '[\\d-]', '\\h', '\\Qa.b\\E', '\\t']
def pat(r, n=0):
    o = ''
    for _ in range(r.randint(1, 3)):
        q = r.random()
        if q < .3 and n < 2: x = r.choice(['(', '(?:', '(?=', '(?!', '(?<=', '(?<!', '(?>', '(?i:', '(?<n>']); x += (r.choice(['a', 'ab', 'b', '\\d', 'x|y']) if x in ('(?<=', '(?<!') else pat(r, n + 1)) + ')'
        else: x = r.choice(AT)
        if r.random() < .35: x += r.choice(['*', '+', '?', '{2}', '{1,2}', '*?', '+?', '??', '++', '*+', '{0,}'])
        o += x
    if r.random() < .15: o += '|' + r.choice(AT)
    if n == 0:
        if r.random() < .15: o = '^' + o
        if r.random() < .15: o += '$'
        if r.random() < .15: o = '(a|b)' + o + '\\1'
    return o
def grepP(r, s):
    d, g = repo(s); al = 'aabbcfox .-1290\tA_'
    put(d, 't', [r.choice(['', 'foo', 'a.b ', '\u00e9']) + ''.join(r.choice(al) for _ in range(r.randint(0, 9))) + r.choice(['', 'foo']) for _ in range(30)]); g('add', '.')
    return d, ['grep', '-P'] + r.choice([[], ['-n'], ['-i'], ['-w'], ['-v'], ['-c'], ['-o'], ['-l'], ['--column'], ['--color=always'], ['-o', '-i'], ['-x'] if 0 else ['-h']]) + ['-e', pat(r)]
def one(s):
    r = random.Random(f'{kind}{s}'); d, a = {'r': rangediff, 'f': series, 'l': logL, 'p': grepP}[kind](r, s); q = []
    for p in ('git', ng):
        try: x = subprocess.run([p, *a], cwd=d, env=ENV, capture_output=True, timeout=60, stdin=subprocess.DEVNULL); q.append((x.returncode, x.stdout, x.stderr))
        except subprocess.TimeoutExpired: q.append(('timeout', b'', b''))
    return None if q[0] == q[1] else (s, d, a, q)
bad = [x for x in ThreadPoolExecutor(int(sys.argv[5]) if len(sys.argv) > 5 else 4).map(one, range(seed, seed + count)) if x]
for s, d, a, q in bad[:int(os.environ.get('SHOW', '3'))]:
    print('##', s, d, ' '.join(a)); x, y = [(str(c) + '\n').encode() + o + b'--err--\n' + e for c, o, e in q]
    open(d + '.g', 'wb').write(x); open(d + '.n', 'wb').write(y)
    print(subprocess.run(['diff', '-U1', d + '.g', d + '.n'], capture_output=True).stdout.decode(errors='replace')[60:int(os.environ.get('CHARS', '500'))])
print(f'{kind}: {count} runs, {len(bad)} differ')
