"""Random fast-export (e) and fast-import (i) runs against git.  fastrand.py NGIT KIND SEED COUNT [WORKERS]"""
import os, random, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
NG, K, SEED, N = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4]); W = int(sys.argv[5]) if len(sys.argv) > 5 else 6
E = dict(os.environ, LC_ALL='C', GIT_CONFIG_GLOBAL='/dev/null', GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x', GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')
TOP = tempfile.mkdtemp(); NAMES = ['a', 'b c', 'd/e', 'd/f', 'g"q', 'h\u00e9', 'd/x/y']
def build(r, s):
    d = f'{TOP}/{s}'; os.makedirs(d); t = [1700000000]
    def g(*a, i=None):
        t[0] += 60; return subprocess.run(['git', *a], cwd=d, input=i, capture_output=True, env=dict(E, GIT_AUTHOR_DATE=f'{t[0]} {r.choice(["+0000", "+0900", "-0330"])}', GIT_COMMITTER_DATE=f'{t[0]} +0100', GIT_AUTHOR_NAME=r.choice(['A', 'B b', 'C\u00e9 <x', ''])or 'A'))
    g('init', '-q', '-b', 'main')
    for n in range(r.randint(2, 9)):
        if n and r.random() < .3: g('checkout', '-q', '-B', r.choice(['one', 'two', 'x/y', 'main']), r.choice(['HEAD', 'HEAD~1', 'HEAD']))
        if n > 1 and r.random() < .25: g('merge', '-q', '-s', 'ours', '--no-edit', *r.sample(['one', 'two', 'main', 'x/y'], r.randint(1, 2)))
        for _ in range(r.randint(0, 3)):
            p = r.choice(NAMES); f = f'{d}/{p}'; q = r.random()
            if q < .15: g('rm', '-rqf', '--ignore-unmatch', p.split('/')[0])
            elif q < .3 and os.path.lexists(f): g('mv', '-f', p, r.choice(NAMES + ['new']))
            else:
                if os.path.lexists(f) and (os.path.islink(f) or not os.path.isdir(f)): os.remove(f) if r.random() < .3 else None
                try: os.makedirs(os.path.dirname(f), exist_ok=True)
                except OSError: continue
                if os.path.isdir(f): continue
                if q < .4 and not os.path.lexists(f): os.symlink('to\u00e9', f)
                elif not os.path.islink(f):
                    with open(f, 'ab') as h: h.write(b''.join(r.choice([b'line\n', b'x', b'\0\xff', b'data 5\n', b'more %d\n' % n]) for _ in range(r.randint(0, 6))))
                    os.chmod(f, r.choice([0o644, 0o644, 0o755]))
        g('add', '-A'); x = r.random()
        a = ['-c', 'i18n.commitEncoding=ISO-8859-1'] if x < .12 else []
        g(*a, 'commit', '-q', '--allow-empty', '--allow-empty-message', '--cleanup=verbatim', '-F', '-', i=r.choice([b'subj\n', b'no newline', b'', b'caf\xe9\n' if a else b'caf\xc3\xa9\n', b'\n\nlead\n\nbody\n\n']))
        if r.random() < .2: g('tag', f'l{n}')
        if r.random() < .2: g('tag', '-a', '-F', '-', f'an{n}', i=b'tag\n\nmsg')
        if r.random() < .05: g('tag', f'blob{n}', 'HEAD:a')
        if r.random() < .05: g('tag', '-am', 'nest', f'nest{n}', f'an{n}')
    return d, g
def opts(r):
    o = [x for x in ['--reencode=yes', '--reencode=no', '-M', '-C', '--full-tree', '--no-data', '--use-done-feature', '--mark-tags', '--show-original-ids', '--signed-tags=strip', '--fake-missing-tagger', '--reference-excluded-parents', '--anonymize', '--progress=2', '--export-marks=m', '--topo-order', '--date-order', '--refspec=refs/heads/*:refs/heads/z/*', '--no-merges', '--first-parent'] if r.random() < .13]
    if any('reenc' in x for x in o) is False and r.random() < .8: o.append('--reencode=no')
    o += [r.choice(['--tag-of-filtered-object=drop', '--tag-of-filtered-object=rewrite'])] if r.random() < .6 else []
    return o + r.choice([['--all'], ['--all'], ['main'], ['--branches'], ['--tags'], ['HEAD'], ['main', '--not', 'one'], ['one..main'], ['-2', 'main'], ['--all', '--', 'a', 'd'], ['main', '--', 'd']])
def exp(s):
    r = random.Random(s); d, g = build(r, s); a = opts(r); L = []
    for p in ('git', NG):
        x = subprocess.run([p, 'fast-export', *a], cwd=d, env=E, capture_output=True); m = f'{d}/m'
        L.append((x.returncode, x.stdout, x.stderr.replace(b'ngit', b'git'), open(m).read() if os.path.exists(m) else None))
        if os.path.exists(m): os.remove(m)
    return s, d, a, L
def imp(s):
    r = random.Random(s); d, g = build(r, s); st = g('fast-export', '--signed-tags=verbatim', '--reencode=no', *r.choice([[], ['-M'], ['--show-original-ids'], ['--full-tree'], ['--use-done-feature']]), '--all').stdout
    lines = st.split(b'\n'); q = r.random()
    if q < .5:
        for _ in range(r.randint(1, 3)):
            i = r.randrange(len(lines)); w = r.random()
            if w < .3: del lines[i]
            elif w < .5: lines.insert(i, r.choice([b'checkpoint', b'progress hi', b'# note', b'reset refs/heads/q', b'D a', b'deleteall', b'C a cc', b'R d dd', b'M 644 inline k\ndata 3\nabc', b'M 100755 :1 "q\\303\\251"', b'from :2', b'ls ""', b'get-mark :1', b'cat-blob :1', b'done', b'option git quiet', b'feature done', b'feature nope', b'N :1 :2', b'alias\nmark :900\nto :2', b'tag t9\nfrom :2\ntagger C <c@x> 1700000000 +0000\ndata 2\nhi', b'bogus']))
            elif w < .7: lines[i] = lines[r.randrange(len(lines))]
            else: lines[i] = re.sub(rb'\d', lambda m: str(r.randint(0, 9)).encode(), lines[i], count=1)
    st = b'\n'.join(lines); a = [x for x in ['--quiet', '--force', '--done', '--date-format=raw', '--date-format=raw-permissive', '--export-marks=m', '--max-pack-size=1m', '--depth=3', '--active-branches=1', '--allow-unsafe-features'] if r.random() < .15] ; L = []
    if '--quiet' not in a: a.append('--quiet')
    for p in ('git', NG):
        c = f'{TOP}/{s}-{len(L)}'; subprocess.run(['git', 'init', '-q', '--bare', c], env=E); x = subprocess.run([p, 'fast-import', *a], cwd=c, input=st, env=E, capture_output=True)
        f = lambda *b: subprocess.run(['git', *b], cwd=c, env=E, capture_output=True).stdout
        err = re.sub(rb'fast_import_crash_\d+', b'X', x.stderr.replace(b'ngit', b'git'))
        m = f'{c}/m'; mk = b''.join(sorted(open(m, 'rb').readlines())) if os.path.exists(m) else None
        L.append((x.returncode, x.stdout, err, f('for-each-ref', '--format=%(refname) %(objectname)'), mk, f('fsck', '--no-dangling') if len(L) else subprocess.run(['git', 'fsck', '--no-dangling'], cwd=c, env=E, capture_output=True).stdout))
    open(d + '.stream', 'wb').write(st); return s, d, a, L
bad = 0; show = int(os.environ.get('SHOW', 4)); C = int(os.environ.get('CHARS', 400))
with ThreadPoolExecutor(W) as ex:
    for s, d, a, L in ex.map(exp if K == 'e' else imp, range(SEED, SEED + N)):
        if L[0] != L[1]:
            bad += 1
            if bad <= show:
                print('##', s, d, a)
                for i, (x, y) in enumerate(zip(*L)):
                    if x != y:
                        if isinstance(x, bytes) and isinstance(y, bytes):
                            k = next((j for j in range(min(len(x), len(y))) if x[j] != y[j]), min(len(x), len(y))); x = x[max(0, k-80):k+C]; y = y[max(0, k-80):k+C]
                        print('  ', i, 'G', x); print('  ', i, 'N', y)
print(f'{K}: {N} runs, {bad} differ')
