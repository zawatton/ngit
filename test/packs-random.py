"""Random runs of the pack, graph and maintenance commands against git.  packrand.py NGIT SEED COUNT [WORKERS]"""
import glob, hashlib, os, random, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
NG, SEED, N = sys.argv[1], int(sys.argv[2]), int(sys.argv[3]); W = int(sys.argv[4]) if len(sys.argv) > 4 else 6
E = dict(os.environ, LC_ALL='C', GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x', GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')
TOP = tempfile.mkdtemp(); ONLY = os.environ.get('ONLY')
def run(p, a, d, i=None, t=0):
    e = dict(E, GIT_CONFIG_GLOBAL=f'{os.path.dirname(d)}/cfg-{os.path.basename(d)}')
    if t: e['GIT_AUTHOR_DATE'] = e['GIT_COMMITTER_DATE'] = f'{t} +0000'
    return subprocess.run([p, *a], cwd=d, input=i if i is not None else b'', env=e, capture_output=True)
def build(r, d):
    os.makedirs(d); g = lambda *a, **k: run('git', a, d, **k); t = 1700000000
    g('init', '-q', '-b', 'main', *(['--object-format=sha256'] if r.random() < .08 else []))
    g('config', 'gc.auto', '0'); g('config', 'maintenance.auto', 'false'); big = [f'line {i} {r.random()}\n' for i in range(r.randint(1, 80))]
    for n in range(r.randint(1, 9)):
        t += 100
        if n and r.random() < .25: g('checkout', '-q', '-B', r.choice(['one', 'two', 'main']), r.choice(['HEAD', 'HEAD~1']))
        if n > 1 and r.random() < .25: g('merge', '-q', '-s', 'ours', '--no-edit', r.choice(['one', 'two', 'main']), t=t)
        for _ in range(r.randint(1, 3)):
            f = r.choice(['a', 'b c', 'd/e', 'd/f', 'h\u00e9']); os.makedirs(os.path.dirname(f'{d}/{f}') or d, exist_ok=True)
            big[r.randrange(len(big))] = f'new {n} {r.random()}\n'; open(f'{d}/{f}', 'w').write(''.join(big[:r.randint(1, len(big))]))
        g('add', '-A'); g('commit', '-qm', f'c{n}', t=t)
        if r.random() < .15: g('tag', '-am', 'm', f't{n}', t=t)
        if r.random() < .1: g('commit', '-q', '--amend', '-m', 'gone', t=t)
        q = r.random()
        if q < .3: g('repack', '-dq')
        elif q < .36: g('repack', '-adq')
        elif q < .4: g('repack', '-q')
    if r.random() < .3: g('reflog', 'expire', '--expire=now', '--all')
    for x in ([['commit-graph', 'write', '--reachable']], [['multi-pack-index', 'write']], [['commit-graph', 'write', '--reachable', '--split', '--changed-paths']], [['gc', '-q']]):
        if r.random() < .15: g(*x[0])
    if r.random() < .15: g('hash-object', '-w', '--stdin', i=b'dangling')
    if r.random() < .06:
        for f in glob.glob(d + '/.git/objects/info/commit-graph') + glob.glob(d + '/.git/objects/pack/multi-pack-index'):
            os.chmod(f, 0o644); b = bytearray(open(f, 'rb').read()); b[r.randrange(len(b))] ^= 1 << r.randrange(8); open(f, 'wb').write(b)
def cmd(r, d):
    P = sorted(os.path.basename(x) for x in glob.glob(d + '/.git/objects/pack/*.idx')); one = r.choice(P) if P else 'pack-x.idx'; pick = lambda p, *a: [x for x in a if r.random() < p]
    k = ONLY or r.choice(['graph', 'graph', 'midx', 'midx', 'maint', 'maint', 'gc', 'repack', 'repack', 'prune', 'small', 'small', 'packobj', 'unpack', 'count'])
    if k == 'graph':
        if r.random() < .3: return ['commit-graph', 'verify', *pick(.3, '--shallow'), *pick(.3, '--no-progress')], None
        s = r.choice(['--reachable', '--reachable', '--reachable', '--stdin-commits', '--stdin-packs', None]); i = None
        if s == '--stdin-commits': i = run('git', ['rev-list', f'-{r.randint(1, 4)}', 'HEAD'], d).stdout + r.choice([b'', b'', b'zz\n', b'0' * 40 + b'\n'])
        if s == '--stdin-packs': i = '\n'.join(r.sample(P, min(len(P), r.randint(0, 2))) + r.choice([[], [], ['pack-no.idx']])).encode()
        return ['commit-graph', 'write', *([s] if s else []), *pick(.25, '--append', '--changed-paths', '--no-changed-paths', '--no-progress', '--max-new-filters=1'), *r.choice([[], [], ['--split'], ['--split=no-merge'], ['--split=replace'], ['--split', '--size-multiple=1'], ['--split', '--max-commits=2'], ['--split', '--expire-time=now']])], i
    if k == 'midx':
        s = r.choice(['write', 'write', 'verify', 'expire', 'repack']); a = pick(.3, '--no-progress')
        if s == 'write': a += pick(.25, f'--preferred-pack={one}') + pick(.1, '--preferred-pack=nope') + pick(.12, '--bitmap')
        if s == 'repack': a += pick(.6, f'--batch-size={r.choice(["0", "1", "500", "1k", "2g", "x"])}')
        if s == 'write' and r.random() < .2: return ['multi-pack-index', 'write', '--stdin-packs', *a], '\n'.join(r.sample(P, min(len(P), r.randint(0, 2)))).encode()
        return ['multi-pack-index', s, *a], None
    if k == 'maint':
        if r.random() < .15: return ['maintenance', r.choice(['register', 'unregister', 'unregister', 'nope', 'run']), *pick(.3, '--force')], None
        return [*r.choice([[], [], [], ['-c', 'maintenance.gc.enabled=false'], ['-c', 'maintenance.commit-graph.enabled=true'], ['-c', 'maintenance.strategy=incremental'], ['-c', 'maintenance.loose-objects.auto=1'], ['-c', 'maintenance.incremental-repack.auto=1']]), 'maintenance', 'run', *(f'--task={t}' for t in r.sample(['gc', 'commit-graph', 'prefetch', 'loose-objects', 'incremental-repack', 'pack-refs'], r.randint(0, 2))), *pick(.15, '--auto'), *pick(.1, '--schedule=daily', '--schedule=hourly'), *pick(.5, '--quiet')], None
    if k == 'gc': return ['gc', *pick(.25, '--cruft', '--no-cruft', '--prune=now', '--no-prune', '--keep-largest-pack', '--aggressive', '--auto'), *pick(.8, '-q')], None
    if k == 'repack': return ['repack', *pick(.3, '-a', '-A', '-d', '-l', '-f', '-F', '-n', '-k', '-i', '--cruft', '--write-midx', '--geometric=2', '--depth=3', '--window=5', '--unpack-unreachable=now', '--cruft-expiration=now', '--pack-kept-objects', f'--keep-pack={one[:-4]}.pack', '--filter=blob:none', '--write-bitmap-index', '--window-memory=1m', '--threads=1', '--max-pack-size=1m')[:4], '-q'], None
    if k == 'prune': return r.choice([['prune', *pick(.4, '-n', '-v', '--expire=now', '--expire=2.weeks.ago', '--progress', 'HEAD')], ['prune-packed', *pick(.4, '-n', '-q')], ['pack-redundant', '--i-still-use-this', *pick(.4, '--verbose', '--all', '--alt-odb'), *pick(.2, one[:-4])]]), None
    if k == 'count': return r.choice([['count-objects', '-v'], ['fsck', *pick(.4, '--unreachable', '--full', '--connectivity-only', '--no-dangling', '--strict')], ['verify-pack', *pick(.4, '-v', '-s'), '.git/objects/pack/' + one], ['cat-file', '--batch-all-objects', '--batch-check=%(objectname) %(objecttype)'], ['log', '--oneline', '--all'], ['log', '--oneline', '--', 'd/e'], ['merge-base', '--all', 'HEAD', 'main']]), None
    if k == 'small':
        if r.random() < .35: return ['update-server-info', *pick(.4, '-f')], None
        b = open(f'{d}/.git/objects/pack/{one}', 'rb').read() if P else b''; q = r.random()
        return ['show-index', *pick(.2, '--object-format=sha256', '--object-format=sha1')], b if q < .75 else b[:r.randint(0, len(b))]
    p = f'{d}/.git/objects/pack/{one[:-4]}.pack'; b = open(p, 'rb').read() if P else b''
    if k == 'unpack':
        if r.random() < .15: b = b[:r.randint(0, len(b))]
        elif r.random() < .1 and b: b = bytearray(b); b[r.randrange(len(b))] ^= 4; b = bytes(b)
        return r.choice([['unpack-objects', *pick(.3, '-n', '-r', '--strict', '--max-input-size=100'), *pick(.8, '-q')], ['index-pack', '--stdin', *pick(.3, '--fix-thin', '--keep', '--strict', '--keep=why', '--max-input-size=100', '--rev-index', '--no-rev-index')]]), b
    revs = r.choice([b'main\n', b'--all\n', b'main\n^HEAD~1\n', b'HEAD\n--not\nHEAD~2\n', b'nope\n', b'HEAD^{tree}\n'])
    return ['pack-objects', '--revs', '-q', *pick(.25, '--thin', '--all', '--unpacked', '--include-tag', '--incremental', '--local', '--window=0', '--depth=2', '--no-reuse-delta', '--delta-base-offset', '--non-empty', '--filter=blob:none', '--keep-true-parents'), r.choice(['--stdout', '../out-' + os.path.basename(d) + '/p'])], revs
def state(d):
    o = d + '/.git/objects'; out = {}; g = lambda *a, **k: run('git', a, d, **k)
    out['loose'] = sorted(x[len(o):] for x in glob.glob(o + '/[0-9a-f][0-9a-f]/*'))
    fmt = ['--object-format=sha256'] if len((out['loose'] + ['x' * 40])[0]) > 60 or b'sha256' in open(d + '/.git/config', 'rb').read() else []
    out['packs'] = sorted((' '.join(sorted(l.split()[1].decode() for l in g('show-index', *fmt, i=open(x, 'rb').read()).stdout.splitlines())), ' '.join(sorted(y.rsplit('.', 1)[1] for y in glob.glob(x[:-3] + '*')))) for x in glob.glob(o + '/pack/pack-*.idx') + glob.glob(d + '/../out-' + os.path.basename(d) + '/*.idx'))
    names = sorted(os.path.basename(x) for x in glob.glob(o + '/pack/*.idx'))
    for f in glob.glob(o + '/info/**', recursive=True) + glob.glob(o + '/pack/multi-pack-index*') + [d + '/.git/info/refs', d + '/.git/packed-refs', f'{os.path.dirname(d)}/cfg-{os.path.basename(d)}']:
        if os.path.isfile(f):
            b = open(f, 'rb').read().replace(d.encode(), b'REPO'); n = f.replace(d, '').replace(os.path.basename(d), 'X')
            out['file ' + n] = re.sub('pack-[0-9a-f]{40,}', 'pack-*', b.decode('latin1')) if b[:4] not in (b'CGPH', b'MIDX') and len(b) < 3000 else (names if b[:4] == b'MIDX' else 0, hashlib.sha1(b).hexdigest())
    out['refs'] = g('for-each-ref').stdout; out['reflog'] = g('reflog').stdout; out['fsck'] = g('fsck', '--no-dangling').stdout
    return out
def one(s):
    r = random.Random(s); b = f'{TOP}/{s}'; os.makedirs(b); build(r, b + '/base'); X = [b + '/G', b + '/N']; bad = []
    for x in X: shutil.copytree(b + '/base', x, symlinks=True); os.makedirs(f'{b}/out-{os.path.basename(x)}')
    seq = []
    for _ in range(r.randint(1, 3)):
        a, i = cmd(r, X[0]); seq.append(a); R = []
        for p, x in zip(('git', NG), X):
            if a[0] == 'pack-objects' and a[-1] != '--stdout': a = a[:-1] + [f'../out-{os.path.basename(x)}/p']
            y = run(p, a, x, i); o = y.stdout; e = y.stderr.replace(b'ngit', b'git').replace(x.encode(), b'REPO')
            if o[:4] == b'PACK': o = b'PACK %d' % int.from_bytes(o[8:12], 'big')
            if a[0] in ('verify-pack', 'pack-objects', 'count-objects', 'index-pack'): o = re.sub(rb'[0-9a-f]{40,64}\.|\b[0-9]+ [0-9]+( [0-9]+ [0-9a-f]{40,64})?$|size-pack: .*|^(pack\t|keep\t)?[0-9a-f]{40,64}\n?$', b'*', o, flags=re.M)
            e = re.sub(rb'pack-[0-9a-f]+|\.tmp-\d+|tmp_\w+', b'*', e); R.append((y.returncode, o, e))
        if R[0] != R[1]: bad.append((a, R)); break
        A, B = state(X[0]), state(X[1])
        if A != B:
            for n in sorted(set(A) | set(B)):
                if A.get(n) != B.get(n):
                    if isinstance(A.get(n), tuple) and isinstance(B.get(n), tuple) and A[n][0] != B[n][0]: continue
                    bad.append((a, ((n, A.get(n)), (n, B.get(n)))))
            if bad: break
    return s, b, seq, bad
bad = 0; show = int(os.environ.get('SHOW', 5)); C = int(os.environ.get('CHARS', 300)); per = {}
with ThreadPoolExecutor(W) as ex:
    for s, b, seq, B in ex.map(one, range(SEED, SEED + N)):
        if B:
            bad += 1; k = next(x for x in B[0][0] if not x.startswith('-') and '=' not in x); per[k] = per.get(k, 0) + 1
            if bad <= show:
                print('##', s, b, seq)
                for a, (x, y) in B[:3]:
                    for p, q in zip(x, y):
                        if p != q:
                            p, q = (repr(p), repr(q)); j = next((j for j in range(min(len(p), len(q))) if p[j] != q[j]), 0); j = max(0, j - 60); print('   G', p[j:j+C]); print('   N', q[j:j+C])
print(f'{N} runs, {bad} differ', per)
sys.exit(1 if bad else 0)
