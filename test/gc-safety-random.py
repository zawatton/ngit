"""Clean up random repositories and check that no object still in use is lost.
gc-safety-random.py NGIT SEED COUNT [WORKERS]
The repositories mix replacements, grafted (shallow) history, linked worktrees,
stashes, staged and conflicted entries, alternates, kept packs, cruft packs,
detached heads and notes.  Each runs up to three cleaning commands, once with
git and once with NGIT.  Afterwards git must find every object that was in use
before, and NGIT may not lose an object that git keeps.
"""
import os, random, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

NG, SEED, N = os.path.abspath(sys.argv[1]), int(sys.argv[2]), int(sys.argv[3])
W = int(sys.argv[4]) if len(sys.argv) > 4 else 6
TOP = tempfile.mkdtemp()
ENV = dict(os.environ, LC_ALL='C', GIT_CONFIG_NOSYSTEM='1', GIT_CONFIG_GLOBAL='/dev/null', GIT_EDITOR='true',
           GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x')


def run(prog, args, cwd, t=None, data=b''):
    env = dict(ENV, GIT_COMMITTER_DATE=f'{t} +0000', GIT_AUTHOR_DATE=f'{t} +0000') if t else ENV
    return subprocess.run([prog, *args], cwd=cwd, env=env, input=data, capture_output=True, timeout=120)


def build(r, top):
    d = f'{top}/w'; os.makedirs(d); t = [1700000000]; feats = set()
    def g(*a, cwd=d, data=b''):
        t[0] += 60
        return run('git', a, cwd, t[0], data).stdout.decode('latin1').strip()
    g('init', '-q', '-b', 'main', *(['--object-format=sha256'] if r.random() < .1 else []))
    for k, v in (('gc.auto', '0'), ('maintenance.auto', 'false'), ('advice.detachedHead', 'false')): g('config', k, v)
    if r.random() < .3: g('config', 'core.logAllRefUpdates', 'false'); feats.add('nolog')
    def commit(n, cwd=d):
        for _ in range(r.randint(1, 3)):
            f = r.choice(['a', 'b c', 'd/e', 'd/f/g', 'h'])
            os.makedirs(os.path.dirname(f'{cwd}/{f}') or cwd, exist_ok=True)
            with open(f'{cwd}/{f}', 'w') as o: o.write(''.join(f'{i} {r.random()}\n' for i in range(r.randint(1, 30))))
        g('add', '-A', cwd=cwd); g('commit', '-qm', f'c{n}', cwd=cwd)
    for n in range(r.randint(3, 9)):
        commit(n); q = r.random()
        if q < .2: g('checkout', '-q', '-B', r.choice(['one', 'two', 'main']), r.choice(['HEAD', 'HEAD~1']))
        elif q < .3: g('commit', '-q', '--amend', '-m', 'amended')
        elif q < .4: g('reset', '-q', '--hard', 'HEAD~1')
        elif q < .6: g('repack', *r.choice([['-dq'], ['-adq'], ['-adq', '--cruft'], ['-dq', '--geometric=2']]))
        elif q < .7: g('tag', '-am', 'm', f't{n}')
        elif q < .75: g('tag', f'blob{n}', g('hash-object', '-w', '--stdin', data=b'only a tag %d\n' % n))
    commits = g('rev-list', '--all').split()
    def feat(name, p):
        if r.random() < p: feats.add(name); return True
    if feat('replace', .35):
        for old in r.sample(commits, min(len(commits), r.randint(1, 2))):
            how = r.random()
            if how < .5: new = g('commit-tree', '-m', 'stand-in', f'{old}^{{tree}}')
            else: new = g('commit-tree', '-m', 'other', g('mktree', data=b''))
            g('replace', '-f', old, new)
        blob = g('rev-parse', 'HEAD:a')
        if blob and r.random() < .5: g('replace', '-f', blob, g('hash-object', '-w', '--stdin', data=b'stand-in\n'))
    if feat('notes', .2): g('notes', 'add', '-m', 'note', 'HEAD')
    if feat('stash', .3):
        with open(f'{d}/a', 'w') as o: o.write('stashed %f\n' % r.random())
        g('stash', '-q')
    if feat('worktree', .35):
        g('worktree', 'add', '-q', '--detach', '../linked', r.choice(commits)); commit('w', f'{top}/linked')
        with open(f'{top}/linked/staged', 'w') as o: o.write('staged there %f\n' % r.random())
        g('add', 'staged', cwd=f'{top}/linked')
    if feat('conflict', .2):
        g('checkout', '-q', '-B', 'left', 'main', '-f')
        for side in ('left', 'right'):
            if side == 'right': g('checkout', '-q', '-B', 'right', 'left~1')
            with open(f'{d}/a', 'w') as o: o.write(f'{side} {r.random()}\n')
            g('add', '-A'); g('commit', '-qm', side)
        g('merge', '-q', 'left')
    elif feat('staged', .4):
        with open(f'{d}/staged', 'w') as o: o.write('staged %f\n' % r.random())
        g('add', 'staged')
        if r.random() < .5: g('write-tree')
    if feat('detached', .2): g('checkout', '-q', '-f', '--detach', r.choice(commits))
    if feat('unlogged', .3): shutil.rmtree(f'{d}/.git/logs', ignore_errors=True)
    if feat('dropped', .4): g('hash-object', '-w', '--stdin', data=b'nobody names this %f\n' % r.random())
    if feat('graph', .3): g('commit-graph', 'write', '--reachable')
    if feat('midx', .3): g('multi-pack-index', 'write')
    if feat('keep', .25):
        packs = [p for p in os.listdir(f'{d}/.git/objects/pack') if p.endswith('.pack')]
        if packs: open(f'{d}/.git/objects/pack/{r.choice(packs)[:-5]}.keep', 'w').close()
    if feat('alternate', .2):
        g('clone', '-q', '--shared', '--no-checkout', d, f'{top}/shared'); s = f'{top}/shared'
        g('checkout', '-q', '-f', cwd=s); commit('s', s); g('config', 'gc.auto', '0', cwd=s)
        return feats, 'shared'
    if feat('shallow', .2):
        g('clone', '-q', '--no-local', f'--depth={r.randint(1, 3)}', '--no-single-branch', f'file://{d}', f'{top}/shallow')
        commit('s', f'{top}/shallow'); return feats, 'shallow'
    return feats, 'w'


def commands(r):
    def old(): return r.choice(['now', 'never', '1.day.ago', '2.weeks.ago'])
    def one():
        q = r.random()
        if q < .3: return ['gc', '-q'] + r.sample([f'--prune={old()}', '--aggressive', r.choice(['--cruft', '--no-cruft']), '--keep-largest-pack'], r.randint(0, 2))
        if q < .65:
            a = ['repack', '-q'] + r.choice([['-a', '-d'], ['-A', '-d'], ['-d'], ['-a'], ['--cruft', '-d'], ['--geometric=2', '-d'],
                                            ['-A', '-d', f'--unpack-unreachable={old()}'], ['--cruft', '-d', f'--cruft-expiration={old()}'],
                                            ['-a', '-d', '-k'], ['-a', '-d', '--filter=blob:none']])
            return a + r.sample(['-l', '-f', '-F', '-n', '--write-midx', '--pack-kept-objects', '-i'], r.choice([0, 0, 1, 2]))
        if q < .75: return ['prune'] + r.choice([[], ['--expire=now'], [f'--expire={old()}']])
        if q < .8: return ['prune-packed', '-q']
        if q < .87: return ['-c', 'gc.autoDetach=false', '-c', 'maintenance.autoDetach=false', '-c', 'gc.auto=1', '-c', 'gc.autoPackLimit=1',
                            '-c', f'gc.pruneExpire={old()}', 'gc', '--auto', '-q']
        if q < .95: return ["maintenance", 'run', '--quiet'] + r.choice([[], ['--task=gc'], ['--task=loose-objects'], ['--task=incremental-repack'], ['--task=loose-objects', '--task=incremental-repack']])
        return ['multi-pack-index', r.choice(['expire', 'repack', 'write'])]
    return [one() for _ in range(r.randint(1, 3))]


def names(d):
    return {l.split()[0] for l in run('git', ['cat-file', '--batch-all-objects', '--batch-check'], d).stdout.splitlines()}


def in_use(d, top, kind):
    """Every name reachable without looking through replacements, from all worktrees."""
    out = set(); trees = [d] + ([f'{top}/linked'] if kind == 'w' and os.path.isdir(f'{top}/linked') else [])
    for w in trees:
        p = subprocess.run(['git', '--no-replace-objects', 'rev-list', '--objects', '--all', '--reflog', '--indexed-objects', 'HEAD'],
                           cwd=w, env=ENV, capture_output=True)
        out |= {l.split()[0] for l in p.stdout.splitlines()}
        out |= {l.split()[1] for l in run('git', ['ls-files', '-s'], w).stdout.splitlines()}
    return out


def one(seed):
    r = random.Random(seed); base = f'{TOP}/{seed}/base'; os.makedirs(base); feats, kind = build(r, base); cmds = commands(r); res = {}
    used = in_use(f'{base}/{kind}', base, kind)
    for name, prog in (('git', 'git'), ('ngit', NG)):
        # The same path for both: worktrees and alternates name absolute paths.
        live = f'{TOP}/{seed}/live'; shutil.copytree(base, live, symlinks=True)
        for root, _, files in os.walk(live):
            for f in files:
                p = os.path.join(root, f)
                if f in ('gitdir', '.git', 'alternates', 'commondir') and not os.path.islink(p):
                    s = open(p).read(); s2 = s.replace(base, live)
                    if s2 != s:
                        os.chmod(p, 0o644)
                        with open(p, 'w') as o: o.write(s2)
        log = []
        for c in cmds:
            p = run(prog, c, f'{live}/{kind}'); log.append((p.returncode, p.stderr[:200]))
        d = f'{live}/{kind}'
        fsck = run('git', ['--no-replace-objects', '-c', 'core.commitGraph=false', 'fsck', '--full', '--no-dangling', '--no-progress'], d)
        res[name] = (names(d), log, (fsck.returncode, fsck.stderr[:300])); shutil.rmtree(live)
    g, n = res['git'], res['ngit']; bad = []
    lost = {x for x in used if x not in n[0]}
    if lost - {x for x in used if x not in g[0]}: bad.append(('objects in use lost', sorted(lost)[:3]))
    elif g[0] - n[0]: bad.append(('git keeps', len(g[0] - n[0]), sorted(g[0] - n[0])[:2]))
    if n[0] - g[0]: bad.append(('only ngit keeps', len(n[0] - g[0])))
    if (g[2][0] == 0) != (n[2][0] == 0): bad.append(('fsck', g[2], n[2]))
    if [x[0] for x in g[1]] != [x[0] for x in n[1]]: bad.append(('status', g[1], n[1]))
    if not bad: shutil.rmtree(f'{TOP}/{seed}')
    return seed, sorted(feats), kind, cmds, bad


count = {}
with ThreadPoolExecutor(W) as pool:
    for seed, feats, kind, cmds, bad in pool.map(one, range(SEED, SEED + N)):
        if bad:
            count[bad[0][0]] = count.get(bad[0][0], 0) + 1
            print('##', seed, kind, ' '.join(feats), [' '.join(c) for c in cmds])
            for b in bad: print('  ', str(b)[:400])
print(f'gc-safety-random: {N} repositories, {sum(count.values())} differ', count or '')
sys.exit(1 if count else 0)
