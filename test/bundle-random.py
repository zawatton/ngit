#!/usr/bin/env python3
"""Random bundle comparison: bundle-random.py NGIT COUNT SCRATCH [SEED]."""
import os, random, shutil, subprocess, sys

ngit, count, scratch = os.path.abspath(sys.argv[1]), int(sys.argv[2]), os.path.abspath(sys.argv[3])
seed = int(sys.argv[4]) if len(sys.argv) > 4 else 1
env = dict(os.environ, GIT_CONFIG_NOSYSTEM='1', GIT_CONFIG_GLOBAL='/dev/null', LC_ALL='C.UTF-8',
           GIT_AUTHOR_NAME='T', GIT_AUTHOR_EMAIL='t@e', GIT_COMMITTER_NAME='T', GIT_COMMITTER_EMAIL='t@e')

def run(args, cwd):
    p = subprocess.run(args, cwd=cwd, env=env, capture_output=True, stdin=subprocess.DEVNULL, timeout=100)
    return p.returncode, p.stdout, p.stderr

def history(rng, repo):
    os.makedirs(repo)
    run(['git', 'init', '-q', '-b', 'main'], repo)
    time, branches, tags = 1700000000, ['main'], []
    for i in range(rng.randint(3, 10)):
        time += 100
        env['GIT_COMMITTER_DATE'] = env['GIT_AUTHOR_DATE'] = f'{time} +0900'
        action = rng.random()
        if i and action < 0.2:
            branches.append(f'b{i}')
            run(['git', 'checkout', '-q', '-b', f'b{i}', f'HEAD~{rng.randint(0, 1)}'], repo)
        elif i and action < 0.4:
            run(['git', 'checkout', '-q', rng.choice(branches)], repo)
        if i and rng.random() < 0.2:
            run(['git', 'merge', '-q', '--no-ff', '-X', 'ours', '-m', f'merge {i}', rng.choice(branches)], repo)
        with open(os.path.join(repo, f'f{rng.randint(0, 3)}'), 'a') as out:
            out.write(f'line {i}\n')
        run(['git', 'add', '.'], repo)
        run(['git', 'commit', '-qm', f'commit {i}'], repo)
        if rng.random() < 0.3:
            tags.append(f't{i}')
            run(['git', 'tag'] + (['-a', '-m', 'x'] if rng.random() < 0.5 else []) + [f't{i}'], repo)
    for name in ('GIT_COMMITTER_DATE', 'GIT_AUTHOR_DATE'):
        env.pop(name, None)
    return branches, tags, time

def revisions(rng, branches, tags, time):
    names = branches + tags + ['HEAD']
    pick = lambda: rng.choice(names) + rng.choice(['', '', '', '~1', '~2'])
    form = rng.choice(['one', 'many', 'range', 'sym', 'not', 'all', 'since', 'max'])
    if form == 'one':
        return [rng.choice(names)]
    if form == 'many':
        return [rng.choice(names) for _ in range(rng.randint(2, 4))]
    if form in ('range', 'sym'):
        return [pick() + ('..' if form == 'range' else '...') + rng.choice(names)]
    if form == 'not':
        return [rng.choice(names), '^' + pick()]
    if form == 'all':
        return [rng.choice(['--all', '--branches', '--tags'])]
    if form == 'since':
        return [f'--since={time - rng.randint(0, 500)}', '--all']
    return [f'-{rng.randint(1, 4)}'] + [rng.choice(names) for _ in range(2)]

failures = 0
for case in range(seed, seed + count):
    rng = random.Random(case)
    root = os.path.join(scratch, f'case{case}')
    shutil.rmtree(root, ignore_errors=True)
    repo = os.path.join(root, 'repo')
    args = revisions(rng, *history(rng, repo))
    results, problems = {}, []
    for tool in ('git', ngit):
        path = os.path.join(root, 'h')
        if os.path.exists(path):
            os.remove(path)
        code, _, err = run([tool, 'bundle', 'create', '-q', '../h', *args], repo)
        header = b''
        if code == 0:
            header = open(path, 'rb').read().split(b'\n\n')[0]
            os.rename(path, path + ('.git' if tool == 'git' else '.ngit'))
        results[tool] = (code, err, header)
    if results['git'] != results[ngit]:
        problems.append(f'create differs: {results["git"]} / {results[ngit]}')
    elif results['git'][0] == 0:
        # Each program reads the other's bundle in a repository holding the prerequisites.
        # git itself leaves a tag's object out of some packs, so an incomplete
        # result only counts when git's own bundle read by git is complete.
        complete = {}
        for reader, source in (('git', 'h.git'), ('git', 'h.ngit'), (ngit, 'h.git')):
            dest = os.path.join(root, 'dest')
            shutil.rmtree(dest, ignore_errors=True)
            shutil.copytree(repo, dest)
            required = [l[1:41] for l in results['git'][2].split(b'\n') if l.startswith(b'-')]
            shutil.rmtree(dest)
            run(['git', 'init', '-q', dest], root)
            for oid in required:
                run(['git', 'fetch', '-q', '../repo', oid.decode()], dest)
            code, out, err = run([reader, 'bundle', 'unbundle', '../' + source], dest)
            if code:
                problems.append(f'unbundle by {reader} failed: {err}')
                continue
            tips = [l.split()[0] for l in out.split(b'\n') if l]
            code, _, err = run(['git', 'rev-list', '--objects', '--quiet', *[t.decode() for t in tips]], dest)
            complete[reader, source] = code == 0
            if code and complete.get(('git', 'h.git'), True):
                problems.append(f'{source} read by {reader} is incomplete: {err}')
    if problems:
        failures += 1
        print(f'FAIL seed {case} {args}: ' + '; '.join(problems)[:600])
    else:
        shutil.rmtree(root)
print(f'bundle-random: {count - failures}/{count} without a difference (seeds {seed}..{seed + count - 1})')
sys.exit(1 if failures else 0)
