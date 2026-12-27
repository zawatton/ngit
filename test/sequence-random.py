#!/usr/bin/env python3
"""Random histories and option mixes of cherry-pick, revert, merge, pull and
rebase, each followed by --continue, --abort, --skip or --quit when it stops;
git and ngit must agree on output, exit codes, refs, reflogs, commits, index,
work tree and state files.

  test/sequence-random.py [NGIT] [--seeds 1,2,3] [--seconds 60]
  test/sequence-random.py [NGIT] --seeds 3 --keep RUN FOLDER

Every run is derived from its seed and number alone, so --keep rebuilds one of
them and leaves the two repositories in FOLDER/g (git) and FOLDER/n (ngit).
The seeds run in parallel over the CPUs this process may use.
"""

import argparse
import concurrent.futures
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
import time

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def environment(home):
    env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
    env.update(GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C',
               GIT_AUTHOR_NAME='A U', GIT_AUTHOR_EMAIL='a@u', GIT_COMMITTER_NAME='C O',
               GIT_COMMITTER_EMAIL='c@o', GIT_AUTHOR_DATE='1700000000 +0900',
               GIT_COMMITTER_DATE='1700000000 +0900', GIT_EDITOR='true', HOME=home)
    return env


def run(c, d, env):
    try:
        p = subprocess.run(c, cwd=d, env=env, stdin=subprocess.DEVNULL, capture_output=True,
                           timeout=40)
    except subprocess.TimeoutExpired:
        return ('timeout', b'', b'')
    return p.returncode, p.stdout, p.stderr


STATE = ('git for-each-ref; cat .git/HEAD; git cat-file commit HEAD; '
         'git log --format=%H%n%B%an%ad%cn%cd -8; git status --porcelain=v2 --ignored; git diff; '
         'git ls-files -s; for f in MERGE_HEAD MERGE_MSG MERGE_MODE CHERRY_PICK_HEAD REVERT_HEAD '
         'ORIG_HEAD REBASE_HEAD SQUASH_MSG rebase-merge/done rebase-merge/git-rebase-todo '
         'rebase-merge/msgnum rebase-merge/end; do echo $f; cat .git/$f; done 2>&1; '
         'ls .git/sequencer .git/rebase-merge 2>&1; git reflog -6 --format="%gd %gs"; '
         'git reflog main -4 --format="%gs"; cat f a b')


def build(d, r, env):
    s=['git init -q -b main']; L=[str(i) for i in range(14)]
    def w(): return "printf '%s\\n' > f"%('\\n'.join(L))
    s+=[w(),'echo a>a','echo b>b','git add .','git commit -qm base']
    base=list(L)
    for br in ('main','side'):
        if br=='side': s+=['git checkout -q -b side HEAD~%d'%n]; L=list(base)
        n=r.randint(1,3)
        for k in range(n):
            m=r.choice('eeeewnab')
            if m=='e': L[r.randrange(14)]=br+str(k)
            elif m=='w': i=r.randrange(14); L[i]='  '+L[i]
            s+=[w()]
            if m=='n': pass
            if m in 'ab': s+=['echo %s%d >>%s'%(br,k,m)]
            if m=='a' and r.random()<.3: s+=['git mv a a2-'+br+' 2>/dev/null || true']
            s+=['git add -A',"git commit -q --allow-empty -m '%s %d' -m 'body %s' --author='%s <x@y>' --date='16000000%02d +0000'"%(br,k,m,r.choice(['Q W','Z']),k)]
    s+=['git tag -a -m t tside side','git checkout -q main']
    if r.random()<.15: s+=['echo dirty >>b']
    if r.random()<.1: s+=['git checkout -q --detach']
    p=run(['sh','-c','set -e\n'+'\n'.join(s)],d,env); assert p[0]==0,p
def some(r,o,k): return [x for g in r.sample(o,r.randint(0,k)) for x in g.split()]
X=['-Xours','-X theirs','-Xignore-space-change','--strategy-option=ignore-all-space','-Xno-renames','-Xpatience']
P=X+['--allow-empty','--keep-redundant-commits','--empty=drop','--empty=keep','--empty=stop','--ff','-x','-s','-n','--cleanup=verbatim','--cleanup=scissors','-e','--strategy=ort','--allow-empty-message','--no-commit','--commit','--no-edit']
V=X+['-e','--no-edit','-s','-n','--reference','--cleanup=whitespace','--strategy=ort','--commit']
M=X+['-v','--summary','--no-stat','--no-ff','--squash','--no-commit','--signoff','--log','--log=1','--edit','--cleanup=strip','--progress','--overwrite-ignore','--allow-unrelated-histories','--commit','--ff-only','-q','--autostash']
B=X+['--keep-base','--signoff','--committer-date-is-author-date','--ignore-date','--reset-author-date','--force-rebase','--no-ff','-v','--no-stat','--stat','--merge','--ignore-whitespace','--empty=keep','--empty=drop','--no-keep-empty','--autostash','--reapply-cherry-picks','--no-reapply-cherry-picks','--keep-empty','--empty=stop','-q','--exec true','--exec false','-x true']
def command(r):
    k=r.random()
    if k<.3: return ['cherry-pick']+some(r,P,3)+[r.choice(['side','side~1..side','main..side','HEAD','side HEAD'])]
    if k<.42: return ['revert']+some(r,V,2)+[r.choice(['HEAD','HEAD~1','HEAD~1..HEAD'])]
    if k<.62: return ['merge']+some(r,M,3)+[r.choice(['side','tside'])]
    if k<.72: return ['pull']+some(r,M,3)+['.','side']
    return ['rebase']+some(r,B,3)+[r.choice(['side','--onto side HEAD~1','side~1'])]


def unclocked(result):
    """Hide what --reset-author-date takes from the clock."""
    out = []
    for code, stdout, stderr in result:
        texts = [re.sub(rb'\b[0-9a-f]{7,64}\b', b'HEX', t) for t in (stdout, stderr)]
        texts = [re.sub(rb'\b(?!1700000000|16000000)1[0-9]{9}\b', b'NOW', t) for t in texts]
        texts = [re.sub(rb'\w{3} \w{3} \d+ \d\d:\d\d:\d\d 20(?!23|20)\d\d [-+]\d{4}', b'DATE', t)
                 for t in texts]
        out.append((code, texts[0], texts[1]))
    return out


def one(ngit, top, seed, n, keep=None):
    """Run case N of SEED; return a line describing the difference, or None."""
    r = random.Random('%d:%d' % (seed, n))
    env = environment(top)
    base = tempfile.mkdtemp(dir=top)
    os.mkdir(base + '/b')
    build(base + '/b', r, env)
    c = ' '.join(command(r)).split()
    follow = [c[0] if c[0] != 'pull' else 'merge',
              r.choice(['--continue', '--abort', '--skip', '--quit'])]
    fix = r.random() < .6
    res = []
    for tool, name in (('git', 'g'), (ngit, 'n')):
        work = base + '/w'
        shutil.copytree(base + '/b', work, symlinks=True)
        o = [run([tool] + c, work, env), run(['sh', '-c', STATE], work, env)]
        if o[0][0] != 0:
            if fix:
                run(['git', 'add', '-A'], work, env)
            o += [run([tool] + follow, work, env), run(['sh', '-c', STATE], work, env)]
        if keep:
            shutil.copytree(work, os.path.join(keep, name), symlinks=True)
        shutil.rmtree(work, True)
        res.append(o)
    shutil.rmtree(base, True)
    if '--reset-author-date' in c or '--ignore-date' in c:
        res = [unclocked(o) for o in res]
    if res[0] == res[1]:
        return None
    i = next((k for k, (x, y) in enumerate(zip(*res)) if x != y), min(map(len, res)) - 1)
    x, y = res[0][i], res[1][i]
    j = next((k for k in range(3) if x[k] != y[k]), 0)
    if j:
        pairs = zip(x[j].split(b'\n') + [b'<end>'], y[j].split(b'\n') + [b'<end>'])
        what = next(('%r / %r' % (u[:110], v[:110]) for u, v in pairs if u != v), 'length')
    else:
        what = '%s / %s %r' % (x[0], y[0], y[2][-160:])
    return 'seed %d run %d: %s | %s%s | part %d %s: %s' % (
        seed, n, ' '.join(c), ' '.join(follow) if i > 1 else '', ' fix' if fix else '',
        i, ('exit', 'out', 'err')[j], what)


def main():
    cpus = len(os.sched_getaffinity(0))
    parser = argparse.ArgumentParser(description=__doc__.split('\n\n')[0])
    parser.add_argument('ngit', nargs='?',
                        default=os.environ.get('NGIT', os.path.join(ROOT, 'bin', 'ngit')))
    parser.add_argument('--seeds', default=','.join(map(str, range(1, cpus + 1))))
    parser.add_argument('--seconds', type=float, default=60)
    parser.add_argument('--keep', nargs=2, metavar=('RUN', 'FOLDER'))
    args = parser.parse_args()
    ngit = os.path.abspath(args.ngit)
    seeds = [int(s) for s in args.seeds.split(',')]
    with tempfile.TemporaryDirectory(prefix='sequence-random-') as top:
        if args.keep:
            line = one(ngit, top, seeds[0], int(args.keep[0]), os.path.abspath(args.keep[1]))
            print(line or 'no difference')
            return 1 if line else 0
        end = time.time() + args.seconds
        workers = min(cpus, len(seeds))

        def lane(index):
            # Each worker takes every WORKERS-th seed and shares its time among them.
            mine = seeds[index::workers]
            runs, bad = 0, 0
            start = time.time()
            for k, seed in enumerate(mine):
                stop = start + (end - start) * (k + 1) / len(mine)
                n = 0
                while time.time() < stop:
                    n += 1
                    runs += 1
                    line = one(ngit, top, seed, n)
                    if line:
                        bad += 1
                        print(line, flush=True)
            return runs, bad

        with concurrent.futures.ThreadPoolExecutor(workers) as pool:
            totals = list(pool.map(lane, range(workers)))
    runs, bad = map(sum, zip(*totals))
    print('sequence-random: %d runs, %d differ' % (runs, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
