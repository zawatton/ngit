#!/usr/bin/env python3
"""Random git apply runs in subdirectories with --directory, -p and filters.
--3way is left out: ngit does not merge a patch that adds a file which exists.
Usage: apply-directory-random.py NGIT SEED COUNT [WORKERS]"""
import os, random, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
NG, SEED, N = os.path.abspath(sys.argv[1]), int(sys.argv[2]), int(sys.argv[3]); W = int(sys.argv[4]) if len(sys.argv) > 4 else 4
E = dict(os.environ, LC_ALL='C', GIT_CONFIG_GLOBAL='/dev/null', GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x')
TOP = tempfile.mkdtemp(); NAMES = ['g', 'd/g', 'd/e/g', 'd/e/h', 'x/g']
def git(d, *a, **k): return subprocess.run(['git', *a], cwd=d, env=E, capture_output=True, **k)
def one(s):
    r = random.Random(s); b = f'{TOP}/{s}'; d = b + '/G'; os.makedirs(d); git(d, 'init', '-q', '-b', 'main'); text = [f'l{i}\n' for i in range(9)]
    for n in NAMES: os.makedirs(os.path.dirname(f'{d}/{n}'), exist_ok=True); open(f'{d}/{n}', 'w').writelines(text)
    git(d, 'add', '.'); git(d, 'commit', '-qm', 'a'); shutil.copytree(d, b + '/N', symlinks=True); git(b + '/N', 'update-index', '-q', '--refresh')
    out = []
    for _ in range(r.randint(1, 3)):
        n = r.choice(NAMES + ['g', 'h', 'e/g', 'new', 'd/new']); q = r.random(); style = r.random() < .5
        head = f'diff --git a/{n} b/{n}\n' if style else r.choice(['', f'diff -u a/{n} b/{n}\n'])
        if q < .15: out.append(head + ('new file mode 100644\n' if style else '') + f'--- /dev/null\n+++ b/{n}\n@@ -0,0 +1 @@\n+new{r.choice(["", " "])}\n')
        elif q < .25: out.append(head + ('deleted file mode 100644\n' if style else '') + f'--- a/{n}\n+++ /dev/null\n@@ -1,9 +0,0 @@\n' + ''.join('-' + x for x in text))
        else: out.append(head + f'--- a/{n}\n+++ b/{n}\n@@ -1,4 +1,4 @@\n l0\n-l1\n+new{r.choice(["", "", " "])}\n l2\n l3\n')
    p = b + '/p'; open(p, 'w').write(''.join(out)); cwd = r.choice(['', 'd', 'd/e', 'x', 'd'])
    a = ['apply', *(x for x in ['--index', '--check', '--cached', '-R', '-v', '--reject', '--stat', '--numstat', '--summary', '--apply', '--whitespace=error'] if r.random() < .1)]
    a += r.choice([[], [], ['--directory=' + r.choice(['d', 'd/e', 'x', 'e', 'nope', 'd/'])]]) + r.choice([[], [], [], ['-p0'], ['-p2']]) + r.choice([[], [], [], ['--include=' + r.choice(['d/*', 'g', '*h'])], ['--exclude=' + r.choice(['d/*', 'g', '*h'])]])
    R = []
    for g, x in (('git', 'G'), (NG, 'N')):
        t = f'{b}/{x}'; q = subprocess.run([g, *a, p], cwd=f'{t}/{cwd}', env=E, capture_output=True)
        files = {os.path.relpath(os.path.join(y, f), t): open(os.path.join(y, f)).read() for y, _, z in os.walk(t) if '/.git' not in y for f in z}
        R.append((q.returncode, q.stdout, q.stderr.replace(b'ngit', b'git'), files, git(t, 'ls-files', '-s').stdout))
    return s, b, cwd, a, R
bad = 0; show = int(os.environ.get('SHOW', 4))
with ThreadPoolExecutor(W) as ex:
    for s, b, cwd, a, R in ex.map(one, range(SEED, SEED + N)):
        if R[0] != R[1]:
            bad += 1
            if bad <= show:
                print('##', s, b, repr(cwd), a)
                for x, y in zip(*R):
                    if x != y: print('  G', x if not isinstance(x, dict) else {k for k in set(x) | set(y) if x.get(k) != y.get(k)}); print('  N', '' if isinstance(y, dict) else y)
print(f'{N} runs, {bad} differ'); sys.exit(bad > 0)
