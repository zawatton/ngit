#!/usr/bin/env python3
"""Random cases of the small commands against git.

Usage: small-random.py NGIT SEED COUNT [WORKERS]   (ONLY=command)
"""
import os, random, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
ng, seed, count = os.path.abspath(sys.argv[1]), int(sys.argv[2]), int(sys.argv[3])
top = tempfile.mkdtemp()
ENV = dict(os.environ, HOME=top, LC_ALL='C', TZ='UTC', GIT_CONFIG_NOSYSTEM='1', GIT_PAGER='cat', GIT_EDITOR='true', GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x')
ENV.pop('GIT_CONFIG_GLOBAL', None)
def make(r, d):
    os.makedirs(d); clock = [1700000000]
    def g(*a):
        if r.random() < .8: clock[0] += r.choice([1, 60, 90000])
        e = dict(ENV, GIT_AUTHOR_DATE=f'{clock[0]} +0000', GIT_COMMITTER_DATE=f'{clock[0]} +0000', GIT_AUTHOR_NAME=r.choice(['A', 'Bob', 'Carl']), GIT_AUTHOR_EMAIL=r.choice(['a@x', 'b@y']))
        return subprocess.run(['git', *a], cwd=d, env=e, capture_output=True)
    g('init', '-q', '-b', 'main'); names = ['a.c', 'sub/b.txt', 'sub/deep/c', 'd e', 'x.bin']
    n = r.randint(2, 9)
    for i in range(n):
        for f in r.sample(names, r.randint(1, 3)):
            os.makedirs(os.path.dirname(f'{d}/{f}') or d, exist_ok=True)
            open(f'{d}/{f}', 'a').write(r.choice(['one\n', 'two\r\n', 'three', '\n', 'four\n' * 3]))
        if i == 1: open(f'{d}/.gitattributes', 'w').write(r.choice(['*.c diff=cpp text\n', '*.bin binary\nsub/* foo=bar -text\n', '[attr]m a -b c=d\n*.txt m\na.c !text eol=crlf\n']))
        if i == 1 and r.random() < .5: open(f'{d}/.mailmap', 'w').write(r.choice(['New <new@x> <a@x>\n', 'Robert <r@x> Bob <b@y>\n<z@x> <a@x>\n']))
        g('add', '-A'); g('commit', '-qm', f'c{i}\n\nbody {i}')
        if r.random() < .3: g('tag', *r.choice([[], ['-a', '-m', f'tag {i}']]), r.choice(['v', 'z/', 'rel-']) + str(i))
        if r.random() < .3: g('checkout', '-q', '-b', r.choice(['b', 'f/', 'topic']) + str(i))
        if r.random() < .25: g('checkout', '-q', 'main')
        if r.random() < .2: g('merge', '-q', '--no-edit', '-X', 'ours', r.choice(['b1', 'f/2', 'topic1', 'main']))
    for _ in range(r.randint(0, 2)):
        open(f'{d}/' + r.choice(['a.c', 'new', 'n2']), 'a').write('w\n')
    if r.random() < .3: g('add', '-A')
    if r.random() < .3: g('gc', '-q')
    return n
def rev(r): return r.choice(['HEAD', 'HEAD~1', 'main', 'HEAD^2', 'v1', 'v2', 'rel-1', 'HEAD^{tree}', 'main~2', 'z/3', 'topic1'])
def path(r): return r.choice(['a.c', 'sub', 'sub/b.txt', 'd e', 'x.bin', '.', 'nope', 'new'])
def some(r, *xs): return [x for x in xs if r.random() < .3]
def column(r):
    words = '\n'.join(r.choice(['', 'a', 'bb', 'word' * r.randint(1, 5), 'x y', '\u3042\u3044', '\033[31mred\033[m']) for _ in range(r.randint(0, 30)))
    return ['column', *some(r, '--mode=' + r.choice(['always', 'column', 'row', 'plain', 'dense', 'column,dense', 'row,nodense', 'never', 'auto', 'bad']), f'--width={r.choice([0, 1, 20, 40, 80, 200])}', '--indent=' + r.choice(['', '  ', '>>']), f'--padding={r.randint(0, 4)}', '--nl=' + r.choice(['', '|\n', '\\n']), '--raw-mode=' + str(r.choice([0, 1, 16, 17, 31, 48, 144])))], (words + r.choice(['', '\n'])).encode()
def attr(r):
    a = ['check-attr', *some(r, '-z', '--cached', '--source=' + rev(r))]
    if r.random() < .3: return a + ['-a', *([] if r.random() < .5 else ['--']), path(r), path(r)], b''
    if r.random() < .3: return a + ['--stdin', r.choice(['text', '-a', 'diff'])], ('a.c\0sub/b.txt\0' if '-z' in a else 'a.c\n"d e"\nsub/b.txt\n').encode()
    return a + [r.choice(['text', 'diff', 'foo', 'a']), r.choice(['eol', 'b', 'binary']), '--', path(r), path(r)], b''
def lsf(r):
    f = ''.join(r.choice(['%(objectname)', '%(objectmode)', '%(objecttype)', '%(objectsize)', '%(objectsize:padded)', '%(stage)', '%(eolinfo:index)', '%(eolinfo:worktree)', '%(eolattr)', '%(path)', '%%', '%x41', '%x00', ' ', '\t', '%(bad)', '%n'] if r.random() < .2 else ['%(objectname)', '%(objectmode)', '%(objecttype)', '%(objectsize:padded)', '%(stage)', '%(eolinfo:index)', '%(eolinfo:worktree)', '%(eolattr)', '%(path)', ' ']) for _ in range(r.randint(1, 5)))
    return ['ls-files', '--format=' + f, *some(r, '-z', '-c', '-m', '-d', '--abbrev=6', '-s', '-o', '--deduplicate'), *some(r, path(r))], b''
def namerev(r):
    a = ['name-rev', *some(r, '--tags', '--name-only', '--no-undefined', '--always', '--refs=' + r.choice(['v*', 'refs/heads/*', '*1', 'z/*']), '--exclude=' + r.choice(['*2', 'main']))]
    k = r.random()
    if k < .3: return [x for x in a if x != '--no-undefined'] + ['--all'], b''
    if k < .5: return a + ['--annotate-stdin'], b'HEAD @H@ x\n(@H@)\nz@H@\n0123456789012345678901234567890123456789\n'
    return a + [rev(r) for _ in range(r.randint(1, 3))], b''
def replace(r):
    k = r.choice(['make', 'graft', 'list', 'delete', 'force', 'edit', 'convert', 'tree'])
    fmt = ['--format=' + r.choice(['short', 'medium', 'long', 'bad'])]
    return [['replace', rev(r), rev(r)], ['replace', '--graft', rev(r), *[rev(r) for _ in range(r.randint(0, 2))]], ['replace', *r.choice([[], ['-l'], fmt]), *r.choice([[], ['*a*']])], ['replace', '-d', rev(r)], ['replace', '-f', rev(r), rev(r)], ['replace', '--edit', *some(r, '--raw'), rev(r)], ['replace', '--convert-graft-file'], ['replace', '--raw', rev(r), rev(r)]][['make', 'graft', 'list', 'delete', 'force', 'edit', 'convert', 'tree'].index(k)], b''
def pull(r): return ['request-pull', *some(r, '-p'), rev(r), r.choice(['.', './.git', '/nope', '../x']), *some(r, r.choice([rev(r), 'main:main', 'HEAD:refs/heads/main', 'nope']))], b''
def mailmap(r): return ['check-mailmap', *some(r, '--stdin', '--mailmap-file=.mailmap', '--mailmap-blob=HEAD:.mailmap'), *[r.choice(['A <a@x>', 'Bob <b@y>', '<a@x>', 'bob <B@Y>', 'a@x', 'zz']) for _ in range(r.randint(0, 2))]], b'A <a@x>\nBob <b@y>\nq\n'
def hook(r): return ['hook', 'run', *some(r, '--ignore-missing', '--to-stdin=a.c'), r.choice(['pre-commit', 'h2', 'none']), *r.choice([[], ['--'], ['--', 'x', 'y z'], ['x']])], b''
def each(r): return ['for-each-repo', *some(r, '--keep-going'), '--config=' + r.choice(['m.repo', 'none', 'bad']), *r.choice([['rev-parse', 'HEAD'], ['status', '-s'], ['nosuch'], [], ['cat-file', '-e', 'zz'], ['--', 'branch']])], b''
def tag(r): return ['tag', *some(r, '-a', '-f'), *some(r, '--trailer=' + r.choice(['A: b', 'sign=me', 'x', 'k:'])), '-m', r.choice(['msg', 'msg\n\nA: old', 't\n\nbody\n']), r.choice(['n1', 'v1']), rev(r)], b''
def refs(r): return ['refs', *r.choice([['verify'], ['verify', '--strict'], ['verify', '--verbose'], ['migrate', '--ref-format=files'], ['migrate'], ['migrate', '--ref-format=bad'], ['migrate', '--dry-run', '--ref-format=files'], [], ['x'], ['verify', 'x']])], b''
def addx(r): return ['add', *r.choice([['-e'], ['-N'], ['-A', '-n'], ['--chmod=+x'], ['-u', '-v'], ['--ignore-missing', '-n'], ['--renormalize'], ['-p']]), *some(r, path(r))], r.choice([b'', b'y\n', b'n\nq\n'])
def commit(r): return ['commit', *r.choice([['--dry-run'], ['--short'], ['--porcelain'], ['--long'], ['--dry-run', '-z'], ['--short', '--branch'], ['--dry-run', '-a', '-v'], ['--porcelain', '-a']]), *some(r, '-a', '--allow-empty', 'a.c'), '-m', 'x'], b''
def rparse(r): return ['log', '--oneline', '-3', r.choice(['v1', 'HEAD', 'main'])] if r.random() < .5 else ['cat-file', '-p', rev(r)], b''
KINDS = dict(column=column, attr=attr, lsf=lsf, namerev=namerev, replace=replace, pull=pull, mailmap=mailmap, hook=hook, each=each, tag=tag, refs=refs, add=addx, commit=commit, log=rparse)
def run(p, a, d, inp):
    q = []
    for cmd, data in a:
        x = subprocess.run([p, *cmd], cwd=d, env=dict(ENV, GIT_AUTHOR_DATE='1700900000 +0000', GIT_COMMITTER_DATE='1700900000 +0000'), input=data, capture_output=True, timeout=60)
        o = b'\n'.join(sorted(x.stdout.split(b'\n'))) if cmd[0] == 'name-rev' and '--all' in cmd else x.stdout
        q.append((x.returncode, o, x.stderr))
    q.append(subprocess.run(['git', 'for-each-ref'], cwd=d, env=ENV, capture_output=True).stdout)
    q.append(subprocess.run(['git', 'ls-files', '-s'], cwd=d, env=ENV, capture_output=True).stdout)
    return q
def one(s):
    r = random.Random(s); kind = os.environ.get('ONLY') or r.choice(list(KINDS)); d = f'{top}/{s}/w'; make(r, d); keep = f'{top}/{s}/k'
    for h, b in (('pre-commit', 'echo hook "$@"; cat; exit 3'), ('h2', 'echo two >&2')):
        open(f'{d}/.git/hooks/{h}', 'w').write('#!/bin/sh\n' + b + '\n'); os.chmod(f'{d}/.git/hooks/{h}', 0o755)
    if kind != 'hook': os.remove(f'{d}/.git/hooks/pre-commit')
    if kind == 'each':
        for v in r.sample(['.', '/nonexistent', d], 2): subprocess.run(['git', 'config', '--add', 'm.repo', v], cwd=d, env=ENV)
    head = subprocess.run(['git', 'rev-parse', 'HEAD'], cwd=d, env=ENV, capture_output=True).stdout.strip()
    cmds = [KINDS[kind](r)]
    if kind == 'replace': cmds += [replace(r), (['replace', '--format=long'], b''), rparse(r), (['log', '--format=%h %p %s'], b''), (['fsck'], b'')]
    if kind == 'tag': cmds += [(['cat-file', '-p', cmds[0][0][-2]], b'')]
    cmds = [(c, i.replace(b'@H@', head)) for c, i in cmds]; subprocess.run(['cp', '-a', d, keep]); out = []
    for p in ('git', ng):
        shutil.rmtree(d); subprocess.run(['cp', '-a', keep, d])
        try: out.append(run(p, cmds, d, None))
        except subprocess.TimeoutExpired: out.append('timeout')
    return None if out[0] == out[1] else (s, kind, d, cmds, out)
bad = [x for x in ThreadPoolExecutor(int(sys.argv[4]) if len(sys.argv) > 4 else 6).map(one, range(seed, seed + count)) if x]
tally = {}
for s, kind, d, cmds, out in bad:
    tally[kind] = tally.get(kind, 0) + 1
    if tally[kind] > int(os.environ.get('SHOW', '2')): continue
    print('##', s, kind, d)
    if 'timeout' in out: print('timeout', cmds); continue
    for i, (x, y) in enumerate(zip(*out)):
        if x != y:
            print('  ', ' '.join(cmds[i][0]) if i < len(cmds) else 'state'); L = int(os.environ.get('CHARS', '220'))
            if isinstance(x, tuple):
                for k, n in enumerate(('rc', 'out', 'err')):
                    if x[k] != y[k]:
                        j = 0
                        if k: 
                            while j < min(len(x[k]), len(y[k])) and x[k][j] == y[k][j]: j += 1
                            j = max(0, j - 30); print('    ', n, j, x[k][j:j + L], '\n     ', y[k][j:j + L])
                        else: print('    ', n, x[k], y[k])
            else: print(x[-L:], '\n', y[-L:])
            break
print(f'{count} runs, {len(bad)} differ', tally)
