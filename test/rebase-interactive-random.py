#!/usr/bin/env python3
"""Random histories and todo lists for `rebase -i', followed by random
--continue/--skip/--abort/--quit/--edit-todo steps; git and ngit must agree on
output, exit codes, refs, reflogs, index, work tree and state files.  With
--swap the two programs also take turns at stops.

  test/rebase-interactive-random.py [NGIT] [--seeds 1,2,3] [--seconds 60]
  test/rebase-interactive-random.py [NGIT] --seeds 3 --keep RUN FOLDER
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
GIT = shutil.which('git')

# The scripted sequence editor: apply the operations in $TODO_OPS to the list.
EDITOR = r'''
import os, random, sys
path = sys.argv[1]
text = open(path, 'rb').read()
open(path + '.seen', 'ab').write(text)
open(os.path.join(os.environ['HOME'], 'todo.seen'), 'ab').write(text)
r = random.Random(os.environ.get('TODO_OPS', '0'))
if r.random() < .03:
    sys.exit(1)
lines = [l for l in text.split(b'\n') if l and not l.startswith((b'#', b';'))]
for _ in range(r.randint(0, 4)):
    n = len(lines)
    if not n:
        break
    i = r.randrange(n)
    op = r.choice(['cmd'] * 6 + ['swap', 'delete', 'exec', 'break', 'dup', 'bad', 'empty'])
    words = lines[i].split(b' ', 1)
    if op == 'cmd' and words[0] in (b'pick', b'p') and len(words) > 1:
        lines[i] = r.choice([b'reword', b'edit', b'squash', b'fixup', b'drop',
                             b'fixup -C', b'fixup -c', b'f', b's']) + b' ' + words[1]
    elif op == 'swap':
        j = r.randrange(n)
        lines[i], lines[j] = lines[j], lines[i]
    elif op == 'delete':
        del lines[i]
    elif op == 'exec':
        lines.insert(i, r.choice([b'exec true', b'exec false', b'x echo out',
                                  b'exec echo z >>a', b'exec git commit --allow-empty -qm by-exec',
                                  b'exec echo U >bm1', b'exec echo U >cm2']))
    elif op == 'break':
        lines.insert(i + 1, r.choice([b'break', b'b', b'noop']))
    elif op == 'dup':
        lines.insert(i, lines[i])
    elif op == 'bad' and r.random() < .5:
        lines[i] = r.choice([b'pik abc', b'pick zzzz', b'exec', b'break now', b'squash'])
    elif op == 'empty' and r.random() < .3:
        lines = []
open(path, 'wb').write(b''.join(l + b'\n' for l in lines))
open(os.path.join(os.environ['HOME'], 'todo.out'), 'wb').write(b''.join(l + b'\n' for l in lines))
'''

MESSAGE_EDITOR = r'''
import os, sys
path = sys.argv[1]
text = open(path, 'rb').read()
open(os.path.join(os.path.dirname(path), 'seen-messages'), 'ab').write(text)
mode = os.environ.get('MESSAGE_MODE', 'add')
if mode == 'fail':
    sys.exit(1)
open(path, 'wb').write(b'' if mode == 'empty' else b'edited\n' + text)
'''


def environment(home):
    env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
    env.update(HOME=home, LC_ALL='C', TERM='dumb', GIT_CONFIG_NOSYSTEM='1',
               GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x',
               GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x',
               GIT_AUTHOR_DATE='1000000000 +0000', GIT_COMMITTER_DATE='1000000000 +0000',
               GIT_SEQUENCE_EDITOR='python3 %s/todo.py' % home,
               GIT_EDITOR='python3 %s/message.py' % home)
    return env


def run(command, directory, env):
    p = subprocess.run(command, cwd=directory, env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=90)
    return p.returncode, p.stdout, p.stderr


def build(directory, r, env, sha):
    def git(*args):
        run([GIT] + list(args), directory, env)

    def write(name, text):
        with open(os.path.join(directory, name), 'w') as f:
            f.write(text)

    git('init', '-q', '-b', 'main', '--object-format=' + sha)
    write('a', '1\n2\n3\n4\n5\n')
    git('add', '.')
    git('commit', '-qm', 'base')
    subjects = []

    def commit(tag):
        kind = r.random()
        if kind < .55:
            write(r.choice('bcd') + tag, tag + '\n')
        elif kind < .85:
            lines = open(os.path.join(directory, 'a')).read().split('\n')
            lines[r.randrange(5)] = tag
            write('a', '\n'.join(lines))
        git('add', '-A')
        subject = 's' + tag
        if subjects and r.random() < .2:
            subject = r.choice(['fixup! ', 'squash! ', 'amend! ']) + r.choice(subjects)
        subjects.append(subject)
        git('commit', '-q', '--allow-empty', '-m', subject,
            *(['-m', 'body ' + tag] if r.random() < .3 else []))

    for i in range(r.randint(2, 6)):
        commit('m%d' % i)
        if r.random() < .15:
            git('branch', 'mark%d' % i)
    git('branch', 'other', 'HEAD~%d' % r.randint(0, 2))
    git('checkout', '-q', 'other')
    for i in range(r.randint(0, 2)):
        commit('o%d' % i)
    git('checkout', '-q', 'main')
    for key, values in (('rebase.abbreviateCommands', ['true']),
                        ('rebase.instructionFormat', ['%an: %s', '%s']),
                        ('rebase.missingCommitsCheck', ['warn', 'error']),
                        ('rebase.autosquash', ['true']),
                        ('rebase.updateRefs', ['true']),
                        ('rebase.rescheduleFailedExec', ['true']),
                        ('core.commentChar', [';'])):
        if r.random() < .12:
            git('config', key, r.choice(values))
    if r.random() < .1:
        write('a', 'dirty\n')


def first_command(r):
    args = ['rebase', '-i']
    for option in ('--autosquash', '--update-refs', '--keep-empty', '--no-keep-empty',
                   '--autostash', '--reapply-cherry-picks', '-q', '--no-ff',
                   '--reschedule-failed-exec', '--keep-base', '--empty=stop', '--signoff'):
        if r.random() < .07:
            args.append(option)
    if r.random() < .1:
        args += ['--exec', r.choice(['true', 'false', 'echo e'])]
    target = r.choice(['HEAD~1', 'HEAD~2', 'HEAD~3', 'other', 'other'])
    if r.random() < .12 and '--keep-base' not in args:
        args += ['--onto', 'other']
    return args + [target]


def follow(r):
    k = r.random()
    if k < .5:
        return ['rebase', '--continue']
    if k < .62:
        return ['rebase', '--skip']
    if k < .70:
        return ['rebase', '--edit-todo']
    if k < .75:
        return ['rebase', '--abort']
    if k < .78:
        return ['rebase', '--quit']
    if k < .83:
        return ['rebase', '--show-current-patch']
    if k < .90:
        return ['commit', '--amend', '-qm', 'amended']
    if k < .95:
        return ['status']
    return ['commit', '-qm', 'new', '--allow-empty']


def obstruct(r, directories, env, made, step):
    """Leave files at a stop, the same ones on both sides."""
    first = directories[0]
    names = run([GIT, 'log', '--all', '--format=', '--name-only'], first, env)[1]
    tracked = run([GIT, 'ls-files'], first, env)[1].decode().split()
    kind = r.choice(['untracked', 'untracked', 'untracked', 'edit', 'stage',
                     'delete', 'remove'])
    if kind == 'untracked':
        later = sorted(set(names.decode().split()) - set(tracked))
        if not later:
            return
        picked = [r.choice(later)]
        made.update(picked)
    elif kind == 'remove':
        picked = sorted(made)
        made.clear()
    elif tracked:
        picked = [r.choice(tracked)]
    else:
        return
    for directory in directories:
        for name in picked:
            path = os.path.join(directory, name)
            if kind in ('remove', 'delete'):
                if os.path.isfile(path):
                    os.remove(path)
                continue
            with open(path, 'w') as f:
                f.write('%s %d\n' % (kind, step))
            os.utime(path, (2000000100 + step, 2000000100 + step))
            if kind == 'stage':
                run([GIT, 'add', '--', name], directory, env)


def snapshot(directory, env):
    out = {}
    for name, args in (('refs', ['for-each-ref']), ('head', ['symbolic-ref', '-q', 'HEAD']),
                       ('log', ['log', '--all', '--format=%H %an %ad %cn %B']),
                       ('reflog', ['log', '-g', '--all', '--format=%H %gD %gs']),
                       ('headlog', ['log', '-g', '--format=%H %gs']),
                       ('index', ['ls-files', '-s'])):
        out[name] = run([GIT] + args, directory, env)[1]
    gitdir = os.path.join(directory, '.git')
    for base, dirs, files in os.walk(directory):
        dirs.sort()
        if base == gitdir:
            dirs[:] = [d for d in dirs if d == 'rebase-merge']
            files = [f for f in files if f not in ('index', 'config', 'description', 'packed-refs')]
        for f in sorted(files):
            path = os.path.join(base, f)
            with open(path, 'rb') as handle:
                out[os.path.relpath(path, directory)] = handle.read()
    return out


def one(ngit, top, sha, seed, n, swap, keep=None):
    r = random.Random('%d/%d' % (seed, n))
    home = tempfile.mkdtemp(dir=top) if not keep else os.path.abspath(keep)
    os.makedirs(home, exist_ok=True)
    with open(home + '/todo.py', 'w') as f:
        f.write(EDITOR)
    with open(home + '/message.py', 'w') as f:
        f.write(MESSAGE_EDITOR)
    env = environment(home)
    g, m = home + '/g', home + '/n'
    os.mkdir(g)
    build(g, r, env, sha)
    shutil.copytree(g, m, symlinks=True)
    swapping = swap and r.random() < .5
    command, history = first_command(r), []
    blocker, made = random.Random('obstruct/%d/%d' % (seed, n)), set()
    for step in range(10):
        env['TODO_OPS'] = str(r.random())
        env['MESSAGE_MODE'] = r.choice(['add'] * 18 + ['fail', 'empty'])
        first, second = GIT, ngit
        if swapping and step:
            # Each program takes over the other's state.
            first, second = r.choice([(GIT, ngit), (ngit, GIT)])
        history.append(' '.join(command) + (' [swapped]' if first != GIT else ''))
        a = run([first] + command, g, env)
        b = run([second] + command, m, env)
        x, y = snapshot(g, env), snapshot(m, env)
        names = sorted(k for k in set(x) | set(y) if x.get(k) != y.get(k))
        same_text = lambda t: t.replace(g.encode(), b'D').replace(m.encode(), b'D')
        if a[0] != b[0]:
            names.append('status')
        for i, label in ((1, 'stdout'), (2, 'stderr')):
            if same_text(a[i]) != same_text(b[i]):
                names.append(label)
        if names:
            detail = ''
            k = names[-1]
            pair = ((a[1], b[1]) if k == 'stdout' else (a[2], b[2]) if k == 'stderr'
                    else (x.get(names[0]), y.get(names[0])))
            u, v = pair[0] or b'', pair[1] or b''
            at = next((i for i, (c, d) in enumerate(zip(u, v)) if c != d), min(len(u), len(v)))
            detail = '  git  %r\n  ngit %r' % (u[max(at - 80, 0):at + 160], v[max(at - 80, 0):at + 160])
            return 'seed %d run %d %s step %d: %s: %s\n%s' % (
                seed, n, sha, step, '; '.join(history), ' '.join(names[:8]), detail)
        if not os.path.isdir(g + '/.git/rebase-merge'):
            break
        if r.random() < .5:
            # Resolve or make a change, identically on both sides.
            text = 'resolved %d\n' % step
            add = r.random() < .9
            for d in (g, m):
                with open(d + '/a', 'w') as f:
                    f.write(text)
                # Keep git from trusting the stat data of the previous round.
                os.utime(d + '/a', (2000000000 + step, 2000000000 + step))
                if add:
                    run([GIT, 'add', '-A', '--', '.'], d, env)
        if blocker.random() < .35:
            obstruct(blocker, (g, m), env, made, step)
        command = follow(r)
    if not keep:
        shutil.rmtree(home)
    return None


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('ngit', nargs='?', default=os.path.join(ROOT, 'bin', 'ngit'))
    parser.add_argument('--seeds', default='1')
    parser.add_argument('--seconds', type=int, default=60)
    parser.add_argument('--swap', action='store_true')
    parser.add_argument('--keep', nargs=2)
    o = parser.parse_args()
    ngit = os.path.abspath(o.ngit)
    seeds = [int(s) for s in o.seeds.split(',')]
    top = tempfile.mkdtemp()
    if o.keep:
        n = int(o.keep[0])
        print(one(ngit, top, 'sha256' if n % 4 == 3 else 'sha1', seeds[0], n, o.swap, o.keep[1]))
        return 0
    end = time.time() + o.seconds
    count = 0
    failures = []
    workers = len(os.sched_getaffinity(0))
    with concurrent.futures.ThreadPoolExecutor(workers) as pool:
        def work(k):
            done, bad, n = 0, [], k
            while time.time() < end:
                try:
                    result = one(ngit, top, 'sha256' if n % 4 == 3 else 'sha1',
                                 seeds[n % len(seeds)], n, o.swap)
                except subprocess.TimeoutExpired as e:
                    result = 'run %d: timeout %s' % (n, e.cmd)
                done += 1
                if result:
                    bad.append(result)
                n += workers
            return done, bad
        for done, bad in pool.map(work, range(workers)):
            count += done
            failures += bad
    for f in failures:
        print(f)
    print('%d cases, %d differences' % (count, len(failures)))
    return 1 if failures else 0


if __name__ == '__main__':
    sys.exit(main())
