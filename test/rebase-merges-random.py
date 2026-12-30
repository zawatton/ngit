#!/usr/bin/env python3
"""The test of rebase-interactive-random.py for `rebase --root' and
`rebase --rebase-merges': random histories with merges, octopus and
criss-cross merges, several roots, cousins, empty and repeated commits,
random todo edits, obstructed stops and random follow-up commands.

  test/rebase-merges-random.py [NGIT] [--mode root|merges] [--seeds 1,2,3]
                               [--seconds 60] [--swap] [--keep RUN FOLDER]
"""

import importlib.util
import os
import shutil
import sys

from rebase_test_normalize import normalize_merge_file_labels

HERE = os.path.dirname(os.path.abspath(__file__))
SPEC = importlib.util.spec_from_file_location('base', os.path.join(HERE, 'rebase-interactive-random.py'))
base = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(base)

MODE = 'merges'

# Extra edits of the label, reset and merge lines, before the plain ones.
MERGE_EDITS = r'''
def merge_edits(lines):
    labels = [l.split(b' ')[1] for l in lines if l.startswith((b'label ', b'l ')) and b' ' in l]
    labels += [b'onto', b'[new root]', b'nowhere', b'other', b'HEAD']
    for _ in range(r.choice([0, 0, 1, 1, 2, 3])):
        if not lines:
            break
        i = r.randrange(len(lines))
        words = lines[i].split(b' ')
        op = r.choice(['merge', 'merge', 'reset', 'label', 'newmerge', 'move'])
        if op == 'merge' and words[0] in (b'merge', b'm') and len(words) > 2:
            kind = r.choice(['c', 'bare', 'own', 'drop', 'extra', 'fewer', 'short', 'conflict'])
            if kind == 'c' and words[1] == b'-C':
                words[1] = b'-c'
            elif kind == 'bare' and words[1] in (b'-C', b'-c'):
                del words[1:3]
            elif kind == 'own' and b'#' in words:
                words = words[:words.index(b'#') + 1] + [b'own', b'words']
            elif kind == 'drop':
                del lines[i]
                continue
            elif kind in ('extra', 'fewer', 'conflict'):
                at = words.index(b'#') if b'#' in words else len(words)
                if kind == 'extra':
                    words.insert(at, r.choice(labels))
                elif kind == 'fewer' and at > 4:
                    del words[at - 1]
                else:
                    words[at - 1] = r.choice(labels)
            elif kind == 'short':
                words[0] = b'm'
            lines[i] = b' '.join(words)
        elif op == 'reset':
            lines.insert(i, r.choice([b'reset ', b'reset ', b't ']) + r.choice(labels))
        elif op == 'label':
            lines.insert(i, r.choice([b'label ', b'l ']) +
                         r.choice(labels + [b'x1', b'x1', b'a/b', b'a..b', b'#', b'', b'x2 y']))
        elif op == 'newmerge':
            lines.insert(i + 1, r.choice([b'merge ', b'merge -C HEAD ', b'merge -c other ']) +
                         r.choice(labels) + r.choice([b'', b' # by hand', b' ' + r.choice(labels)]))
        elif op == 'move':
            line = lines.pop(i)
            lines.insert(r.randrange(len(lines) + 1), line)
    return lines

lines = merge_edits(lines)
'''



def build(directory, r, env, sha):
    def git(*args):
        return base.run([base.GIT] + list(args), directory, env)

    def write(name, text):
        with open(os.path.join(directory, name), 'w') as f:
            f.write(text)

    def commit(tag):
        kind = r.random()
        if kind < .6:
            write(r.choice('bcd') + tag, tag + '\n')
        elif kind < .88:
            try:
                lines = open(os.path.join(directory, 'a')).read().split('\n')
            except OSError:
                lines = ['1', '2', '3', '4', '5', '']
            lines += [''] * (6 - len(lines))
            lines[r.randrange(5)] = tag
            write('a', '\n'.join(lines))
        git('add', '-A')
        subject = 's' + tag
        if subjects and r.random() < .12:
            subject = r.choice(['fixup! ', 'squash! ', 'amend! ']) + r.choice(subjects)
        elif r.random() < .08:
            subject = r.choice(['onto', 'topic: a/b..c ~^ end.', 'Merge branch \'onto\' into x',
                                'x' * 90, '# hash', '-dash', '@', 'a.lock'])
        subjects.append(subject)
        git('commit', '-q', '--allow-empty', '--cleanup=whitespace', '-m', subject,
            *(['-m', 'body ' + tag] if r.random() < .3 else []))

    def clean_up():
        # A conflict is resolved by keeping both sides' markers.
        git('add', '-A')
        git('commit', '-q', '--allow-empty', '--no-edit', '--cleanup=strip')

    subjects, branches = [], ['main']
    git('init', '-q', '-b', 'main', '--object-format=' + sha)
    if r.random() < .06:
        git('commit', '-q', '--allow-empty', '-m', 'void')
    write('a', '1\n2\n3\n4\n5\n')
    git('add', '.')
    git('commit', '-qm', 'base')
    git('branch', 'other')
    branches.append('other')
    merging = MODE == 'merges' or r.random() < .2
    for i in range(r.randint(3, 10 if merging else 7)):
        kind = r.random()
        if kind < .5 or not merging and kind < .9:
            commit('c%d' % i)
        elif kind < .62:
            name = 'br%d' % i
            git('checkout', '-q', '-b', name, r.choice(branches) + r.choice(['', '', '~1']))
            branches.append(name)
            commit('b%d' % i)
        elif kind < .68:
            git('checkout', '-q', r.choice(branches))
        elif kind < .72:
            name = 'root%d' % i
            git('checkout', '-q', '--orphan', name)
            if r.random() < .7:
                git('rm', '-qrf', '.')
            commit('r%d' % i)
            branches.append(name)
        elif kind < .76:
            git('cherry-pick', '--allow-empty', r.choice(branches))
            clean_up()
        else:
            heads = r.sample(branches, min(len(branches), r.choice([1, 1, 1, 2, 3])))
            extra = []
            if r.random() < .2:
                extra = ['-s', r.choice(['ours', 'recursive'])] if len(heads) == 1 else []
            git('merge', '-q', '--allow-unrelated-histories',
                *(['--no-ff'] if r.random() < .7 else []),
                *(['-m', r.choice(['Merge %s' % heads[0], 'join', "Merge branch 'x y'",
                                   'Merge pull request #7 from u/' + heads[0]])]
                  if r.random() < .3 else ['--no-edit']),
                *extra, *heads)
            clean_up()
    if r.random() < .5:
        git('checkout', '-q', 'main')
    git('symbolic-ref', '-q', 'HEAD') or None
    for i in range(r.randint(0, 2)):
        current = git('symbolic-ref', '--short', '-q', 'HEAD')[1].decode().strip() or 'main'
        git('checkout', '-q', 'other')
        if r.random() < .25:
            git('cherry-pick', '--allow-empty', current + '~%d' % r.randint(0, 2))
            clean_up()
        else:
            commit('o%d' % i)
        git('checkout', '-q', current)
    for key, values in (('rebase.abbreviateCommands', ['true']),
                        ('rebase.instructionFormat', ['%an: %s']),
                        ('rebase.missingCommitsCheck', ['warn', 'error']),
                        ('rebase.autosquash', ['true']),
                        ('rebase.updateRefs', ['true']),
                        ('rebase.rescheduleFailedExec', ['true']),
                        ('rebase.rebaseMerges', ['true', 'false', 'rebase-cousins'] if MODE == 'merges' else ['false']),
                        ('core.commentChar', [';'])):
        if r.random() < .07:
            git('config', key, r.choice(values))
    if r.random() < .06:
        write('a', 'dirty\n')


def first_command(r):
    args = ['rebase']
    if r.random() < (.65 if MODE == 'root' else .6):
        args.append('-i')
    for option in ('--autosquash', '--update-refs', '--no-keep-empty', '--autostash',
                   '--reapply-cherry-picks', '-q', '--no-ff', '--reschedule-failed-exec',
                   '--empty=stop', '--signoff'):
        if r.random() < .05:
            args.append(option)
    if r.random() < .08:
        args += ['--exec', r.choice(['true', 'false', 'echo e'])]
    if MODE == 'merges':
        args.append(r.choice(['-r', '--rebase-merges', '--rebase-merges=rebase-cousins',
                              '--rebase-merges=no-rebase-cousins']))
        if r.random() < .04:
            args.append('--no-rebase-merges')
        if r.random() < .05:
            # -s ours is refused by ngit's rebase, with or without merges.
            args += r.choice([['-X', 'theirs'], ['-X', 'ours'], ['-s', 'recursive']])
    onto = r.random() < .25
    if onto:
        args += ['--onto', 'other']
    if MODE == 'root' or r.random() < .2:
        args.append('--root')
        if r.random() < .15:
            args.append('main')
    else:
        args.append(r.choice(['HEAD~1', 'HEAD~2', 'HEAD~3', 'other', 'other', 'main']))
    return args


def snapshot(directory, env, _snapshot=base.snapshot):
    # A note on a busy branch names the repository's own path.
    return {k: normalize_merge_file_labels(v.replace(directory.encode(), b'D'))
            for k, v in _snapshot(directory, env).items()}


base.build = build
base.snapshot = snapshot
base.first_command = first_command

if __name__ == '__main__':
    if '--mode' in sys.argv:
        at = sys.argv.index('--mode')
        MODE = sys.argv[at + 1]
        del sys.argv[at:at + 2]
    if MODE == 'merges':
        base.EDITOR = base.EDITOR.replace('for _ in range(r.randint(0, 4)):', MERGE_EDITS +
                                          '\nfor _ in range(r.choice([0, 0, 0, 1, 2, 3])):')
    sys.exit(base.main())
