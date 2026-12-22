#!/bin/sh
# Compare linked worktree operations under repository environment overrides.
set -eu
ulimit -v 8388608
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
sh "$root/tools/build-elc.sh"
python3 - "${NGIT:-$root/bin/ngit}" <<'PY'
import itertools
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

ngit = sys.argv[1]
env = {key: value for key, value in os.environ.items() if not key.startswith('GIT_')}
env.update(LC_ALL='C', GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1',
           GIT_AUTHOR_NAME='Test', GIT_AUTHOR_EMAIL='test@example.com',
           GIT_COMMITTER_NAME='Test', GIT_COMMITTER_EMAIL='test@example.com',
           GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')


def git(cwd, *args):
    subprocess.run(['git', *map(str, args)], cwd=cwd, env=env, check=True,
                   stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=30)


def snapshot(top):
    files = {}
    for name in ('main', 'linked', 'added', 'moved', 'cloned', 'external'):
        tree = top / name
        files[name] = tree.is_dir()
        if name == 'cloned' and (tree / 'HEAD').is_file():
            files['cloned/config'] = (tree / 'config').read_bytes().replace(
                os.fsencode(top), b'<root>')
        elif tree.is_dir():
            for parent, dirs, names in os.walk(tree):
                if '.git' in dirs:
                    dirs.remove('.git')
                for entry in sorted(dirs + names):
                    path = Path(parent) / entry
                    if entry != '.git':
                        files[str(path.relative_to(top))] = (
                            path.read_bytes() if path.is_file() else None)
    admin = top / 'main/.git/worktrees'
    for path in admin.glob('*/gitdir'):
        files[str(path.relative_to(top))] = path.read_bytes().replace(
            os.fsencode(top), b'<root>')
    for path in admin.glob('*/locked'):
        files[str(path.relative_to(top))] = path.read_bytes().strip()
    indexes = [top / 'main/.git/index', top / 'alternate-index', *admin.glob('*/index')]
    for index in indexes:
        if index.is_file():
            p = subprocess.run(
                ['git', '--git-dir=' + str(top / 'main/.git'), 'ls-files', '--stage'],
                cwd=top, env=dict(env, GIT_INDEX_FILE=str(index)), capture_output=True,
                check=True, timeout=30)
            files[str(index.relative_to(top))] = p.stdout
    return files


def run(program, opts, args, cwd, case_env, top):
    p = subprocess.run([program, *opts, *map(str, args)], cwd=cwd, env=case_env,
                       capture_output=True, timeout=30)
    root = os.fsencode(top)
    return p.returncode, p.stdout.replace(root, b'<root>'), p.stderr.replace(root, b'<root>')


def compare(case):
    operation, context, location = case
    observed = []
    with tempfile.TemporaryDirectory(prefix='worktree-env-') as tmp:
        for program, side in [('git', 'reference'), (ngit, 'actual')]:
            top = Path(tmp) / side
            main, linked = top / 'main', top / 'linked'
            (main / 'sub').mkdir(parents=True)
            git(main, 'init', '-q', '-b', 'main')
            (main / 'file').write_text('committed\n')
            (main / 'sub/file').write_text('committed subdirectory\n')
            git(main, 'add', '.')
            git(main, 'commit', '-qm', 'base')
            git(main, 'worktree', 'add', '-qb', 'linked', linked)
            (main / 'file').write_text('staged main\n')
            git(main, 'add', 'file')
            (main / 'file').write_text('dirty main\n')
            (linked / 'file').write_text('dirty linked\n')
            if operation == 'prune':
                stale = top / 'stale'
                git(main, 'worktree', 'add', '-q', '--detach', stale)
                shutil.rmtree(stale)
            cwd = {'main': main, 'subdir': main / 'sub', 'linked': linked}[location]
            worktree = linked if location == 'linked' else main
            case_env = env.copy()
            opts = []
            if context == '--work-tree':
                opts = ['--work-tree=' + str(worktree)]
            if context in ('GIT_WORK_TREE', 'GIT_DIR+GIT_WORK_TREE'):
                case_env['GIT_WORK_TREE'] = str(worktree)
            if context in ('GIT_DIR', 'GIT_DIR+GIT_WORK_TREE'):
                case_env['GIT_DIR'] = str(worktree / '.git')
            if context == '-c autocrlf':
                opts = ['-c', 'core.autocrlf=true']
            if context == 'GIT_CONFIG_COUNT':
                case_env.update(GIT_CONFIG_COUNT='1', GIT_CONFIG_KEY_0='core.autocrlf',
                                GIT_CONFIG_VALUE_0='true')
            if context == 'main index':
                case_env['GIT_INDEX_FILE'] = str(main / '.git/index')
            if context == 'relative index':
                case_env['GIT_INDEX_FILE'] = '.git/index'
            if context == 'GIT_OBJECT_DIRECTORY':
                objects = top / 'objects'
                shutil.copytree(main / '.git/objects', objects)
                case_env['GIT_OBJECT_DIRECTORY'] = str(objects)
            if context == 'alternate index':
                index = top / 'alternate-index'
                shutil.copyfile(main / '.git/index', index)
                case_env['GIT_INDEX_FILE'] = str(index)
            source = os.path.relpath(linked, cwd)
            added = os.path.relpath(top / 'added', cwd)
            moved = os.path.relpath(top / 'moved', cwd)
            args = {
                'add': ['add', added],
                'add -f': ['add', '-f', added, 'main'],
                'add --detach': ['add', '--detach', added],
                'add --no-checkout': ['add', '--no-checkout', added],
                'add --checkout': ['add', '--no-checkout', '--checkout', added],
                'remove': ['remove', source],
                'remove --force': ['remove', '--force', source],
                'move': ['move', source, moved],
                'list': ['list', '--porcelain'],
                'lock': ['lock', '--reason', 'keep this tree', source],
                'prune': ['prune'],
            }[operation]
            observed.append((run(program, opts, ['worktree', *args], cwd, case_env, top),
                             snapshot(top)))
    if observed[0] != observed[1]:
        print('\n'.join(map(str, ('FAIL', case, *observed))), file=sys.stderr)
        return False
    return True


def compare_extra(case):
    kind, option, context = case
    observed = []
    with tempfile.TemporaryDirectory(prefix='worktree-env-') as tmp:
        for program, side in [('git', 'reference'), (ngit, 'actual')]:
            top = Path(tmp) / side
            main = top / 'main'
            main.mkdir(parents=True)
            git(main, 'init', '-qb', 'main')
            (main / 'file').write_bytes(b'committed\n')
            git(main, 'add', '.')
            git(main, 'commit', '-qm', 'base')
            case_env = env.copy()
            if kind == 'clone':
                if context != 'unset':
                    case_env['GIT_WORK_TREE'] = 'external'
                if context == 'existing':
                    (top / 'external').mkdir()
                    (top / 'external/precious').write_bytes(b'keep\n')
                args = ['clone', '-q', '--template=', *([option] if option else []),
                        main, top / 'cloned']
                commands = [run(program, [], args, top, case_env, top)]
            else:
                sub = main / 'submodule'
                sub.mkdir()
                git(sub, 'init', '-qb', 'main')
                (sub / 'tracked').write_bytes(b'committed\n')
                git(sub, 'add', '.')
                git(sub, 'commit', '-qm', 'submodule')
                git(main, 'add', 'submodule')
                git(main, 'commit', '-qm', 'gitlink')
                (sub / 'tracked').chmod(0o755)
                (sub / 'untracked').write_bytes(b'keep\n')
                commands = [run(program, ['-c', option], args, main, case_env, top)
                            for args in (['status', '--porcelain=v2'], ['diff', '--submodule=short'])]
            observed.append((commands, snapshot(top)))
    if observed[0] != observed[1]:
        print('\n'.join(map(str, ('FAIL', case, *observed))), file=sys.stderr)
        return False
    return True


cases = list(itertools.product(
    ('add', 'add -f', 'add --detach', 'add --no-checkout', 'add --checkout',
     'remove', 'remove --force', 'move', 'list', 'lock', 'prune'),
    ('none', '--work-tree', 'GIT_WORK_TREE', 'GIT_DIR', 'GIT_DIR+GIT_WORK_TREE',
     'alternate index', 'main index', 'relative index', 'GIT_OBJECT_DIRECTORY',
     '-c autocrlf', 'GIT_CONFIG_COUNT'),
    ('main', 'subdir', 'linked')))
extra = list(itertools.product(('clone',), ('', '--no-checkout'),
                               ('unset', 'missing', 'existing')))
extra += [('submodule', opt, '') for opt in
          ('core.fileMode=false', 'status.showUntrackedFiles=no')]
with ThreadPoolExecutor(max_workers=6) as pool:
    passed = sum(pool.map(compare, cases)) + sum(pool.map(compare_extra, extra))
total = len(cases) + len(extra)
print(f'{passed}/{total} passed, {total - passed} failed')
sys.exit(passed != total)
PY
