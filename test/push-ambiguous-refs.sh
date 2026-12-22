#!/bin/sh
# Compare ambiguous branch and tag names, including refs after failed pushes.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${NGIT:-$root/bin/ngit} exec python3 - <<'PY'
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

ngit = os.environ['NGIT']
with tempfile.TemporaryDirectory(prefix='ambiguous-refs-') as temp:
    temp = Path(temp)
    env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
    env.update(HOME=str(temp), GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8')
    for who in ('AUTHOR', 'COMMITTER'):
        env.update({f'GIT_{who}_NAME': 'A', f'GIT_{who}_EMAIL': 'a@e',
                    f'GIT_{who}_DATE': '1700000000 +0000'})

    def git(repo, *args):
        return subprocess.run(['git', *args], cwd=repo, env=env,
                              capture_output=True, check=True).stdout

    fixture = temp / 'fixture'
    fixture.mkdir()
    git(fixture, 'init', '-q', '-b', 'main', 'local')
    git(fixture, 'init', '-q', '--bare', '-b', 'main', 'remote.git')
    local = fixture / 'local'
    for i in range(5):
        (local / 'file').write_text(f'{i}\n')
        git(local, 'add', 'file')
        git(local, 'commit', '-qm', f'commit {i}')
    for name in ('both', '日本'):
        git(local, 'branch', name, 'main~1')
        git(local, 'tag', '-am', name, name, 'main~2')
    git(local, 'update-ref', 'refs/heads/heads/weak', 'main~1')
    git(local, 'update-ref', 'refs/heads/weak', 'main~2')
    git(local, 'update-ref', 'refs/tags/heads/weak', 'main~3')
    git(local, 'update-ref', 'refs/heads/short', 'main~1')
    git(local, 'update-ref', 'refs/remotes/short/HEAD', 'main~2')
    git(local, 'update-ref', 'refs/remotes/only/HEAD', 'main~2')
    git(local, 'remote', 'add', 'origin', '../remote.git')
    git(local, 'push', '-q', 'origin', 'main:main', 'main~4:refs/heads/stale',
        'main~3:refs/heads/both', 'main~1:refs/tags/both', 'main~3:refs/heads/日本',
        'main~1:refs/tags/日本', 'refs/heads/weak', 'refs/heads/heads/weak',
        'refs/tags/heads/weak', 'main~3:refs/heads/short', 'refs/remotes/short/HEAD',
        'refs/remotes/only/HEAD')
    hook = local / '.git/hooks/pre-push'
    hook.write_text('#!/bin/sh\ncat >.git/pre-push-input\n')
    hook.chmod(0o755)

    cases = []
    for name in ('both', '日本'):
        for options in ([], ['-f'], ['--prune'], ['--porcelain'], ['-n', '--porcelain']):
            cases.extend([
                ['push', *options, 'origin', name],
                ['push', *options, 'origin', '+main~1:' + name],
                ['push', *options, 'origin', 'main:refs/heads/new', ':' + name],
                ['push', *options, '-d', 'origin', name],
            ])
        for options in ([], ['--tags'], ['--no-tags'], ['--porcelain'], ['--dry-run'],
                        ['--prune'], ['--atomic']):
            cases.extend([
                ['fetch', *options, 'origin', name],
                ['fetch', *options, 'origin', name + ':refs/picked/name'],
            ])
        cases.extend([
            ['push', '--porcelain', 'origin', f'refs/heads/{name}:refs/heads/{name}'],
            ['push', '-f', 'origin', f'refs/tags/{name}:refs/tags/{name}'],
            ['push', '-d', 'origin', f'refs/tags/{name}'],
            ['push', '--prune', '-f', 'origin', 'refs/heads/*', name],
            ['push', '--atomic', 'origin', name, 'main:refs/heads/new'],
            ['push', 'origin', name, 'main:absent', 'missing'],
        ])
    cases.extend([
        ['push', 'origin', 'heads/weak'],
        ['push', 'origin', '+main:heads/weak'],
        ['push', '-d', 'origin', 'heads/weak'],
        ['fetch', 'origin', 'heads/weak'],
        ['push', '--porcelain', 'origin', 'short'],
        ['push', '--porcelain', 'origin', '+main:short'],
        ['push', '-d', 'origin', 'short'],
        ['push', '--porcelain', 'origin', 'only'],
        ['push', '-d', 'origin', 'only'],
        ['fetch', 'origin', 'short'],
        ['fetch', '--porcelain', 'origin', 'only'],
        ['push', 'origin', 'main:both', ':missing-delete',
         'main:refs/heads/new', 'main~1:refs/heads/new'],
        ['push', 'origin', 'main~1:unqualified', 'main:both', ':missing-delete'],
    ])

    def snapshot(home):
        state = {}
        for repo, gitdir in (('local', 'local/.git'), ('remote.git', 'remote.git')):
            state[repo] = git(home / repo, 'for-each-ref', '--format=%(refname) %(objectname) %(symref)')
            state[repo + ' connectivity'] = git(home / repo, 'fsck', '--connectivity-only', '--no-dangling')
            directory = home / gitdir
            for path in [directory / name for name in ('HEAD', 'FETCH_HEAD', 'config', 'pre-push-input')]:
                if path.is_file():
                    state[str(path.relative_to(home))] = path.read_bytes()
            for path in (directory / 'logs').rglob('*'):
                if path.is_file():
                    state[str(path.relative_to(home))] = path.read_bytes()
        return state

    def compare(job):
        index, args = job
        result = []
        for side, tool in enumerate(('git', ngit)):
            home = temp / f'{index}-{side}'
            shutil.copytree(fixture, home)
            run = subprocess.run([tool, *args], cwd=home / 'local', env=env,
                                 stdin=subprocess.DEVNULL, capture_output=True, timeout=120)
            result.append((run.returncode, run.stdout, run.stderr, snapshot(home)))
            shutil.rmtree(home)
        return result

    failed = 0
    with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as pool:
        for args, (want, have) in zip(cases, pool.map(compare, enumerate(cases))):
            if want == have:
                continue
            failed += 1
            print('FAIL', ' '.join(args))
            for name, expected, actual in zip(('status', 'stdout', 'stderr'), want, have):
                if expected != actual:
                    print(f'  {name}\n    git  {expected!r}\n    ngit {actual!r}')
            for item in sorted(want[3].keys() | have[3].keys()):
                if want[3].get(item) != have[3].get(item):
                    print(f'  {item}\n    git  {want[3].get(item)!r}\n    ngit {have[3].get(item)!r}')
    print(f'push-ambiguous-refs: {len(cases) - failed} passed, {failed} failed')
    sys.exit(failed != 0)
PY
