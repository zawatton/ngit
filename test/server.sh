#!/bin/sh
# Compare the shell, native image, and resident paths in private fixtures.
set -eu
ulimit -v 8388608
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
exec python3 - "$root" <<'PY'
import array
import concurrent.futures
import ctypes
import os
from pathlib import Path
import re
import resource
import select
import shlex
import shutil
import signal
import socket as sockets
import stat
import struct
import subprocess
import sys
import tempfile
import time

root = Path(sys.argv[1])
assert os.access(root / 'bin/ngit-client', os.X_OK), 'run tools/build-elc.sh first'
# Reap our detached daemons even when the container's init does not reap them.
assert ctypes.CDLL(None, use_errno=True).prctl(36, 1, 0, 0, 0) == 0
env = {k: v for k, v in os.environ.items()
       if not k.startswith(('GIT_', 'NGIT_TEST_')) and k not in
       ('NGIT_NO_IMAGE', 'NGIT_NO_ELC', 'NGIT_PROFILE', 'NGIT_CLIENT', 'NGIT_SERVER')}
runtime = Path(shutil.which(env.get('NGIT_NELISP') or 'nelisp')).resolve()
env['NGIT_NELISP_ROOT'] = str(Path(env.get('NGIT_NELISP_ROOT') or root.parent / 'nelisp').resolve())
pids = set()
clients = set()
stopped_workers = set()


def run(argv, cwd, environment, data=None, **options):
    if data is None:
        options['stdin'] = subprocess.DEVNULL
    else:
        options['input'] = data
    return subprocess.run(argv, cwd=cwd, env=environment, capture_output=True,
                          timeout=8, **options)


def command(*args, mode='resident', data=None, extra=None, cwd=None, launcher=None, **options):
    e = env.copy()
    if mode == 'shell':
        e.update(NGIT_CLIENT='0', NGIT_SERVER='0')
    elif mode != 'resident':
        e['NGIT_SERVER'] = mode
    e.update(extra or {})
    return run([launcher or ngit, *args], cwd or repo, e, data, **options)


def same(expected, actual, label):
    for key in ('returncode', 'stdout', 'stderr'):
        first, second = getattr(expected, key), getattr(actual, key)
        assert first == second, (label, key, first, second)


def until(check, seconds=4):
    end = time.monotonic() + seconds
    while time.monotonic() < end:
        value = check()
        if value:
            return value
        time.sleep(.01)
    raise AssertionError('timed out')


def children(pid):
    try:
        return [int(p) for p in Path(f'/proc/{pid}/task/{pid}/children').read_text().split()]
    except FileNotFoundError:
        return []


def server_pid():
    result = command('server', 'status')
    if result.returncode == 1:
        return None
    match = re.fullmatch(rb'ngit server running \(pid ([0-9]+)\)\n', result.stdout)
    assert result.returncode == 0 and match, result
    pid = int(match[1])
    pids.add(pid)
    return pid


def start(**extra):
    result = command('server', 'start', extra=extra)
    assert result.returncode == 0, result
    return until(server_pid)


def reaped(pid):
    try:
        return os.waitpid(pid, os.WNOHANG)[0] == pid
    except ChildProcessError:
        return not Path(f'/proc/{pid}').exists()


def stop(pid):
    result = command('server', 'stop')
    assert result.returncode == 0, result
    until(lambda: reaped(pid))
    pids.discard(pid)


def blocked(**options):
    client = subprocess.Popen([ngit, 'cat-file', '--batch-check'], cwd=repo, env=env,
                              stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, bufsize=0, **options)
    clients.add(client)
    client.stdin.write(b'HEAD:tracked\n')
    assert select.select([client.stdout], [], [], 4)[0], 'request did not start'
    assert re.fullmatch(rb'[0-9a-f]{40} blob [0-9]+\n', client.stdout.readline())
    return client


def worker(pid):
    return next(iter(children(pid)), None)


def tree_files(path):
    return {str(p.relative_to(path)): (stat.S_IMODE(p.stat().st_mode), p.read_bytes())
            for p in path.rglob('*') if p.is_file()}


with tempfile.TemporaryDirectory(prefix='ngit-server-') as tmp:
    base = Path(tmp)
    env.update(HOME=tmp, LC_ALL='C', GIT_CONFIG_NOSYSTEM='1', GIT_CONFIG_GLOBAL='/dev/null',
               GIT_AUTHOR_NAME='Test', GIT_AUTHOR_EMAIL='test@example.org',
               GIT_COMMITTER_NAME='Test', GIT_COMMITTER_EMAIL='test@example.org',
               GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000',
               NGIT_SERVER_IDLE='15')
    checkout = base / 'checkout'
    for dirname in ('bin', 'tools', 'lisp'):
        shutil.copytree(root / dirname, checkout / dirname)
    ngit = str(checkout / 'bin/ngit')
    pinned_runtime = base / 'nelisp'
    shutil.copy2(runtime, pinned_runtime)
    for suffix in ('.cold', '.cold.digest', '.native-startup.el'):
        sidecar = Path(str(runtime) + suffix)
        if sidecar.is_file():
            shutil.copy2(sidecar, str(pinned_runtime) + suffix)
    env['NGIT_NELISP'] = str(pinned_runtime)
    repo = base / 'repo'
    repo.mkdir()

    def git(*args):
        result = run(['git', *args], repo, env)
        assert result.returncode == 0, result
        return result

    try:
        git('init', '-q', '-b', 'main', '--template=')
        (repo / 'tracked').write_text('original\n')
        for i in range(20):
            (repo / 'tracked').write_text(f'line {i}\n')
            git('add', 'tracked')
            git('commit', '-qm', f'change {i}')
        git('branch', 'side', 'HEAD~4')
        (repo / 'tracked').write_text('dirty\n')
        (repo / 'untracked').write_text('untracked\n')
        cases = [shlex.split(line) for line in '''
rev-parse HEAD
rev-parse --show-toplevel
rev-parse --show-prefix
rev-parse --show-cdup
rev-parse --git-dir
rev-parse --git-common-dir
rev-parse --is-inside-work-tree
rev-parse --is-bare-repository
rev-parse --show-object-format
rev-parse --verify HEAD
rev-parse --short HEAD
rev-parse --abbrev-ref HEAD
rev-parse --symbolic-full-name HEAD
rev-parse 'HEAD^{tree}'
rev-parse --verify nonexistent
status -s
status --porcelain=v1
status --porcelain=v2
status --branch
status --short --branch
status --ignored -s
status --untracked-files=no
status --short -- tracked
branch
branch --list
branch -a
branch --show-current
branch -v
branch --no-color
branch --contains HEAD
branch --merged
branch --no-merged
branch --format=%(refname:short)
log --oneline -20
log -1 --format=%H
log -3 --format=%s
log --decorate=short -5
log --reverse --oneline -3
log --name-only -1
diff --stat
diff --name-only
diff --check
diff --quiet
diff HEAD --
diff --numstat
diff --raw
diff --cached
ls-files
ls-files -z
ls-files --stage
ls-files --others --exclude-standard
cat-file -t HEAD
cat-file -s HEAD
cat-file -e HEAD
cat-file -p HEAD
cat-file -t 'HEAD^{tree}'
show --format=%s HEAD
show --stat HEAD
show --format= HEAD:tracked
show --format=%H --no-patch HEAD
'''.strip().splitlines()]
        head = git('rev-parse', 'HEAD')
        same(head, command('rev-parse', 'HEAD', mode='shell'), 'bootstrap')
        image = checkout / 'target/startup-image/ngit.cold'
        manifest = image.with_suffix('.cold.manifest')
        assert manifest.read_bytes().startswith(b'NGITM01\0')
        pid = start()
        assert pid == start(), 'starting twice replaced the daemon'

        before = tree_files(repo)
        for args in cases:
            old = command(*args, mode='shell')
            same(old, command(*args, mode='0'), (args, 'native'))
            same(old, command(*args), (args, 'resident'))
        assert before == tree_files(repo)

        fixture = base / 'detached'
        def detached(mode):
            shutil.copytree(repo, fixture)

            def invoke(*args, data=None, **extra):
                if mode == 'git':
                    return run(['git', *args], fixture, env | extra, data,
                               start_new_session=True)
                return command(*args, mode=mode, cwd=fixture, data=data, extra=extra,
                               start_new_session=True)

            def setup(*args):
                result = run(['git', *args], fixture, env)
                assert result.returncode == 0, result

            def snapshot():
                files = tree_files(fixture)
                # Index stat fields depend on the inodes in each copy of the fixture.
                del files['.git/index']
                return files, invoke('ls-files', '--stage', '-z').stdout

            hook = fixture / '.git/hooks/pre-commit'
            hook.parent.mkdir(exist_ok=True)
            hook.write_text('''#!/bin/sh
set -eu
if [ -n "${NGIT_TEST_DAEMON-}" ]; then
    p=$PPID
    while [ "$p" -gt 1 ] && [ "$p" -ne "$NGIT_TEST_DAEMON" ]; do
        p=$(sed -n 's/^PPid:[[:space:]]*//p' "/proc/$p/status")
    done
    [ "$p" -eq "$NGIT_TEST_DAEMON" ]
fi
printf 'ran once\n' >>hook-ran
printf 'pre-commit ran\n' >&2
''')
            hook.chmod(0o755)
            setup('add', 'tracked')
            results = {}

            def record(label, args, status=0, data=None, **extra):
                result = invoke(*args, data=data, **extra)
                assert result.returncode == status, (label, mode, result)
                results[label] = result, snapshot()

            record('commit', ['commit', '-F', '-'], data=b'Detached commit\n\nMessage body.\n',
                   **({'NGIT_TEST_DAEMON': str(pid)} if mode == 'resident' else {}))
            assert (fixture / 'hook-ran').read_bytes() == b'ran once\n'
            hook.unlink()

            (fixture / 'tracked').write_bytes(b'stash this\n')
            record('stash', ['stash', 'push', '-m', 'detached stash'])
            setup('switch', '-q', 'side')
            (fixture / 'tracked').write_bytes(b'conflicting change\n')
            setup('add', 'tracked')
            setup('commit', '-qm', 'side change')
            setup('switch', '-q', 'main')
            record('merge', ['merge', '--no-edit', 'side'], status=1)
            setup('merge', '--abort')

            # Textconv reads the file named by Git and writes binary-safe output.
            (fixture / '.gitattributes').write_text('tracked diff=upper\n')
            converter = base / 'textconv'
            converter.write_text("#!/bin/sh\ntr '[:lower:]' '[:upper:]' <\"$1\"\n")
            converter.chmod(0o755)
            setup('config', 'diff.upper.textconv', str(converter))
            (fixture / 'tracked').write_bytes(b'converted worktree\n')
            record('textconv', ['diff', '--', 'tracked'])
            assert b'+CONVERTED WORKTREE\n' in results['textconv'][0].stdout

            bulk = fixture / 'bulk'
            bulk.mkdir()
            for i in range(1000):
                (bulk / f'file-{i:04d}').write_text(f'payload {i}\n')
            record('add 1,000 files', ['add', 'bulk'])
            assert results['add 1,000 files'][1][1].count(b'\0') == 1001
            shutil.rmtree(fixture)
            return results

        reference, direct, resident = (detached(mode) for mode in ('git', '0', 'resident'))
        for label, (expected, (expected_files, expected_index)) in reference.items():
            direct_result, direct_state = direct[label]
            resident_result, resident_state = resident[label]
            same(direct_result, resident_result, label)
            assert direct_state == resident_state, (label, 'resident repository differs')
            same(expected, resident_result, (label, 'Git'))
            actual_files, actual_index = resident_state
            assert actual_index == expected_index, (label, 'Git index entries differ')
            assert {p: value for p, value in actual_files.items() if not p.startswith('.git/')} == {
                p: value for p, value in expected_files.items() if not p.startswith('.git/')
            }, (label, 'Git worktree differs')

        binary = [b'rev-parse', b'--sq-quote', b'', b'-q', b'raw\xff\nbytes']
        data = b'HEAD:tracked\nmissing\xff\n' * 512
        for args, payload, extra in [
                (binary, None, {'NGIT_TEST_BINARY': os.fsdecode(b'x\xff\ny')}),
                (['config', '--get', 'test.binary'], None,
                 {'GIT_CONFIG_COUNT': '1', 'GIT_CONFIG_KEY_0': 'test.binary',
                  'GIT_CONFIG_VALUE_0': os.fsdecode(b'x\xff\ny')}),
                (['cat-file', '--batch'], data, {}),
                (['rev-parse', 'HEAD'], None,
                 {f'NGIT_TEST_LARGE_{i}': 'x' * 60000 for i in range(20)})]:
            old = command(*args, mode='shell', data=payload, extra=extra)
            for mode in ('0', 'resident'):
                same(old, command(*args, mode=mode, data=payload, extra=extra), args)

        for descriptor in range(3):
            def close_descriptor():
                os.close(descriptor)
            args = ['rev-parse', 'HEAD']
            old = command(*args, mode='shell', preexec_fn=close_descriptor)
            same(old, command(*args, preexec_fn=close_descriptor), f'closed fd {descriptor}')

        # Linux compares the descriptors in flight of all the user's processes
        # with this limit: a low one makes the client run the command itself
        # while other tests run.
        file_limit = min(5000, resource.getrlimit(resource.RLIMIT_NOFILE)[1])

        def settings():
            os.umask(0o077)
            os.nice(5)
            os.sched_setaffinity(0, {min(os.sched_getaffinity(0))})
            resource.setrlimit(resource.RLIMIT_NOFILE, (file_limit, file_limit))
            signal.signal(signal.SIGUSR1, signal.SIG_IGN)

        fixture = base / 'write'
        def write_fixture(mode):
            result = command('init', '-q', '--template=', str(fixture), mode=mode, preexec_fn=settings)
            assert result.returncode == 0, result
            files = tree_files(fixture)
            shutil.rmtree(fixture)
            return files
        assert write_fixture('shell') == write_fixture('0') == write_fixture('resident')

        # Requests use their own temporary directory, not the daemon's, which
        # can be gone.  `bisect run' keeps the command's output there.
        stop(pid)
        gone = base / 'gone'
        gone.mkdir()
        pid = start(TMPDIR=str(gone), LC_ALL='C')
        gone.rmdir()
        bisected = base / 'bisected'
        script = r"""git init -q . && for i in 1 2 3 4 5; do
            echo $i >f; git add f; git commit -qm $i; done
            printf '#!/bin/sh\necho out; echo err >&2; test $(cat f) -lt 3\n' >check
            chmod +x check"""
        dates = {'GIT_AUTHOR_NAME': 'T', 'GIT_AUTHOR_EMAIL': 't@example.org',
                 'GIT_COMMITTER_NAME': 'T', 'GIT_COMMITTER_EMAIL': 't@example.org',
                 'GIT_AUTHOR_DATE': '1700000000 +0000', 'GIT_COMMITTER_DATE': '1700000000 +0000'}
        def bisect(mode):
            bisected.mkdir()
            assert run(['sh', '-c', script], bisected, {**env, **dates}).returncode == 0
            assert command('bisect', 'start', 'HEAD', 'HEAD~4', mode=mode, cwd=bisected).returncode == 0
            result = command('bisect', 'run', './check', mode=mode, cwd=bisected)
            shutil.rmtree(bisected)
            return result
        expected = bisect('shell')
        assert expected.returncode == 0 and b'first bad commit' in expected.stdout, expected
        same(expected, bisect('resident'), 'temporary directory of the request')
        stop(pid)
        pid = start()

        output = base / 'append'
        for mode in ('shell', '0', 'resident'):
            output.write_bytes(b'prefix\n')
            with output.open('ab') as stream:
                e = env.copy()
                if mode == 'shell':
                    e.update(NGIT_CLIENT='0', NGIT_SERVER='0')
                elif mode == '0':
                    e['NGIT_SERVER'] = '0'
                subprocess.run([ngit, 'rev-parse', 'HEAD'], cwd=repo, env=e, stdout=stream,
                               stdin=subprocess.DEVNULL, check=True, timeout=8)
            assert output.read_bytes() == b'prefix\n' + head.stdout

        def deleted_cwd(mode):
            gone = base / 'gone'
            gone.mkdir()
            def delete():
                gone.rmdir()
            # Supplying the deleted working directory must preserve the one-shot result.
            return command('rev-parse', 'HEAD', mode=mode, cwd=gone, preexec_fn=delete)
        same(deleted_cwd('shell'), deleted_cwd('resident'), 'deleted cwd')

        with concurrent.futures.ThreadPoolExecutor(max_workers=50) as pool:
            for result in pool.map(lambda _: command('rev-parse', 'HEAD'), range(50)):
                same(head, result, 'parallel request')

        client = blocked(preexec_fn=settings)
        child = until(lambda: worker(pid))
        child_status = Path(f'/proc/{child}/status').read_text()
        assert re.search(r'^Umask:\s+0077$', child_status, re.M)
        ignored = int(re.search(r'^SigIgn:\s+(\w+)$', child_status, re.M)[1], 16)
        assert ignored & (1 << (signal.SIGUSR1 - 1))
        assert resource.prlimit(child, resource.RLIMIT_NOFILE) == (file_limit, file_limit)
        assert os.getpriority(os.PRIO_PROCESS, child) == min(19, os.getpriority(os.PRIO_PROCESS, 0) + 5)
        assert os.sched_getaffinity(child) == {min(os.sched_getaffinity(0))}
        client.kill()
        client.communicate(timeout=5)
        until(lambda: not Path(f'/proc/{child}').exists())
        assert client.returncode == -signal.SIGKILL

        def refused_descriptor():
            """Ask for a command whose worker cannot pass a descriptor back."""
            address, = image.parent.glob('s-*')
            ours, theirs = sockets.socketpair()
            asker = os.fork()
            if asker == 0:
                answer = b'failed'
                try:
                    resource.setrlimit(resource.RLIMIT_NOFILE, (3000, 3000))
                    os.chdir(address.parent)
                    peer = sockets.socket(sockets.AF_UNIX)
                    peer.settimeout(8)
                    peer.connect(address.name)
                    os.chdir(repo)
                    words = ['rev-parse', 'HEAD'] + ['%s=%s' % pair for pair in env.items()]
                    body = b''.join(os.fsencode(word) + b'\0' for word in words)
                    null = os.open('/dev/null', os.O_RDWR)
                    peer.sendmsg([struct.pack('=4I', len(body), 2, 7, 0)],
                                 [(sockets.SOL_SOCKET, sockets.SCM_RIGHTS,
                                   array.array('i', [null, null, null, os.open('.', os.O_PATH)]))])
                    theirs.send(b'1')
                    theirs.recv(1)
                    peer.sendall(body)
                    answer = peer.recv(8)
                finally:
                    theirs.send(b'=' + answer)
                    os._exit(0)
            first, second = sockets.socketpair()
            with ours, theirs, first, second:
                ours.settimeout(10)
                assert ours.recv(1) == b'1'
                for _ in range(16):
                    first.sendmsg([b'x'], [(sockets.SOL_SOCKET, sockets.SCM_RIGHTS,
                                            array.array('i', [0] * 200))])
                ours.send(b'2')
                answer = ours.recv(16)
            os.waitpid(asker, 0)
            return answer
        # An explicit decline lets the client run the command itself.
        if os.getuid() != 0 and file_limit >= 3000:
            assert refused_descriptor() == b'=\0'
        same(head, command('rev-parse', 'HEAD'), 'after a refused descriptor')

        client = blocked()
        child = until(lambda: worker(pid))
        os.kill(child, signal.SIGTERM)
        client.communicate(timeout=5)
        assert client.returncode == -signal.SIGTERM, client.returncode

        client = blocked()
        child = until(lambda: worker(pid))
        os.kill(child, signal.SIGSTOP)
        stopped_workers.add(child)
        until(lambda: re.search(r'^State:\s+T', Path(f'/proc/{child}/status').read_text(), re.M))
        os.kill(pid, signal.SIGKILL)
        assert until(lambda: reaped(pid))
        pids.discard(pid)
        result, error = client.communicate(timeout=5)
        assert client.returncode == 125 and not result and b'ngit' in error, (client.returncode, result, error)
        until(lambda: reaped(child))
        stopped_workers.discard(child)

        pid = start()
        socket, = image.parent.glob('s-*')
        socket.chmod(0o660)
        same(head, command('rev-parse', 'HEAD'), 'unsafe socket mode')
        socket.chmod(0o600)
        if os.getuid() == 0:
            os.chown(socket, 1, -1)
            same(head, command('rev-parse', 'HEAD'), 'unsafe socket owner')
            os.chown(socket, 0, -1)
        stop(pid)

        manifest.chmod(0o644)
        same(head, command('rev-parse', 'HEAD'), 'unsafe manifest mode')
        assert stat.S_IMODE(manifest.stat().st_mode) == 0o600
        image.parent.chmod(0o755)
        try:
            same(head, command('rev-parse', 'HEAD'), 'unsafe cache mode')
        finally:
            image.parent.chmod(0o700)

        # An unprivileged run cannot create files owned by a different UID.
        if os.getuid() == 0:
            os.chown(manifest, 1, -1)
            same(head, command('rev-parse', 'HEAD'), 'unsafe manifest owner')
            assert manifest.stat().st_uid == 0
            os.chown(image.parent, 1, -1)
            try:
                same(head, command('rev-parse', 'HEAD'), 'unsafe cache owner')
            finally:
                os.chown(image.parent, 0, -1)

        def rebuild(mutate):
            ino = image.stat().st_ino
            mutate()
            same(head, command('rev-parse', 'HEAD'), 'stale image')
            assert image.stat().st_ino != ino

        source = checkout / 'lisp/ngit-client-source.el'
        expendable = source.with_name('new-test-input.el')
        rebuild(lambda: source.touch())
        original = source.read_bytes()
        rebuild(lambda: source.write_bytes(original + b'\n'))
        rebuild(lambda: expendable.write_text(';; new input\n'))
        rebuild(expendable.unlink)

        def replace_runtime():
            replacement = pinned_runtime.with_suffix('.replacement')
            shutil.copy2(pinned_runtime, replacement)
            replacement.replace(pinned_runtime)
        rebuild(replace_runtime)

        first, later = base / 'first-path', base / 'later-path'
        first.mkdir()
        later.mkdir()
        (later / 'nelisp').symlink_to(pinned_runtime)
        search = {'NGIT_NELISP': 'nelisp', 'PATH': f'{first}:{later}:{os.environ["PATH"]}'}
        same(head, command('rev-parse', 'HEAD', extra=search), 'PATH selection')
        same(head, command('rev-parse', 'HEAD', extra=search), 'warm PATH selection')
        (first / 'nelisp').symlink_to('/bin/false')
        rejected = command('rev-parse', 'HEAD', extra=search)
        assert rejected.returncode == 1 and not rejected.stdout, rejected
        (first / 'nelisp').unlink()
        same(head, command('rev-parse', 'HEAD', extra=search), 'restored PATH selection')
        same(head, command('rev-parse', 'HEAD', extra=search | {'NGIT_NELISP': ''}), 'empty runtime')
        without_runtime = env.copy()
        without_runtime.pop('NGIT_NELISP')
        without_runtime.update(PATH=search['PATH'])
        same(head, run([ngit, 'rev-parse', 'HEAD'], repo, without_runtime), 'unset runtime')

        second = base / 'another-checkout'
        shutil.copytree(checkout, second, ignore=shutil.ignore_patterns('target'))
        same(head, command('rev-parse', 'HEAD', launcher=second / 'bin/ngit'), 'second checkout')
        assert (second / 'target/startup-image/ngit.cold').stat().st_ino != image.stat().st_ino

        idle_pid = start(NGIT_SERVER_IDLE='1')
        until(lambda: reaped(idle_pid))
        pids.discard(idle_pid)
        assert server_pid() is None
        same(head, command('rev-parse', 'HEAD', mode='auto'), 'auto bootstrap')
        auto_pid = until(server_pid)
        stop(auto_pid)
        print(f'PASS server ({len(cases)} read cases, {len(resident)} detached cases, and lifecycle)')
    finally:
        for client in clients:
            if client.poll() is None:
                client.kill()
            client.communicate(timeout=5)
        for pid in pids:
            if not reaped(pid):
                try:
                    os.kill(pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                until(lambda: reaped(pid))
        for pid in stopped_workers:
            if not reaped(pid):
                os.kill(pid, signal.SIGKILL)
                until(lambda: reaped(pid))
        # The auto-start bootstrap can also be adopted.
        for pid in children(os.getpid()):
            until(lambda: reaped(pid))
PY
