#!/bin/sh
# An unbuffered request must get a reply while stdin remains open.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
exec python3 - "$root/bin/ngit" <<'PY'
import os
import select
import subprocess
import sys
import tempfile

ngit = os.environ.get('NGIT', sys.argv[1])
with tempfile.TemporaryDirectory(prefix='cat-file-streaming-') as repo:
    subprocess.run(['git', 'init', '-q', repo], check=True)
    oid = subprocess.check_output(['git', 'hash-object', '-w', '--stdin'],
                                  cwd=repo, input=b'data').strip()
    for args, request, expected in [
        (['--batch-command'], b'info ' + oid + b'\n', oid + b' blob 4\n'),
        (['--batch-command', '-Z'], b'contents ' + oid + b'\0',
         oid + b' blob 4\0data\0'),
        (['--batch-check'], oid + b'\n', oid + b' blob 4\n'),
    ]:
        with subprocess.Popen([ngit, 'cat-file', *args], stdin=subprocess.PIPE,
                              stdout=subprocess.PIPE, cwd=repo) as child:
            try:
                child.stdin.write(request)
                child.stdin.flush()
                received = b''
                while len(received) < len(expected):
                    if not select.select([child.stdout], [], [], 5)[0]:
                        raise AssertionError(f'{args}: timed out with stdin still open')
                    chunk = os.read(child.stdout.fileno(), len(expected) - len(received))
                    if not chunk:
                        break
                    received += chunk
                assert received == expected, (args, received, expected)
                child.stdin.close()
                assert child.wait(timeout=5) == 0, args
            finally:
                if child.poll() is None:
                    child.kill()
print('cat-file streaming: 3 passed')
PY
