#!/bin/sh
. /tmp/nelisp-cloud/env
. /tmp/ngit/env.sh
export TMPDIR=/tmp
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
cd "$(mktemp -d)" || exit 1
GIT=${GIT:-git}
NGIT=${NGIT:-$ROOT/bin/ngit}
reap() { python3 /tmp/reap.py "$GIT" "$@"; }
reap init -q --bare repo.git
reap init -q -b main source
reap -C source config user.name Wire
reap -C source config user.email wire@example.invalid
printf 'object-info payload\n' >source/file
reap -C source add file
reap -C source commit -qm initial
reap -C source push -q "$PWD/repo.git" HEAD:refs/heads/main
reap --git-dir=repo.git config transfer.advertiseObjectInfo true
oid=$(reap -C source rev-parse HEAD:file 2>/dev/null | sed '/^reap.py:/d')
python3 - "$GIT" "$NGIT" "$PWD/repo.git" "$oid" <<'PY'
import os, re, subprocess, sys
GIT, NGIT, repo, oid = sys.argv[1:]
ENV = dict(os.environ, GIT_PROTOCOL='version=2', GIT_CONFIG_GLOBAL='/dev/null',
           GIT_CONFIG_NOSYSTEM='1', NGIT_NO_IMAGE='1', NGIT_NO_ELC='1', NGIT_CLIENT='0')
def pkt(text):
    data = text.encode()
    return ('%04x' % (len(data) + 4)).encode() + data
request = (pkt('command=object-info\n') + b'0001' + pkt('size\n') +
           pkt('oid ' + oid + '\n') + b'0000')
def run(program, args, data=None):
    command = [program] + args
    if program == GIT:
        command = [sys.executable, '/tmp/reap.py'] + command
    else:
        command = [program, 'upload-pack', repo]
    p = subprocess.run(command, env=ENV, input=data, stdout=subprocess.PIPE,
                       stderr=subprocess.PIPE, timeout=15)
    err = re.sub(rb'(?m)^reap\.py: collected [0-9]+ orphans\n?$', b'', p.stderr)
    out = re.sub(rb'(?m)^[0-9a-f]{4}agent=[^\n]+\n', b'', p.stdout)
    if program == NGIT and data is not None:
        out = out[out.find(b'0000') + 4:]
    return p.returncode, out, err
for args, data in [(['upload-pack', '--stateless-rpc', '--advertise-refs', repo], None),
                   (['upload-pack', '--stateless-rpc', repo], request)]:
    expected = run(GIT, args, data)
    actual = run(NGIT, args, data)
    if expected != actual:
        print('object-info mismatch: git=%r ngit=%r' % (expected, actual), file=sys.stderr)
        raise SystemExit(1)
if b'object-info\n' not in expected[1] and b'object-info\n' not in run(GIT, ['upload-pack', '--stateless-rpc', '--advertise-refs', repo])[1]:
    raise SystemExit('Git did not advertise object-info')
print('protocol v2 object-info: 2 cases passed')
PY
