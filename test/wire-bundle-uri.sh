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
reap --git-dir=repo.git config uploadpack.advertiseBundleURIs true
reap --git-dir=repo.git config bundle.base.uri 'https://example.invalid/base.bundle'
reap --git-dir=repo.git config bundle.base.creationToken 7
reap --git-dir=repo.git config bundle.incremental.uri 'https://example.invalid/incremental.bundle'
python3 - "$GIT" "$NGIT" "$PWD/repo.git" <<'PY'
import os, re, subprocess, sys
GIT, NGIT, repo = sys.argv[1:]
ENV = dict(os.environ, GIT_PROTOCOL='version=2', GIT_CONFIG_GLOBAL='/dev/null',
           GIT_CONFIG_NOSYSTEM='1', NGIT_NO_IMAGE='1', NGIT_NO_ELC='1', NGIT_CLIENT='0')
def pkt(text):
    data = text.encode()
    return ('%04x' % (len(data) + 4)).encode() + data
request = pkt('command=bundle-uri\n') + b'0000'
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
advertise = ['upload-pack', '--stateless-rpc', '--advertise-refs', repo]
query = ['upload-pack', '--stateless-rpc', repo]
for args, data in [(advertise, None), (query, request)]:
    expected, actual = run(GIT, args, data), run(NGIT, args, data)
    if expected != actual:
        print('bundle-uri mismatch: git=%r ngit=%r' % (expected, actual), file=sys.stderr)
        raise SystemExit(1)
if b'bundle-uri' not in run(GIT, advertise)[1]:
    raise SystemExit('Git did not advertise bundle-uri')
print('protocol v2 bundle-uri: 2 cases passed')
PY
