#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
NGIT_ARG=${1:?usage: wire-object-info.sh NGIT}
case $NGIT_ARG in /*) NGIT=$NGIT_ARG;; *) NGIT=$PWD/$NGIT_ARG;; esac
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
HOME=$PWD/home
mkdir "$HOME"
TMPDIR=$PWD
export HOME TMPDIR GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
"$GIT" init -q --bare repo.git
"$GIT" init -q -b main source
"$GIT" -C source config user.name Wire
"$GIT" -C source config user.email wire@example.invalid
printf 'object-info payload\n' >source/file
"$GIT" -C source add file
"$GIT" -C source commit -qm initial
"$GIT" -C source push -q "$PWD/repo.git" HEAD:refs/heads/main
"$GIT" --git-dir=repo.git config transfer.advertiseObjectInfo true
oid=$("$GIT" -C source rev-parse HEAD:file)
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
    if program == NGIT:
        command = [program, 'upload-pack', repo]
    p = subprocess.run(command, env=ENV, input=data, stdout=subprocess.PIPE,
                       stderr=subprocess.PIPE, timeout=15)
    err = p.stderr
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
