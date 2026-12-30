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
port=$(python3 -c 'import socket;s=socket.socket();s.bind(("127.0.0.1",0));print(s.getsockname()[1]);s.close()')
reap init -q --bare repo.git
reap init -q source
reap -C source config user.name Wire
reap -C source config user.email wire@example.invalid
printf 'include.txt\n' >source/patterns
printf 'yes\n' >source/include.txt
printf 'no\n' >source/exclude.txt
mkdir source/dir
printf 'nested\n' >source/dir/inside.txt
reap -C source add .
reap -C source commit -qm initial
oid=$(reap -C source rev-parse HEAD:patterns 2>/dev/null | sed '/^reap.py:/d')
reap -C source remote add origin "$PWD/repo.git"
reap -C source push -q origin HEAD:refs/heads/main
reap -C source push -q origin HEAD:refs/heads/secret
reap --git-dir=repo.git symbolic-ref HEAD refs/heads/main
touch repo.git/git-daemon-export-ok
reap --git-dir=repo.git config uploadpack.allowFilter true
reap --git-dir=repo.git config --add transfer.hideRefs refs/heads/secret
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" daemon --reuseaddr --export-all --base-path="$PWD" --listen=127.0.0.1 --port="$port" >daemon.out 2>daemon.err &
server=$!
trap 'kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true' EXIT HUP INT TERM
python3 - "$port" "$server" <<'PY'
import os, socket, sys, time
port, pid = int(sys.argv[1]), int(sys.argv[2])
for _ in range(250):
    if not os.path.exists('/proc/%d' % pid): raise SystemExit('daemon exited')
    s=socket.socket()
    try: s.connect(('127.0.0.1',port)); s.close(); break
    except OSError: s.close(); time.sleep(.02)
else: raise SystemExit('daemon did not listen')
PY
url="git://127.0.0.1:$port/repo.git"
reap ls-remote "$url" >git.refs
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" ls-remote "$url" >ngit.refs
if ! cmp -s git.refs ngit.refs; then echo 'upload-pack hideRefs mismatch' >&2; diff -u git.refs ngit.refs >&2 || true; exit 1; fi
set +e
reap clone -q --no-checkout --filter="sparse:oid=$oid" "$url" reference >git.out 2>git.err
gs=$?
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" clone -q --no-checkout --filter="sparse:oid=$oid" "$url" candidate >ngit.out 2>ngit.err
ns=$?
set -e
sed -i '/^reap.py: collected [0-9][0-9]* orphans$/d' git.err
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "sparse:oid clone mismatch: git=$gs ngit=$ns" >&2
  diff -u git.out ngit.out >&2 || true
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
reap -C reference rev-list --objects --filter="sparse:oid=$oid" --all >git.objects 2>/dev/null
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C candidate rev-list --objects --filter="sparse:oid=$oid" --all >ngit.objects 2>/dev/null
if ! cmp -s git.objects ngit.objects; then echo 'sparse:oid object list mismatch' >&2; diff -u git.objects ngit.objects >&2 || true; exit 1; fi
echo 'sparse:oid and upload-pack hideRefs: 2 cases passed'
