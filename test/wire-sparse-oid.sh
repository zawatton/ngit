#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
NGIT_ARG=${1:?usage: wire-sparse-oid.sh NGIT}
case $NGIT_ARG in /*) NGIT=$NGIT_ARG;; *) NGIT=$PWD/$NGIT_ARG;; esac
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
HOME=$PWD/home
mkdir "$HOME"
TMPDIR=$PWD
export HOME TMPDIR GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=Wire GIT_AUTHOR_EMAIL=wire@example.invalid
export GIT_COMMITTER_NAME=Wire GIT_COMMITTER_EMAIL=wire@example.invalid
port=$(python3 -c 'import socket;s=socket.socket();s.bind(("127.0.0.1",0));print(s.getsockname()[1]);s.close()')
"$GIT" init -q --bare repo.git
"$GIT" init -q source
"$GIT" -C source config user.name Wire
"$GIT" -C source config user.email wire@example.invalid
printf 'include.txt\n' >source/patterns
printf 'yes\n' >source/include.txt
printf 'no\n' >source/exclude.txt
mkdir source/dir
printf 'nested\n' >source/dir/inside.txt
"$GIT" -C source add .
"$GIT" -C source commit -qm initial
oid=$("$GIT" -C source rev-parse HEAD:patterns)
"$GIT" -C source remote add origin "$PWD/repo.git"
"$GIT" -C source push -q origin HEAD:refs/heads/main
"$GIT" -C source push -q origin HEAD:refs/heads/secret
"$GIT" --git-dir=repo.git symbolic-ref HEAD refs/heads/main
touch repo.git/git-daemon-export-ok
"$GIT" --git-dir=repo.git config uploadpack.allowFilter true
"$GIT" --git-dir=repo.git config --add transfer.hideRefs refs/heads/secret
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
"$GIT" ls-remote "$url" >git.refs
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" ls-remote "$url" >ngit.refs
if ! cmp -s git.refs ngit.refs; then echo 'upload-pack hideRefs mismatch' >&2; diff -u git.refs ngit.refs >&2 || true; exit 1; fi
set +e
"$GIT" clone -q --no-checkout --filter="sparse:oid=$oid" "$url" reference >git.out 2>git.err
gs=$?
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" clone -q --no-checkout --filter="sparse:oid=$oid" "$url" candidate >ngit.out 2>ngit.err
ns=$?
set -e
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "sparse:oid clone mismatch: git=$gs ngit=$ns" >&2
  diff -u git.out ngit.out >&2 || true
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
"$GIT" -C reference rev-list --objects --filter="sparse:oid=$oid" --all >git.objects 2>/dev/null
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C candidate rev-list --objects --filter="sparse:oid=$oid" --all >ngit.objects 2>/dev/null
if ! cmp -s git.objects ngit.objects; then echo 'sparse:oid object list mismatch' >&2; diff -u git.objects ngit.objects >&2 || true; exit 1; fi
echo 'sparse:oid and upload-pack hideRefs: 2 cases passed'
