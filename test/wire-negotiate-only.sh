#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
NGIT_ARG=${1:?usage: wire-negotiate-only.sh NGIT}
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
touch repo.git/git-daemon-export-ok
"$GIT" init -q -b main source
"$GIT" -C source config user.name Wire
"$GIT" -C source config user.email wire@example.invalid
printf '%s\n' one >source/file
"$GIT" -C source add file
"$GIT" -C source commit -qm one
"$GIT" -C source remote add origin "$PWD/repo.git"
"$GIT" -C source push -q origin HEAD:refs/heads/main
"$GIT" --git-dir=repo.git symbolic-ref HEAD refs/heads/main
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" daemon --reuseaddr --export-all --base-path="$PWD" --listen=127.0.0.1 --port="$port" >daemon.out 2>daemon.err &
server=$!
server2=
trap 'kill "$server" 2>/dev/null || true; [ -z "$server2" ] || kill "$server2" 2>/dev/null || true; wait "$server" 2>/dev/null || true; [ -z "$server2" ] || wait "$server2" 2>/dev/null || true' EXIT HUP INT TERM
python3 - "$port" "$server" <<'PY'
import socket, sys, time, os
port, pid = int(sys.argv[1]), int(sys.argv[2])
for _ in range(250):
    if not os.path.exists('/proc/%d' % pid):
        raise SystemExit('daemon exited before listening')
    s = socket.socket()
    try:
        s.connect(('127.0.0.1', port)); s.close(); break
    except OSError:
        s.close(); time.sleep(.02)
else:
    raise SystemExit('daemon did not listen')
PY
url="git://127.0.0.1:$port/repo.git"
"$GIT" clone -q "$url" ref
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" clone -q "$url" ng
printf '%s\n' two >>source/file
"$GIT" -C source add file
"$GIT" -C source commit -qm two
"$GIT" -C source push -q origin HEAD:refs/heads/main
cp -a ref ref.v2.before
cp -a ng ng.v2.before
set +e
GIT_PROTOCOL=version=2 "$GIT" -C ref fetch -q --negotiate-only --negotiation-tip=HEAD origin >git.out 2>git.err
gs=$?
GIT_PROTOCOL=version=2 NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ng fetch -q --negotiate-only --negotiation-tip=HEAD origin >ngit.out 2>ngit.err
ns=$?
set -e
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "fetch --negotiate-only mismatch: git=$gs ngit=$ns" >&2
  diff -u git.out ngit.out >&2 || true
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
if ! diff -qr ref.v2.before ref >/dev/null || ! diff -qr ng.v2.before ng >/dev/null; then
  echo "fetch --negotiate-only changed repository files" >&2
  exit 1
fi
port2=$(python3 -c 'import socket;s=socket.socket();s.bind(("127.0.0.1",0));print(s.getsockname()[1]);s.close()')
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" daemon --reuseaddr --export-all --base-path="$PWD" --listen=127.0.0.1 --port="$port2" >daemon-v0.out 2>daemon-v0.err &
server2=$!
python3 - "$port2" "$server2" <<'PY'
import socket, sys, time, os
port, pid = int(sys.argv[1]), int(sys.argv[2])
for _ in range(250):
    if not os.path.exists('/proc/%d' % pid):
        raise SystemExit('v0 daemon exited before listening')
    s = socket.socket()
    try:
        s.connect(('127.0.0.1', port)); s.close(); break
    except OSError:
        s.close(); time.sleep(.02)
else:
    raise SystemExit('v0 daemon did not listen')
PY
url2="git://127.0.0.1:$port2/repo.git"
"$GIT" -C ref remote set-url origin "$url2"
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ng remote set-url origin "$url2"
cp -a ref ref.v0.before
cp -a ng ng.v0.before
GIT_PROTOCOL=version=0 "$GIT" -C ref fetch -q --negotiate-only --negotiation-tip=HEAD origin >git-v0.out 2>git-v0.err
GIT_PROTOCOL=version=0 NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ng fetch -q --negotiate-only --negotiation-tip=HEAD origin >ngit-v0.out 2>ngit-v0.err
if ! cmp -s git-v0.out ngit-v0.out || ! cmp -s git-v0.err ngit-v0.err; then
  echo "fetch --negotiate-only protocol v0 mismatch" >&2
  diff -u git-v0.out ngit-v0.out >&2 || true
  diff -u git-v0.err ngit-v0.err >&2 || true
  exit 1
fi
if ! diff -qr ref.v0.before ref >/dev/null || ! diff -qr ng.v0.before ng >/dev/null; then
  echo "fetch --negotiate-only protocol v0 changed repository files" >&2
  exit 1
fi
"$GIT" -C ref show-ref >refs.git
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ng show-ref >refs.ngit
if ! cmp -s refs.git refs.ngit; then
  echo "fetch --negotiate-only changed repository refs" >&2
  exit 1
fi
echo "fetch --negotiate-only: 2 protocol cases passed"
