#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
cd "$(mktemp -d)" || exit 1
GIT=${GIT:-git}
NGIT=${NGIT:-$ROOT/bin/ngit}
reap() { python3 /tmp/reap.py "$GIT" "$@"; }
port=$(python3 -c 'import socket;s=socket.socket();s.bind(("127.0.0.1",0));print(s.getsockname()[1]);s.close()')
reap init -q --bare repo.git
touch repo.git/git-daemon-export-ok
reap init -q -b main source
reap -C source config user.name Wire
reap -C source config user.email wire@example.invalid
printf '%s\n' one >source/file
reap -C source add file
reap -C source commit -qm one
reap -C source remote add origin "$PWD/repo.git"
reap -C source push -q origin HEAD:refs/heads/main
reap --git-dir=repo.git symbolic-ref HEAD refs/heads/main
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
reap clone -q "$url" ref
reap clone -q "$url" ng
printf '%s\n' two >>source/file
reap -C source add file
reap -C source commit -qm two
reap -C source push -q origin HEAD:refs/heads/main
cp -a ref ref.v2.before
cp -a ng ng.v2.before
set +e
GIT_PROTOCOL=version=2 python3 /tmp/reap.py "$GIT" -C ref fetch -q --negotiate-only --negotiation-tip=HEAD origin >git.out 2>git.err
gs=$?
GIT_PROTOCOL=version=2 NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ng fetch -q --negotiate-only --negotiation-tip=HEAD origin >ngit.out 2>ngit.err
ns=$?
set -e
sed -i '/^reap.py: collected [0-9][0-9]* orphans$/d' git.err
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
reap -C ref remote set-url origin "$url2"
reap -C ng remote set-url origin "$url2"
cp -a ref ref.v0.before
cp -a ng ng.v0.before
GIT_PROTOCOL=version=0 python3 /tmp/reap.py "$GIT" -C ref fetch -q --negotiate-only --negotiation-tip=HEAD origin >git-v0.out 2>git-v0.err
GIT_PROTOCOL=version=0 NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ng fetch -q --negotiate-only --negotiation-tip=HEAD origin >ngit-v0.out 2>ngit-v0.err
sed -i '/^reap.py: collected [0-9][0-9]* orphans$/d' git-v0.err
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
reap -C ref show-ref >refs.git
reap -C ng show-ref >refs.ngit
if ! cmp -s refs.git refs.ngit; then
  echo "fetch --negotiate-only changed repository refs" >&2
  exit 1
fi
echo "fetch --negotiate-only: 2 protocol cases passed"
