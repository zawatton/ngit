#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
cd "$(mktemp -d)" || exit 1
GIT=${GIT:-git}
NGIT=${NGIT:-$ROOT/bin/ngit}
reap() { python3 /tmp/reap.py "$GIT" "$@"; }
reap init -q source
cd source
reap -c user.name=Wire -c user.email=wire@example.invalid commit --allow-empty -qm first
reap checkout -qb topic
reap -c user.name=Wire -c user.email=wire@example.invalid commit --allow-empty -qm second
cd ..
reap clone -q source ref
cp -a ref ng
printf '+refs/heads/topic:refs/remotes/origin/from-stdin\n' > input
set +e
python3 /tmp/reap.py "$GIT" -C ref fetch -q --stdin origin <input >git.out 2>git.err
gs=$?
"$NGIT" -C ng fetch -q --stdin origin <input >ngit.out 2>ngit.err
ns=$?
set -e
sed -i '/^reap.py: collected [0-9][0-9]* orphans$/d' git.err
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "fetch --stdin output mismatch: git=$gs ngit=$ns" >&2
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
python3 /tmp/reap.py "$GIT" -C ref show-ref >refs.git
python3 /tmp/reap.py "$GIT" -C ng show-ref >refs.ngit
sed 's/refs.git/refs/' refs.git >expected
sed 's/refs.ngit/refs/' refs.ngit >actual
if ! cmp -s expected actual; then
  echo "fetch --stdin refs differ" >&2
  diff -u expected actual >&2 || true
  exit 1
fi
echo "fetch --stdin: 1 case passed"
