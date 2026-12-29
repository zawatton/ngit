#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
cd "$(mktemp -d)" || exit 1
GIT=${GIT:-git}
NGIT=${NGIT:-$ROOT/bin/ngit}
reap() { python3 /tmp/reap.py "$GIT" "$@"; }
export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=protocol.file.allow GIT_CONFIG_VALUE_0=always
reap init -q --bare child.git
reap init -q -b main child-work
reap -C child-work config user.name Wire
reap -C child-work config user.email wire@example.invalid
printf '%s\n' payload >child-work/payload
reap -C child-work add payload
reap -C child-work commit -qm child
reap -C child-work push -q "$PWD/child.git" HEAD:refs/heads/main
reap --git-dir=child.git config uploadpack.allowFilter true
reap --git-dir=child.git symbolic-ref HEAD refs/heads/main
reap init -q --bare super.git
reap init -q -b main super-work
reap -C super-work config user.name Wire
reap -C super-work config user.email wire@example.invalid
reap -C super-work submodule add -q "file://$PWD/child.git" sub
reap -C super-work commit -qm super
reap -C super-work push -q "$PWD/super.git" HEAD:refs/heads/main
reap --git-dir=super.git config uploadpack.allowFilter true
reap --git-dir=super.git symbolic-ref HEAD refs/heads/main
url="file://$PWD/super.git"
set +e
python3 /tmp/reap.py "$GIT" clone -q --recurse-submodules --filter=blob:none --also-filter-submodules "$url" ref >git.out 2>git.err
gs=$?
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" clone -q --recurse-submodules --filter=blob:none --also-filter-submodules "$url" ngit >ngit.out 2>ngit.err
ns=$?
set -e
sed -i '/^reap.py: collected [0-9][0-9]* orphans$/d' git.err
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "clone --also-filter-submodules mismatch: git=$gs ngit=$ns" >&2
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
python3 /tmp/reap.py "$GIT" -C ref/sub config --get remote.origin.partialclonefilter >git.filter 2>git.filter.err
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ngit/sub config --get remote.origin.partialclonefilter >ngit.filter 2>ngit.filter.err
sed -i '/^reap.py: collected [0-9][0-9]* orphans$/d' git.filter.err
if ! cmp -s git.filter ngit.filter || ! cmp -s git.filter.err ngit.filter.err; then
  echo "submodule partial clone filter differs" >&2
  diff -u git.filter ngit.filter >&2 || true
  exit 1
fi
echo "clone --also-filter-submodules: 1 case passed"
