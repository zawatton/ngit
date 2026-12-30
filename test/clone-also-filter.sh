#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
NGIT_ARG=${1:?usage: clone-also-filter.sh NGIT}
case $NGIT_ARG in /*) NGIT=$NGIT_ARG;; *) NGIT=$PWD/$NGIT_ARG;; esac
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
HOME=$PWD/home
mkdir "$HOME"
TMPDIR=$PWD
export HOME TMPDIR GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=Wire GIT_AUTHOR_EMAIL=wire@example.invalid
export GIT_COMMITTER_NAME=Wire GIT_COMMITTER_EMAIL=wire@example.invalid
export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=protocol.file.allow GIT_CONFIG_VALUE_0=always
"$GIT" init -q --bare child.git
"$GIT" init -q -b main child-work
"$GIT" -C child-work config user.name Wire
"$GIT" -C child-work config user.email wire@example.invalid
printf '%s\n' payload >child-work/payload
"$GIT" -C child-work add payload
"$GIT" -C child-work commit -qm child
"$GIT" -C child-work push -q "$PWD/child.git" HEAD:refs/heads/main
"$GIT" --git-dir=child.git config uploadpack.allowFilter true
"$GIT" --git-dir=child.git symbolic-ref HEAD refs/heads/main
"$GIT" init -q --bare super.git
"$GIT" init -q -b main super-work
"$GIT" -C super-work config user.name Wire
"$GIT" -C super-work config user.email wire@example.invalid
"$GIT" -C super-work submodule add -q "file://$PWD/child.git" sub
"$GIT" -C super-work commit -qm super
"$GIT" -C super-work push -q "$PWD/super.git" HEAD:refs/heads/main
"$GIT" --git-dir=super.git config uploadpack.allowFilter true
"$GIT" --git-dir=super.git symbolic-ref HEAD refs/heads/main
url="file://$PWD/super.git"
set +e
"$GIT" clone -q --recurse-submodules --filter=blob:none --also-filter-submodules "$url" ref >git.out 2>git.err
gs=$?
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" clone -q --recurse-submodules --filter=blob:none --also-filter-submodules "$url" ngit >ngit.out 2>ngit.err
ns=$?
set -e
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "clone --also-filter-submodules mismatch: git=$gs ngit=$ns" >&2
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
"$GIT" -C ref/sub config --get remote.origin.partialclonefilter >git.filter 2>git.filter.err
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ngit/sub config --get remote.origin.partialclonefilter >ngit.filter 2>ngit.filter.err
if ! cmp -s git.filter ngit.filter || ! cmp -s git.filter.err ngit.filter.err; then
  echo "submodule partial clone filter differs" >&2
  diff -u git.filter ngit.filter >&2 || true
  exit 1
fi
echo "clone --also-filter-submodules: 1 case passed"
