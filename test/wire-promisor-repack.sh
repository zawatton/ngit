#!/bin/sh
set -eu
NGIT_ARG=${1:?usage: wire-promisor-repack.sh NGIT}
case $NGIT_ARG in /*) NGIT=$NGIT_ARG;; *) NGIT=$PWD/$NGIT_ARG;; esac
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
HOME=$PWD/home
mkdir "$HOME"
export HOME GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 LC_ALL=C TZ=UTC
export GIT_AUTHOR_NAME=Wire GIT_AUTHOR_EMAIL=wire@example.invalid
export GIT_COMMITTER_NAME=Wire GIT_COMMITTER_EMAIL=wire@example.invalid
export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=protocol.file.allow GIT_CONFIG_VALUE_0=always
"$GIT" init -q --bare remote.git
"$GIT" init -q -b main source
"$GIT" -C source config user.name Wire
"$GIT" -C source config user.email wire@example.invalid
mkdir source/dir
printf 'first payload\n' >source/a
printf 'directory payload\n' >source/dir/b
"$GIT" -C source add .
"$GIT" -C source commit -qm first
printf 'second payload\n' >source/a
"$GIT" -C source add a
"$GIT" -C source commit -qm second
"$GIT" -C source push -q "$PWD/remote.git" HEAD:refs/heads/main
"$GIT" --git-dir=remote.git symbolic-ref HEAD refs/heads/main
"$GIT" --git-dir=remote.git config uploadpack.allowFilter true
url="file://$PWD/remote.git"
set +e
"$GIT" clone -q --filter=blob:none --no-checkout "$url" ref >git.clone.out 2>git.clone.err
gclone=$?
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 \
  "$NGIT" clone -q --filter=blob:none --no-checkout "$url" ngit >ngit.clone.out 2>ngit.clone.err
nclone=$?
set -e
if [ "$gclone" != "$nclone" ] || ! cmp -s git.clone.out ngit.clone.out || ! cmp -s git.clone.err ngit.clone.err; then
  echo "partial clone mismatch: git=$gclone ngit=$nclone" >&2
  diff -u git.clone.err ngit.clone.err >&2 || true
  exit 1
fi
set +e
"$GIT" -C ref repack -q -d >git.out 2>git.err
gs=$?
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ngit repack -q -d >ngit.out 2>ngit.err
ns=$?
set -e
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "partial clone repack mismatch: git=$gs ngit=$ns" >&2
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
for repo in ref ngit; do
  "$GIT" -C "$repo" cat-file --batch-all-objects \
    --batch-check='%(objectname) %(objecttype) %(objectsize)' >"$repo.objects" 2>/dev/null
  find "$repo/.git/objects/pack" -name '*.promisor' -type f -print | wc -l >"$repo.promisors"
done
if ! cmp -s ref.objects ngit.objects || ! cmp -s ref.promisors ngit.promisors; then
  echo 'partial clone repack object or promisor inventory differs' >&2
  diff -u ref.objects ngit.objects >&2 || true
  diff -u ref.promisors ngit.promisors >&2 || true
  exit 1
fi
echo 'partial clone repack: 1 case passed'
