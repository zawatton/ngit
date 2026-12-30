#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
NGIT_ARG=${1:?usage: wire-fetch-stdin.sh NGIT}
case $NGIT_ARG in /*) NGIT=$NGIT_ARG;; *) NGIT=$PWD/$NGIT_ARG;; esac
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
HOME=$PWD/home
mkdir "$HOME"
TMPDIR=$PWD
export HOME TMPDIR GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=Wire GIT_AUTHOR_EMAIL=wire@example.invalid
export GIT_COMMITTER_NAME=Wire GIT_COMMITTER_EMAIL=wire@example.invalid
"$GIT" init -q source
cd source
"$GIT" -c user.name=Wire -c user.email=wire@example.invalid commit --allow-empty -qm first
"$GIT" checkout -qb topic
"$GIT" -c user.name=Wire -c user.email=wire@example.invalid commit --allow-empty -qm second
cd ..
"$GIT" clone -q source ref
cp -a ref ng
printf '%s\n' third >source/third
"$GIT" -C source add third
"$GIT" -C source -c user.name=Wire -c user.email=wire@example.invalid commit -qm third
printf '+refs/heads/topic:refs/remotes/origin/from-stdin\n' > input
set +e
"$GIT" -C ref fetch -q --stdin origin <input >git.out 2>git.err
gs=$?
"$NGIT" -C ng fetch -q --stdin origin <input >ngit.out 2>ngit.err
ns=$?
set -e
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "fetch --stdin output mismatch: git=$gs ngit=$ns" >&2
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
"$GIT" -C ref fetch -q --negotiation-tip=HEAD origin >tip.git.out 2>tip.git.err
"$NGIT" -C ng fetch -q --negotiation-tip=HEAD origin >tip.ngit.out 2>tip.ngit.err
if ! cmp -s tip.git.out tip.ngit.out || ! cmp -s tip.git.err tip.ngit.err; then
  echo "fetch --negotiation-tip output mismatch" >&2
  diff -u tip.git.err tip.ngit.err >&2 || true
  exit 1
fi
"$GIT" -C ref fetch -q --prefetch origin >prefetch.git.out 2>prefetch.git.err
"$NGIT" -C ng fetch -q --prefetch origin >prefetch.ngit.out 2>prefetch.ngit.err
if ! cmp -s prefetch.git.out prefetch.ngit.out || ! cmp -s prefetch.git.err prefetch.ngit.err; then
  echo "fetch --prefetch output mismatch" >&2
  diff -u prefetch.git.err prefetch.ngit.err >&2 || true
  exit 1
fi
"$GIT" -C ref show-ref >refs.git
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C ng show-ref >refs.ngit
sed 's/refs.git/refs/' refs.git >expected
sed 's/refs.ngit/refs/' refs.ngit >actual
if ! cmp -s expected actual; then
  echo "fetch --stdin refs differ" >&2
  diff -u expected actual >&2 || true
  exit 1
fi
echo "fetch --stdin: 1 case passed"
