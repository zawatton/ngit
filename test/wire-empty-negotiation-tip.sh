#!/bin/sh
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
NGIT_ARG=${1:-$ROOT/bin/ngit}
case $NGIT_ARG in /*) NGIT=$NGIT_ARG;; *) NGIT=$PWD/$NGIT_ARG;; esac
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
HOME=$(mktemp -d) || exit 1
export HOME GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 LC_ALL=C
"$GIT" init -q --bare remote.git
"$GIT" init -q local
"$GIT" -C local remote add origin "$PWD/remote.git"
set +e
"$GIT" -C local fetch --negotiate-only --negotiation-tip=HEAD origin >git.out 2>git.err
gs=$?
NGIT_NO_IMAGE=1 NGIT_NO_ELC=1 NGIT_CLIENT=0 "$NGIT" -C local fetch --negotiate-only --negotiation-tip=HEAD origin >ngit.out 2>ngit.err
ns=$?
set -e
if [ "$gs" != "$ns" ] || ! cmp -s git.out ngit.out || ! cmp -s git.err ngit.err; then
  echo "empty negotiation-tip mismatch: git=$gs ngit=$ns" >&2
  diff -u git.err ngit.err >&2 || true
  exit 1
fi
echo 'empty negotiation-tip: 1 case passed'
