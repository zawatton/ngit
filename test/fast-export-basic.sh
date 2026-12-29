#!/bin/sh
set -eu
cd "$(mktemp -d)" || exit 1
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 LC_ALL=C
git init -q
git config user.name Tester
git config user.email t@x
printf x > f
git add f
git commit -qm one
git fast-export HEAD >git.out
"$1" fast-export HEAD >ngit.out
cmp git.out ngit.out
