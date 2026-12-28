#!/bin/sh
set -eu
ngit=$1
cd "$(mktemp -d)" || exit 1
mkdir git-copy ngit-copy
(cd git-copy && git init -q)
(cd ngit-copy && "$ngit" init -q)
printf 'blob\nmark :1\ndata 5\nhello\n' >stream
(cd git-copy && git fast-import <../stream >/dev/null 2>../git.err)
(cd ngit-copy && "$ngit" fast-import <../stream >/dev/null 2>../ngit.err)
oid=$(printf hello | git -C git-copy hash-object --stdin)
git -C git-copy cat-file blob "$oid" >git.blob
git -C ngit-copy cat-file blob "$oid" >ngit.blob
cmp git.blob ngit.blob
