#!/bin/sh
set -eu
ngit=$1
git=$(command -v git)
cd "$(mktemp -d)" || exit 1
mkdir g n
"$git" init -q g
"$ngit" init -q n
cat >stream <<'EOF'
blob
mark :10
data 1
x
commit refs/heads/main
mark :1
committer A <a@x> 1 +0000
data 1
b
M 100644 :10 "sp ace"
commit refs/heads/main
mark :2
committer A <a@x> 2 +0000
data 1
c
from :1
ls :1 "sp ace"
M 100644 :10 f
ls "f"
cat-blob :10
get-mark :2
EOF
"$git" -C g fast-import --quiet --cat-blob-fd=3 <stream >g.out 2>g.err 3>g.query
"$ngit" -C n fast-import --quiet --cat-blob-fd=3 <stream >n.out 2>n.err 3>n.query
cmp g.out n.out
cmp g.err n.err
cmp g.query n.query
"$git" -C g show-ref >g.refs
"$git" -C n show-ref >n.refs
cmp g.refs n.refs
echo "fast-import queries: passed"
