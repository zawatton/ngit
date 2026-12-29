#!/bin/sh
set -eu
ngit=$1
git=$(command -v git)
cd "$(mktemp -d)" || exit 1
mkdir g n g2 n2
"$git" init -q g
"$ngit" init -q n
"$git" init -q g2
"$ngit" init -q n2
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
"$git" -C g2 fast-import --quiet --cat-blob-fd 3 <stream >g2.out 2>g2.err 3>g2.query
"$ngit" -C n2 fast-import --quiet --cat-blob-fd 3 <stream >n2.out 2>n2.err 3>n2.query
cmp g.out n.out
cmp g.err n.err
cmp g.query n.query
cmp g2.out n2.out
cmp g2.err n2.err
cmp g2.query n2.query
"$git" -C g show-ref >g.refs
"$git" -C n show-ref >n.refs
cmp g.refs n.refs
echo "fast-import queries: passed"
