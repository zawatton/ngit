#!/bin/sh
# Revision walks that read objects/info/commit-graph must print what git
# prints, with the graph current, stale (commits written after it),
# removed, turned off by core.commitGraph=false, and with a date changed
# in the graph file (git and ngit both trust the graph, so both must
# reorder alike; this also shows that ngit reads it).  The history has
# more than 100 commits (ngit opens the graph only after that many),
# merges, an octopus merge (the graph's EDGE chunk) and clock skew.
# Usage: sh test/log-commit-graph.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
repo=$out/repo

t=1700000000
commit() { # commit FILE MESSAGE [SKEW]: append to FILE and commit
  t=$((t + 60 + ${3:-0}))
  echo "$2" >> "$1"
  git add "$1"
  GIT_AUTHOR_DATE="$t +0000" GIT_COMMITTER_DATE="$t +0000" git commit -qm "$2"
}
merge() { # merge MESSAGE BRANCH...
  t=$((t + 60)); m=$1; shift
  GIT_AUTHOR_DATE="$t +0000" GIT_COMMITTER_DATE="$t +0000" \
    git merge -q --no-ff -m "$m" "$@" >/dev/null 2>&1 || exit 1
}

git init -q -b main "$repo" && cd "$repo" || exit 1
git config gc.auto 0
mkdir a b
i=0
while [ $i -lt 120 ]; do commit a/f "main $i"; i=$((i + 1)); done
git branch side
git branch o1 && git branch o2 && git branch o3
i=0
while [ $i -lt 40 ]; do commit b/g "main2 $i"; i=$((i + 1)); done
git checkout -q side
# A clock that went back an hour, then forward again.
i=0
while [ $i -lt 30 ]; do commit a/s "side $i" $([ $i = 5 ] && echo -3600 || echo 0); i=$((i + 1)); done
for b in o1 o2 o3; do git checkout -q $b; commit "$b" "$b"; done
git checkout -q main
merge "merge side" side
merge "octopus" o1 o2 o3
i=0
# Enough commits on top that the merges are walked after the first 100.
while [ $i -lt 130 ]; do commit b/g "main3 $i"; i=$((i + 1)); done
git tag mid
git commit-graph write --reachable || exit 1
test -s .git/objects/info/commit-graph || exit 1
cp .git/objects/info/commit-graph "$out/graph"

fail=0 cases=0
run() { # run STATE ARGS...: compare git and ngit
  state=$1; shift
  cases=$((cases + 1))
  git "$@" > "$out/g.o" 2> "$out/g.e"; echo "rc=$?" >> "$out/g.o"
  "$ngit" "$@" > "$out/n.o" 2> "$out/n.e"; echo "rc=$?" >> "$out/n.o"
  if ! cmp -s "$out/g.o" "$out/n.o" || ! cmp -s "$out/g.e" "$out/n.e"; then
    echo "FAIL [$state] $*"
    diff "$out/g.o" "$out/n.o" | head -10
    diff "$out/g.e" "$out/n.e" | head -5
    fail=1
  fi
}
all() {
  run "$1" log --format=%H
  run "$1" log --format='%h %p %t'
  run "$1" log --format='%H %an %s'
  run "$1" log --oneline
  run "$1" log --graph --oneline
  run "$1" log --graph --format=%h -40
  run "$1" log --topo-order --format=%H
  run "$1" log --date-order --format=%H
  run "$1" log --reverse --format=%H
  run "$1" log --first-parent --format=%H
  run "$1" log --parents --format=%H -30
  run "$1" log --format=%H -- a
  run "$1" log --format=%H -- b/g
  run "$1" log --full-history --format=%H -- a/s
  run "$1" log --simplify-merges --format=%H -- a
  run "$1" log --ancestry-path --format=%H side..main
  run "$1" log --boundary --format=%H mid~5..main
  run "$1" log --boundary --format=%H mid~140..mid
  run "$1" log --format=%H side...main
  run "$1" log --format=%H o1..o2
  run "$1" log --format=%H --author=Test -5
  run "$1" log --format=%H --grep='side 1'
  run "$1" log --format=%H --merges
  run "$1" log --format=%H --no-merges -50
  run "$1" log --format=%H --skip=100 -20
}

all current
# Stale: commits and a merge the graph does not know.
git checkout -q -b late side
commit a/late "late 1"
git checkout -q main
commit b/g "after graph"
merge "merge late" late
all stale

# Tampered: move the date of "side 29", the second parent of "merge side",
# a day later in the graph's CDAT chunk, ahead of the first parent's line
# (the skew left the side branch an hour behind it); git trusts the graph,
# and so must ngit.
victim=$(git log --format=%H --grep='^side 29$' main)
rm -f .git/objects/info/commit-graph
python3 - "$out/graph" .git/objects/info/commit-graph "$victim" <<'EOF' || exit 1
import struct, sys
data = bytearray(open(sys.argv[1], 'rb').read())
name = bytes.fromhex(sys.argv[3])
chunks = {}
for i in range(data[6]):
    cid, off = struct.unpack('>4sQ', data[8 + 12 * i:20 + 12 * i])
    chunks[cid] = off
fan, oidl, cdat = chunks[b'OIDF'], chunks[b'OIDL'], chunks[b'CDAT']
count = struct.unpack('>I', data[fan + 1020:fan + 1024])[0]
pos = [i for i in range(count) if data[oidl + 20 * i:oidl + 20 * i + 20] == name][0]
at = cdat + 36 * pos + 32
date = struct.unpack('>I', data[at:at + 4])[0]
data[at:at + 4] = struct.pack('>I', date + 86400)
open(sys.argv[2], 'wb').write(bytes(data))
EOF
git reset -q --hard mid
# Only walks that use the graph: ngit parses objects for a walk that shows
# every commit's body, and for the first 100 commits of any walk.
run tampered log --format=%H
run tampered log --format='%h %p %t'
run tampered log --topo-order --format=%H
run tampered log --date-order --format=%H
run tampered log --graph --oneline
run tampered log --format=%H -- a
run tampered log --reverse --format=%H
run tampered log --boundary --format=%H mid~140..mid
# Where git ignores the graph, both must print the object-date order.
run tampered -c core.commitGraph=false log --format=%H
run tampered -c core.commitGraph=false log --topo-order --format=%H
git rev-list --max-parents=0 HEAD > .git/shallow
run shallow log --format=%H
run shallow log --format='%h %p'
rm -f .git/shallow
# The negative control: the tampered graph changes git's order.
cases=$((cases + 1))
git log --format=%H > "$out/g.o"
git -c core.commitGraph=false log --format=%H > "$out/off.o"
if cmp -s "$out/g.o" "$out/off.o"; then
  echo "FAIL [control] the tampered graph does not change git's order"; fail=1
fi
rm -f .git/objects/info/commit-graph
all removed

if [ $fail = 0 ]; then
  echo "log-commit-graph: $cases cases identical"
else
  exit 1
fi
