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

mkdir source git-commits ngit-commits
git -C source init -q
git -C source -c user.name=Tester -c user.email=t@example.com commit --allow-empty -qm first
git -C source fast-export HEAD >commit-stream
git -C git-commits init -q
git -C ngit-commits init -q
(cd git-commits && git fast-import <../commit-stream >/dev/null 2>../git-commit.err)
(cd ngit-commits && "$ngit" fast-import <../commit-stream >/dev/null 2>../ngit-commit.err)
git -C git-commits show-ref >git-refs
git -C ngit-commits show-ref >ngit-refs
cmp git-refs ngit-refs
git -C git-commits cat-file -p HEAD >git-commit
git -C ngit-commits cat-file -p HEAD >ngit-commit
cmp git-commit ngit-commit

mkdir git-delimited ngit-delimited
git -C git-delimited init -q
git -C ngit-delimited init -q
printf 'blob\nmark :1\ndata <<END\nhello\nEND\nget-mark :1\n' >delimited-stream
(cd git-delimited && git fast-import --quiet <../delimited-stream >../git-mark)
(cd ngit-delimited && "$ngit" fast-import --quiet <../delimited-stream >../ngit-mark)
cmp git-mark ngit-mark

mkdir git-options ngit-options
git -C git-options init -q
git -C ngit-options init -q
(cd git-options && git fast-import --quiet --max-pack-size=1m --depth=10 \
  --active-branches=3 --big-file-threshold=10 --date-format=raw \
  --export-pack-edges=../git-edges <../stream)
(cd ngit-options && "$ngit" fast-import --quiet --max-pack-size=1m --depth=10 \
  --active-branches=3 --big-file-threshold=10 --date-format=raw \
  --export-pack-edges=../ngit-edges <../stream)
cmp git-edges ngit-edges

mkdir note-source git-notes ngit-notes
git -C note-source init -q
git -C note-source -c user.name=A -c user.email=a@x commit --allow-empty -qm base
git -C note-source fast-export HEAD >note-stream
printf 'blob\nmark :2\ndata 4\nnote\ncommit refs/notes/commits\nmark :3\nauthor A <a@x> 1700000000 +0000\ncommitter A <a@x> 1700000000 +0000\ndata 4\nnote\nN :2 :1\n\n' >>note-stream
git -C git-notes init -q
git -C ngit-notes init -q
(cd git-notes && git fast-import --quiet <../note-stream)
(cd ngit-notes && "$ngit" fast-import --quiet <../note-stream)
git -C git-notes show-ref >git-note-refs
git -C ngit-notes show-ref >ngit-note-refs
cmp git-note-refs ngit-note-refs
mkdir git-note-stats ngit-note-stats
git -C git-note-stats init -q
git -C ngit-note-stats init -q
(cd git-note-stats && git fast-import <../note-stream >/dev/null 2>../git-note-stats.err)
(cd ngit-note-stats && "$ngit" fast-import <../note-stream >/dev/null 2>../ngit-note-stats.err)
grep '^      atoms:' git-note-stats.err >git-note-atoms
grep '^      atoms:' ngit-note-stats.err >ngit-note-atoms
cmp git-note-atoms ngit-note-atoms

mkdir git-mark-import ngit-mark-import
git -C git-mark-import init -q
git -C ngit-mark-import init -q
(cd git-mark-import && git fast-import --quiet --export-marks=../git-in.marks <../stream)
(cd ngit-mark-import && "$ngit" fast-import --quiet --export-marks=../ngit-in.marks <../stream)
cmp git-in.marks ngit-in.marks
printf 'blob\nmark :2\ndata 6\nsecond\nget-mark :1\nget-mark :2\n' >mark-import-stream
(cd git-mark-import && git fast-import --quiet --import-marks=../git-in.marks \
  --export-marks=../git-out.marks <../mark-import-stream >../git-mark-output)
(cd ngit-mark-import && "$ngit" fast-import --quiet --import-marks=../ngit-in.marks \
  --export-marks=../ngit-out.marks <../mark-import-stream >../ngit-mark-output)
cmp git-out.marks ngit-out.marks
cmp git-mark-output ngit-mark-output

mkdir git-atoms ngit-atoms
git -C git-atoms init -q
git -C ngit-atoms init -q
cat >atoms-stream <<'EOF'
blob
mark :10
data 1
x
commit refs/heads/main
mark :1
author A <a@x> 1 +0000
committer C <c@x> 1 +0000
data 1
paths
M 100644 :10 a
M 100644 :10 d/b

commit refs/heads/main
mark :2
author A <a@x> 2 +0000
committer C <c@x> 2 +0000
data 1
z
from :1
ls :1 q

done
EOF
(cd git-atoms && git fast-import <../atoms-stream >/dev/null 2>../git-atoms.err)
(cd ngit-atoms && "$ngit" fast-import <../atoms-stream >/dev/null 2>../ngit-atoms.err)
grep -E '^      atoms:|^Memory total:|^       pools:|^     objects:' git-atoms.err >git-atoms-count
grep -E '^      atoms:|^Memory total:|^       pools:|^     objects:' ngit-atoms.err >ngit-atoms-count
cmp git-atoms-count ngit-atoms-count

mkdir git-capacity ngit-capacity
git -C git-capacity init -q
git -C ngit-capacity init -q
python3 - <<'PY' >capacity-stream
for i in range(1, 5001):
    print("commit refs/heads/main")
    print("mark :%d" % i)
    print("author A <a@x> 1 +0000")
    print("committer C <c@x> 1 +0000")
    print("data 0")
    if i > 1:
        print("from :%d" % (i - 1))
    print()
print("done")
PY
(cd git-capacity && git fast-import <../capacity-stream >/dev/null 2>../git-capacity.err)
(cd ngit-capacity && "$ngit" fast-import <../capacity-stream >/dev/null 2>../ngit-capacity.err)
grep -E "^Alloc'd objects:|^      marks:|^      trees  :|^Memory total:|^       pools:|^     objects:" git-capacity.err >git-capacities
grep -E "^Alloc'd objects:|^      marks:|^      trees  :|^Memory total:|^       pools:|^     objects:" ngit-capacity.err >ngit-capacities
cmp git-capacities ngit-capacities

mkdir git-duplicates ngit-duplicates
git -C git-duplicates init -q
git -C ngit-duplicates init -q
printf 'blob\nmark :1\ndata 1\nx\nblob\nmark :2\ndata 1\nx\ndone\n' >duplicate-stream
(cd git-duplicates && git fast-import <../duplicate-stream >/dev/null 2>../git-duplicates.err)
(cd ngit-duplicates && "$ngit" fast-import <../duplicate-stream >/dev/null 2>../ngit-duplicates.err)
grep -E "^Total objects:|^      blobs  :" git-duplicates.err >git-duplicate-counts
grep -E "^Total objects:|^      blobs  :" ngit-duplicates.err >ngit-duplicate-counts
cmp git-duplicate-counts ngit-duplicate-counts
