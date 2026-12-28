#!/bin/sh
set -eu
ngit=$1
cd "$(mktemp -d)" || exit 1
mkdir git-repo ngit-repo
git -C git-repo init -q
git -C ngit-repo init -q
python3 - <<'PY' >stream
for i in range(1, 10001):
    print("commit refs/heads/main")
    print("mark :%d" % i)
    print("author A <a@x> 1700000000 +0000")
    print("committer C <c@x> 1700000000 +0000")
    print("data 0\n")
    if i > 1:
        print("from :%d" % (i - 1))
    print()
PY
python3 - git-repo ../git.marks stream git.rss <<'PY'
import resource, subprocess, sys
repo, marks, stream, rss = sys.argv[1:]
with open(stream, "rb") as f:
    p = subprocess.run(["git", "-C", repo, "fast-import", "--quiet",
                        "--export-marks=" + marks], stdin=f)
if p.returncode: sys.exit(p.returncode)
open(rss, "w").write(str(resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss))
PY
python3 - "$ngit" ngit-repo ../ngit.marks stream ngit.rss <<'PY'
import resource, subprocess, sys
command, repo, marks, stream, rss = sys.argv[1:]
with open(stream, "rb") as f:
    p = subprocess.run([command, "-C", repo, "fast-import", "--quiet",
                        "--export-marks=" + marks], stdin=f)
if p.returncode: sys.exit(p.returncode)
open(rss, "w").write(str(resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss))
PY
cmp git.marks ngit.marks
git -C git-repo show-ref >git.refs
git -C ngit-repo show-ref >ngit.refs
cmp git.refs ngit.refs
git -C git-repo rev-list --count refs/heads/main >git.count
git -C ngit-repo rev-list --count refs/heads/main >ngit.count
cmp git.count ngit.count
test "$(cat git.count)" = 10000
test "$(cat ngit.rss)" -lt 262144
