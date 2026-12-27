#!/usr/bin/env python3
"""Compare ngit with git on history walks, ref listings and status.

usage: history-refs-table.py [WORD]   # only the commands that contain WORD

A small repository with merges, equal dates, tags on tags, packed and loose
refs, symbolic, broken and missing refs, a packed name in upper case, a
mailmap and nested ignore files is built for SHA-1 and SHA-256, and every
command is run with and without a commit graph.  Output, errors and status
must be the same.  NGIT names another ngit to test.
"""
import os, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
ENV = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
ENV.update(LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x", GIT_COMMITTER_NAME="c",
           GIT_COMMITTER_EMAIL="c@x", GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000", GIT_OPTIONAL_LOCKS="0", GIT_PAGER="cat")

SETUP = r"""
set -e
git init -q -b main --object-format=$F r; cd r
c() { echo "$1" >>"$2"; git add "$2"; GIT_COMMITTER_DATE="$3 +0000" GIT_AUTHOR_DATE="$3 +0900" git commit -q -m "$1"; }
mkdir d d/e; c one f 1700000000; c two d/g 1700000001; c three d/e/h 1700000001
# Walks read the commit-graph only past their first hundred commits.
i=0; while [ $i -lt 110 ]; do i=$((i+1)); GIT_AUTHOR_NAME="n$((i%3))" git commit -q --allow-empty -m e$i; done
git checkout -q -b side; c side s 1700000002
GIT_AUTHOR_NAME='B Name' GIT_AUTHOR_EMAIL=b@x c side2 s 1700000002
git checkout -q main; c four f 1700000002
GIT_COMMITTER_DATE='1700000003 +0000' git merge -q --no-ff -m merge side
GIT_AUTHOR_NAME='a other' GIT_AUTHOR_EMAIL=old@x c five d/g 1700000004
printf 'Mapped <a@x> a other <old@x>\nB New <b@x>\n' >.mailmap; git add .mailmap; c six f 1700000005
odd=$(printf 'tree %s\nparent %s\nauthor x y <o@x> 1700000006 +0000\ncommitter c <c@x> 1700000006 +0000\n\nodd\n' \
  $(git rev-parse HEAD^{tree}) $(git rev-parse HEAD) | git hash-object -t commit -w --stdin --literally)
git update-ref refs/heads/main $odd
git tag light HEAD~1; git tag -a -m a ann HEAD~2; git tag -a -m b on-tag ann; git tag -a -m t tree-tag HEAD^{tree}
git tag blob-tag $(git rev-parse HEAD:f)
git branch ünï HEAD~3; git branch zz side
git update-ref refs/remotes/origin/main HEAD~1; git update-ref refs/remotes/origin/ünï side
git symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/main
git pack-refs --all
git tag late HEAD~4; git branch loose HEAD~2; git update-ref refs/heads/zz HEAD~1
up=$(git rev-parse HEAD~5 | tr a-f A-F)
printf '%s refs/zz/upper\n' $up >>.git/packed-refs
sed -i '1s/ sorted//' .git/packed-refs
git update-index -q --refresh
printf '*.o\n' >.gitignore; mkdir -p u/v u/w d/i; printf 'skip*\n' >d/.gitignore
touch u/v/n u/w/x.o d/skip1 d/i/new x.o d/e/more
"""
BROKEN = r"""
printf '%s\n' $(printf '%s' "$(git rev-parse HEAD)" | tr 0-9a-f 1) >.git/refs/heads/gone
echo junk >.git/refs/tags/junk
echo 'ref: refs/heads/nowhere' >.git/refs/heads/dangling
"""

COMMANDS = """
describe
describe --all
describe --all HEAD~3
describe --tags HEAD~2
describe --contains HEAD~4
describe --all --match=l* --exclude=late
describe --candidates=1 --long --all side
describe --dirty
describe --always --tags HEAD~6
shortlog -s HEAD
shortlog -s -n -e HEAD
shortlog -s -c HEAD
shortlog -s --group=author --group=committer HEAD
shortlog -s --group=format:%an HEAD
shortlog HEAD~3..HEAD
log --oneline
log --oneline --all --graph
log --oneline --decorate --reverse
log --oneline --author=B
log --oneline --since=1700000003
log --oneline -- d
log --oneline --follow -- d/g
log -5 --name-only
log --oneline HEAD~2^2~1
for-each-ref
for-each-ref --sort=-committerdate
for-each-ref --sort=objecttype --count=5
for-each-ref --format=%(objectname)%(refname)%(objecttype)
for-each-ref --contains=side
for-each-ref --merged=HEAD~1
for-each-ref refs/zz
show-ref -d
branch
branch -a
branch -r
branch -vv
branch -a -v
branch --contains side
branch --merged
branch -a --sort=-committerdate
status
status -s
status --porcelain=v2
status -uno
status -uall --ignored
merge-base HEAD side
merge-base --all HEAD side
merge-base --is-ancestor side HEAD
rev-parse HEAD~1 HEAD~4 HEAD~6 HEAD~40
rev-parse refs/zz/upper
rev-parse refs/zz/upper~0
rev-list --count HEAD
rev-list --count --left-right main...side
rev-list --max-count=3 HEAD~1
rev-list --objects HEAD~2..HEAD
""".split("\n")[1:-1]

# Gaps older than this test, met only with the broken refs of BROKEN.
KNOWN_BROKEN = {"for-each-ref --sort=-committerdate", "for-each-ref --sort=objecttype --count=5",
                "log --oneline --all --graph", "branch -a --sort=-committerdate",
                "branch -a", "branch -a -v"}


def run(argv, cwd):
    r = subprocess.run(argv, cwd=cwd, env=ENV, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=60)
    return r.returncode, r.stdout, r.stderr


def main():
    word = sys.argv[1] if len(sys.argv) > 1 else ""
    failed = total = 0
    with tempfile.TemporaryDirectory() as tmp, ThreadPoolExecutor(8) as pool:
        for fmt in ("sha1", "sha256"):
            for graph, broken in ((False, False), (True, False), (False, True)):
                top = os.path.join(tmp, "%s-%d%d" % (fmt, graph, broken))
                os.mkdir(top)
                script = "F=%s\n" % fmt + SETUP
                script += "git commit-graph write --reachable\n" if graph else ""
                script += BROKEN if broken else ""
                built = subprocess.run(["sh", "-c", script], cwd=top, env=ENV,
                                       capture_output=True)
                if built.returncode:
                    sys.exit("setup failed: %s" % built.stderr.decode())
                repo = os.path.join(top, "r")
                commands = [c for c in COMMANDS
                            if word in c and not (broken and c in KNOWN_BROKEN)]
                pairs = pool.map(lambda c: (run(["git"] + c.split(), repo),
                                            run([NGIT] + c.split(), repo)), commands)
                for command, (want, got) in zip(commands, pairs):
                    total += 1
                    if want != got:
                        failed += 1
                        print("DIFF %s graph=%d broken=%d: %s (status %d/%d)"
                              % (fmt, graph, broken, command, want[0], got[0]))
    print("history-refs-table: %d of %d differ" % (failed, total))
    sys.exit(1 if failed or not total else 0)


if __name__ == "__main__":
    main()
