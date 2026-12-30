#!/usr/bin/env python3
"""Compare fetch, pull and merge with git where tags and default remotes matter.

usage: fetch-merge-tags.py [WORD]     # only the cases that contain WORD

Every case is "SETUP | COMMAND".  Both programs run COMMAND in their own copy
of one repository after SETUP; then output, status, history, refs, FETCH_HEAD,
the reflog and the last commit must be the same.
"""
import os, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ENV = {k: v for k, v in os.environ.items() if not k.startswith("GIT_") or k == "GIT_DEFAULT_HASH"}
ENV.update(LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_MERGE_AUTOEDIT="no", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")

SOURCE = r"""
git init -q -b main src; cd src; git commit -q --allow-empty -m 1; cd ..
git clone -q src base; cd src
for i in 2 3 4; do echo $i >f; git add f; git commit -q -m $i; git tag l$i; git tag -a -m x a$i; done
git -c advice.nestedTag=false tag -a -m n nest a3; git tag blob HEAD:f; git tag -a -m t tree HEAD^{tree}
git switch -q -c side HEAD~1; git commit -q --allow-empty -m s; git tag s1; git switch -q main
cd ../base; git switch -q -c div; git commit -q --allow-empty -m div; git switch -q main; git branch cur
git remote add two "$(git config remote.origin.url)"
"""
SHOW = r"""
git cat-file -p HEAD; git log -3 --format='%h %p %s'; git status -sb; ls
git for-each-ref --format='%(refname) %(objectname)'; cat .git/FETCH_HEAD; git reflog -3
"""
CASES = r"""
: | fetch origin main:refs/heads/x
: | fetch origin main
: | fetch origin
: | fetch origin refs/tags/a4:refs/heads/z
: | fetch origin refs/tags/a4:refs/fetched/z
: | fetch origin refs/tags/l4:refs/fetched/z
: | fetch origin refs/tags/a3:refs/fetched/z
: | fetch origin refs/tags/nest:refs/fetched/z
: | fetch origin refs/tags/nest
: | fetch origin refs/tags/*:refs/fetched/*
: | fetch origin refs/tags/a*:refs/fetched/*
: | fetch origin refs/tags/a4:refs/tags/a3
: | fetch origin main:refs/heads/x refs/tags/a3
: | fetch origin main:refs/heads/x refs/tags/a3:refs/fetched/a
: | fetch origin refs/tags/blob:refs/fetched/b
: | fetch origin refs/tags/tree:refs/fetched/t
: | fetch origin refs/*:refs/m/*
: | fetch --dry-run origin refs/tags/a3:refs/fetched/z
: | fetch --dry-run origin refs/tags/*:refs/fetched/*
: | fetch --no-tags origin refs/tags/*:refs/fetched/*
git config fetch.unpackLimit 1 | fetch origin refs/tags/a4:refs/fetched/z
git config fetch.unpackLimit 1 | fetch origin refs/tags/a3:refs/fetched/z
git config protocol.version 0 | fetch origin refs/tags/a3:refs/fetched/z
: | fetch origin main:div
: | fetch origin main:div side:refs/heads/ok
: | fetch --atomic origin main:div
: | fetch --dry-run origin main:div
: | fetch --force origin main:div
: | fetch origin main:div refs/tags/a2:refs/fetched/a
: | fetch --dry-run origin main:refs/heads/x
: | fetch --dry-run origin main
: | fetch --dry-run origin tag a3
: | fetch origin tag a3 refs/tags/a2:refs/fetched/a2
: | fetch --dry-run --no-tags origin main:refs/heads/x
: | fetch --dry-run --no-tags origin refs/tags/blob:refs/f/b main:refs/heads/x refs/tags/tree:refs/f/t refs/tags/a2:refs/f/a2
: | fetch --dry-run origin main:refs/heads/x side:refs/heads/y
git switch -q div | pull
git switch -q div | pull --rebase
git switch -q div | pull origin
git switch -q div | pull two
git switch -q div; git config branch.div.remote two | pull
git switch -q --detach | pull
git switch -q --detach | pull origin
git switch -q --detach | pull --rebase
: | pull two
: | pull --rebase two
git config branch.main.merge refs/heads/gone | pull
git config branch.main.merge refs/heads/gone | pull --rebase
: | pull origin refs/tags/blob
: | pull --rebase origin refs/tags/blob
: | pull origin refs/tags/a3
: | pull origin refs/tags/l3
: | pull --ff-only origin refs/tags/a3
: | pull --ff origin refs/tags/a3
: | pull origin tag a3
git fetch -q origin tag a3 | merge a3
git fetch -q origin tag a3 | merge refs/tags/a3
git fetch -q origin; O=$(git rev-parse a3); git tag -d a3 | merge $O
git fetch -q origin refs/tags/a3 | merge FETCH_HEAD
git fetch -q --no-tags origin refs/tags/a3 | merge FETCH_HEAD
git fetch -q --no-tags origin refs/tags/a3 | merge --ff-only FETCH_HEAD
git fetch -q --no-tags origin refs/tags/a3 | merge --squash FETCH_HEAD
git switch -q div | pull --no-rebase origin refs/tags/a3
git switch -q div | pull -q
git switch -q div; git remote remove two | pull
git switch -q div; git remote remove two; git remote remove origin | pull
: | pull nosuch
: | pull --rebase nosuch
: | pull origin nosuch
: | pull --dry-run
: | pull --dry-run origin main
: | pull --dry-run --rebase origin side
git switch -q div; git config branch.div.merge refs/heads/main | pull origin
git switch -q div; git config branch.div.remote origin | pull origin
git switch -q div; git config pull.rebase true | pull
git switch -q --orphan o | pull
git switch -q div; git branch -m 日本 | pull
: | pull origin main:div
git fetch -q origin tag a3 | merge --no-ff a3
git fetch -q origin tag a3 | merge --no-ff refs/tags/a3
git fetch -q origin tag a3 | merge --no-ff tags/a3
git fetch -q origin tag a3 | merge --no-ff -m hello a3
git fetch -q origin tag a3 | merge --no-ff --log a3
git fetch -q origin tag nest | merge --no-ff nest
git fetch -q origin tag nest | merge nest
git fetch -q origin tag a3; git branch b a3; git update-ref refs/other/t $(git rev-parse a3) | merge refs/other/t
git fetch -q origin tag a3 | merge tags/a3
git fetch -q origin tag a3 | merge a3^{}
git fetch -q origin tag a3 | merge a3~0
git fetch -q origin tag a3; git config merge.ff true | merge $(git rev-parse a3)
git fetch -q origin tag a3; git config merge.ff only | merge $(git rev-parse a3)
git fetch -q origin tag a3 | merge --ff $(git rev-parse a3)
git fetch -q origin tag a3 | merge --squash $(git rev-parse a3)
git fetch -q origin tag a3 tag l2 | merge a3 l2
git fetch -q origin tag a3 tag s1 | merge a3 s1
git fetch -q origin main | merge FETCH_HEAD
git fetch -q origin main | merge --no-ff FETCH_HEAD
git fetch -q origin main | merge -q --ff-only FETCH_HEAD
git fetch -q origin tag a3; git merge -q --ff-only a3 | merge $(git rev-parse a3)
git fetch -q origin tag a3; git merge -q --ff-only a3; git tag -a -m y mine HEAD~1 | merge $(git rev-parse mine)
git fetch -q --no-tags origin refs/tags/a3; git switch -q --orphan o | merge FETCH_HEAD
git fetch -q origin tag a3; git tag -d a3; git tag a3 a2 | merge FETCH_HEAD
T='git tag -a -m'; git fetch -q origin main; git switch -qc u; git commit -q --allow-empty -m u; $T ubody ut; git switch -q main; git switch -qc v; git commit -q --allow-empty -m v; $T vbody vt; git tag vl; git switch -q main | merge ut vt
T='git tag -a -m'; git fetch -q origin main; git switch -qc u; git commit -q --allow-empty -m u; $T ubody ut; git switch -q main; git switch -qc v; git commit -q --allow-empty -m v; $T vbody vt; git tag vl; git switch -q main | merge --log ut vt
T='git tag -a -m'; git switch -qc u; git commit -q --allow-empty -m u; $T ubody ut; git switch -q main; git switch -qc v; git commit -q --allow-empty -m v; git tag vl; git switch -q main | merge ut vl
T='git tag -a -m'; git switch -q div; git tag -a -m 日本語 日本; git switch -q main; git commit -q --allow-empty -m m | merge --log 日本
git tag -a -m "#x" h div; git commit -q --allow-empty -m m | merge h
git tag l div; git commit -q --allow-empty -m m | merge --log l
git tag -a -m b div div; git commit -q --allow-empty -m m | merge div
git tag -a -m b div div; git commit -q --allow-empty -m m | merge heads/div
git commit -q --allow-empty -m m | merge refs/heads/div
git update-ref refs/remotes/origin/r div; git commit -q --allow-empty -m m | merge refs/remotes/origin/r
git update-ref refs/remotes/origin/r div; git commit -q --allow-empty -m m | merge origin/r
git update-ref refs/remotes/origin/HEAD div; git commit -q --allow-empty -m m | merge origin
git tag -a -m b t div; git commit -q --allow-empty -m m | merge -m own --log t
git tag -a -m b t div; git commit -q --allow-empty -m m | merge -s ours t
git tag -a -m b t div; git commit -q --allow-empty -m m | merge --no-commit t
git tag -a -m b t div; git commit -q --allow-empty -m m | merge --squash t
git switch -q --orphan o | merge main
git switch -q --orphan o | merge -q div
git switch -q --orphan o | merge --no-ff div
git switch -q --orphan o | merge --squash div
git switch -q --orphan o | merge --ff-only -m x div
git fetch -q origin main; git switch -q --orphan o; echo z > g; git add g | merge origin/main
git tag -a -m b div div; git commit -q --allow-empty -m m | merge --no-ff div
git commit -q --allow-empty -m m | merge div
git commit -q --allow-empty -m m | merge -m own --log div
git commit -q --allow-empty -m m; git switch -q div; git switch -q main | merge @{-1}
git commit -q --allow-empty -m m; git branch -q -u div | merge @{u}
git commit -q --allow-empty -m m; git branch -q -u div | merge
git commit -q --allow-empty -m m | merge div~0
git commit -q --allow-empty -m m; git switch -q div; git commit -q --allow-empty -m d2; git switch -q main | merge div~1
git commit -q --allow-empty -m m; git switch -q div; git commit -q --allow-empty -m d2; git switch -q main | merge --log div^
git commit -q --allow-empty -m m; git switch -q div; git commit -q --allow-empty -m d2; git switch -q main | merge --log div~
git commit -q --allow-empty -m m; git switch -q div; git commit -q --allow-empty -m d2; git switch -q main | merge div^0
git commit -q --allow-empty -m m; git switch -qc e; git commit -q --allow-empty -m e; git commit -q --allow-empty -m e2; git switch -q main; git commit -q --allow-empty -m m2 | merge --log e^ div~0
git fetch -q origin | merge
git fetch -q origin; git commit -q --allow-empty -m m | merge
git switch -q div | merge
git switch -q div; git config branch.div.remote origin | merge
git switch -q div; git config branch.div.remote origin; git config branch.div.merge refs/heads/zz | merge
git switch -q --detach | merge
git config merge.defaultToUpstream false | merge
git remote remove origin; git remote remove two | pull
git remote remove origin; git remote remove two | fetch
git remote remove origin | fetch
git remote remove two; git remote rename origin o2; git config --unset branch.main.remote | fetch
git remote remove two; git remote rename origin o2; git config --unset branch.main.remote | fetch o2
git remote remove two; git remote rename origin o2; git config --unset branch.main.remote; git switch -q --detach | fetch
git remote remove two; git remote rename origin o2; git switch -q div | push --dry-run o2
git remote remove two; git remote rename origin o2; git switch -q div | push --dry-run
git remote remove two; git remote rename origin o2; git switch -q div; git config push.default current | push --dry-run
git remote remove two; git remote rename origin o2; git switch -q div | ls-remote
git remote remove two; git remote remove origin | fetch --all
git remote remove two; git remote remove origin | fetch --tags
git remote remove two; git remote remove origin | push
git remote remove two; git remote remove origin | ls-remote
git remote remove two; git remote remove origin; git config branch.main.remote foo | fetch
git remote rename origin o2; git config --unset branch.main.remote | fetch
git remote remove two; git remote remove origin | fetch origin
""".strip().splitlines()


def sh(text, cwd, *args):
    # -f: a refspec with a star is not a file name pattern.
    p = subprocess.run(["sh", "-f", "-c", text, "sh", *args], cwd=cwd, env=ENV, timeout=100,
                       stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    return p.returncode, p.stdout


def main():
    word = sys.argv[1] if len(sys.argv) > 1 else ""
    cases = [c.split(" | ", 1) for c in CASES if word in c]
    with tempfile.TemporaryDirectory(prefix="fetch-merge-tags-") as top:
        status, out = sh("set -e\n" + SOURCE, top)
        assert status == 0, out

        def one(item):
            number, (setup, command) = item
            seen = []
            for program in ("git", os.path.join(ROOT, "bin", "ngit")):
                # The same path length, so that messages with the path align.
                repo = os.path.join(top, "%s%d" % ("g" if program == "git" else "n", number))
                shutil.copytree(os.path.join(top, "base"), repo, symlinks=True)
                sh(setup, repo)
                result = sh('eval "\\"\\$1\\" $2"', repo, program, command)
                seen.append((result, sh(SHOW, repo)[1]))
                shutil.rmtree(repo)
            return seen

        with ThreadPoolExecutor(int(os.environ.get("JOBS", "4"))) as pool:
            results = list(pool.map(one, enumerate(cases)))
    failures = 0
    for (setup, command), (git, ngit) in zip(cases, results):
        if git != ngit:
            failures += 1
            print("FAIL %s | %s\n  git  %r\n  ngit %r" % (setup, command, git, ngit))
    print("fetch-merge-tags: %d comparisons, %d failures" % (len(cases), failures))
    return 1 if failures or not cases else 0


if __name__ == "__main__":
    sys.exit(main())
