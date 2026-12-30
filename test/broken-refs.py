#!/usr/bin/env python3
"""Compare ngit with git where refs or an included config file are broken.

usage: broken-refs.py [WORD]     # only the cases that contain WORD

Every case is "SETUP | COMMAND".  Both programs run COMMAND in their own copy
of one repository after SETUP; then output, status, ref files, packed-refs,
HEAD, reflogs and the set of objects must be the same.  SETUP may use $Z (the
null object name), $M (a name of no object) and $H (the commit of main).
"""
import os, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ENV = {k: v for k, v in os.environ.items() if not k.startswith("GIT_") or k == "GIT_DEFAULT_HASH"}
ENV.update(LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_TEMPLATE_DIR="",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")

SOURCE = r"""
git init -q -b main base; cd base; echo 1 >f; git add f; git commit -q -m 1
echo 2 >f; git commit -q -a -m 2; git branch ok; git tag t; git tag -a -m a ann
git update-ref refs/remotes/origin/main HEAD
git symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/main
git remote add origin ../origin
git init -q --bare ../origin; git push -q ../origin main
"""
PREFIX = r"""
H=$(git rev-parse main 2>/dev/null)
Z=$(echo $H | tr '0-9a-f' 0); M=$(echo $H | tr '0-9a-f' 1)
"""
SHOW = r"""
find .git/refs .git/packed-refs .git/HEAD .git/logs .git/FETCH_HEAD .git/ORIG_HEAD \
  -type f -o -type l 2>/dev/null | sort | while read f; do echo "== $f"; cat "$f"; done
find .git/objects -type f -path '*/??/*' | sort
"""
BAD = {"empty": ": >.git/refs/heads/bad", "junk": "echo junk >.git/refs/heads/bad",
       "zero": "echo $Z >.git/refs/heads/bad", "missing": "echo $M >.git/refs/heads/bad",
       "dangling": "echo ref: refs/heads/none >.git/refs/heads/bad",
       "name": "echo $H >.git/refs/heads/a..b"}
BLOCK = "git branch p/x; git pack-refs --all; echo $H >.git/refs/heads/p"
INCLUDE = "git config include.path inc; printf '[a\\nb = 1\\n' >.git/inc"
CASES = []


def cases(setup, commands):
    CASES.extend((setup, c.strip()) for c in commands.strip().splitlines())


for state in ("empty", "junk"):
    cases(BAD[state], """
    for-each-ref
    branch
    branch --merged
    show-ref
    log --oneline --all
    rev-parse --verify refs/heads/bad
    branch -D bad
    fsck
    """)
cases(BAD["junk"], """
    rev-parse --all
    branch new bad
    branch -f bad main
    update-ref refs/heads/bad HEAD
    update-ref -d refs/heads/bad
    switch -c bad
    switch bad
    merge bad
    symbolic-ref refs/heads/bad
    gc -q
    prune
    repack -adq
    fetch -q --prune origin
    bundle create -q ../b.bundle --all
    """)
cases(BAD["junk"] + "; printf 'create refs/heads/bad %s\\n' $H >.git/in", "update-ref --stdin <.git/in")
cases(BAD["zero"], """
    for-each-ref
    branch -v
    show-ref
    log --oneline -2 --decorate
    rev-list --all
    describe --tags --all HEAD
    name-rev HEAD
    branch -d bad
    update-ref refs/heads/bad HEAD $H
    update-ref refs/heads/bad HEAD $Z
    pack-refs --all
    merge bad
    gc -q
    prune
    repack -adq
    fsck
    """)
cases(BAD["missing"], """
    for-each-ref
    branch
    branch -v
    log --oneline --all
    log --oneline --branches
    log --oneline -2 --decorate
    describe --all
    name-rev HEAD
    branch -d bad
    branch -D bad
    pack-refs --all
    merge bad
    prune
    repack -adq
    fetch -q --prune origin
    bundle create -q ../b.bundle --all
    """)
cases(BAD["dangling"], """
    for-each-ref
    rev-parse --verify -q bad
    branch bad
    branch -f bad main
    switch -c bad
    update-ref refs/heads/bad HEAD $H
    update-ref -d refs/heads/bad
    fsck
    gc -q
    """)
cases(BAD["name"], """
    for-each-ref
    branch -v
    show-ref
    log --oneline --all
    pack-refs --all
    fsck
    """)
# A broken loose ref must not cost the packed value below it.
cases("git pack-refs --all; echo junk >.git/refs/heads/ok", "pack-refs --all")
cases("echo junk >.git/refs/remotes/origin/main", """
    branch -a
    status -sb
    """)
# Nothing may be dropped on the word of a broken ref.
cases("echo junk >.git/refs/remotes/origin/main", "fetch -q --prune origin")
cases("git branch p/x; echo junk >.git/refs/heads/ok; git pack-refs --all 2>/dev/null", """
    gc -q
    prune
    repack -adq
    """)
cases("echo junk >.git/refs/tags/bad", """
    tag
    tag -d t
    tag -f bad
    """)
cases("git symbolic-ref refs/heads/bad refs/heads/j; echo junk >.git/refs/heads/j", "for-each-ref")
cases("echo junk >.git/refs/heads/main", """
    branch
    commit --allow-empty -m x
    """)
cases(BLOCK, """
    branch -D p/x
    branch -m p/x q
    branch -c p/x q
    branch p/y
    switch -c p/y
    switch p/x
    for-each-ref
    """)
cases(INCLUDE, """
    rev-parse --git-dir
    rev-parse HEAD
    for-each-ref
    show-ref
    status -s
    config --list
    """)

# symbolic-ref, and writing through symbolic refs
cases(":", """
    symbolic-ref HEAD refs/heads/ok
    symbolic-ref -m why HEAD refs/heads/new
    symbolic-ref -mwhy refs/heads/s refs/heads/ok
    symbolic-ref -m '' HEAD refs/heads/ok
    symbolic-ref -m
    symbolic-ref HEAD foo
    symbolic-ref HEAD refs/heads/a..b
    symbolic-ref HEAD refs/tags/t
    symbolic-ref refs/heads/s main
    symbolic-ref FOO refs/heads/ok
    symbolic-ref refs/heads/ok/x refs/heads/main
    symbolic-ref refs/heads refs/heads/main
    symbolic-ref refs/heads/ok refs/heads/main
    symbolic-ref a b c
    symbolic-ref
    symbolic-ref -d
    symbolic-ref -d HEAD
    symbolic-ref -d refs/heads/ok
    symbolic-ref --del refs/heads/nope
    symbolic-ref -d refs/remotes/origin/HEAD
    symbolic-ref nope
    symbolic-ref -q nope
    symbolic-ref --bad
    symbolic-ref -h
    symbolic-ref --git-completion-helper
    symbolic-ref --short refs/remotes/origin/HEAD
    """)
cases(": >.git/HEAD.lock", "symbolic-ref HEAD refs/heads/ok")
cases("rm .git/refs/heads/ok; mkdir -p .git/refs/heads/ok/e", "symbolic-ref refs/heads/ok refs/heads/main")
cases("git pack-refs --all; git symbolic-ref refs/heads/ok refs/heads/main", "symbolic-ref -d refs/heads/ok")
cases("git symbolic-ref FOO refs/heads/ok", "symbolic-ref -d FOO")
ALIAS = "git symbolic-ref refs/heads/s refs/heads/ok; git symbolic-ref refs/heads/s2 refs/heads/s"
cases(ALIAS, """
    symbolic-ref refs/heads/s2
    symbolic-ref --no-recurse refs/heads/s2
    branch -f s2 main~1
    branch -d s
    branch -m s z
    """)
cases(ALIAS + "; git symbolic-ref HEAD refs/heads/s2", """
    commit -q --allow-empty -m x
    reset -q --hard HEAD~1
    """)
cases(ALIAS + "; git symbolic-ref HEAD refs/heads/s2; git reset -q --hard HEAD~1", "merge -q --ff-only main")
LOOP = "echo ref: refs/heads/b >.git/refs/heads/a; echo ref: refs/heads/a >.git/refs/heads/b"
cases(LOOP, """
    branch
    branch -f a main
    branch -D a
    update-ref refs/heads/a main
    symbolic-ref refs/heads/a
    symbolic-ref -d refs/heads/a
    log -1 --oneline a
    """)
cases(LOOP + "; git symbolic-ref HEAD refs/heads/a", "commit -q --allow-empty -m x")


def sh(text, cwd, *args):
    p = subprocess.run(["sh", "-f", "-c", text, "sh", *args], cwd=cwd, env=ENV, timeout=100,
                       stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    return p.returncode, p.stdout


def run(selected):
    """Return (setup, command, git, ngit) for every selected case that differs."""
    with tempfile.TemporaryDirectory(prefix="broken-refs-") as top:
        status, out = sh("set -e\n" + SOURCE, top)
        assert status == 0, out

        def one(item):
            number, (setup, command) = item
            seen = []
            for program in ("git", os.path.join(ROOT, "bin", "ngit")):
                # The same path length, so that messages with the path align.
                box = os.path.join(top, "%s%d" % ("g" if program == "git" else "n", number))
                repo = os.path.join(box, "base")
                shutil.copytree(os.path.join(top, "base"), repo, symlinks=True)
                shutil.copytree(os.path.join(top, "origin"), os.path.join(box, "origin"))
                sh(PREFIX + setup, repo)
                code, out = sh(PREFIX + 'eval "\\"\\$1\\" $2"', repo, program, command)
                out = out.replace(box.encode(), b"BOX")
                seen.append((code, out, sh(SHOW, box if not os.path.isdir(repo) else repo)[1]))
                shutil.rmtree(box)
            return seen

        with ThreadPoolExecutor(int(os.environ.get("JOBS", "4"))) as pool:
            results = list(pool.map(one, enumerate(selected)))
    return [(s, c, g, n) for (s, c), (g, n) in zip(selected, results) if g != n]


def main():
    word = sys.argv[1] if len(sys.argv) > 1 else ""
    selected = [c for c in CASES if word in " | ".join(c)]
    failures = run(selected)
    for setup, command, git, ngit in failures:
        print("FAIL %s | %s\n  git  %r\n  ngit %r" % (setup, command, git, ngit))
    print("broken-refs: %d comparisons, %d failures" % (len(selected), len(failures)))
    return 1 if failures or not selected else 0


if __name__ == "__main__":
    sys.exit(main())
