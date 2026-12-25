#!/usr/bin/env python3
"""Compare `git blame` without a revision with ngit where the file is missing,
untracked, staged, a directory, a symbolic link or in an unfinished merge.

usage: blame-worktree.py
"""
import os, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
PATHS = ["same", "edited", "gone", "nope", "new", "addgone", "staged-rm", "rmcached",
         "untracked", "d", "d/f", "d/nope", "udir", "udir/x", "same/x", "todir", "dfile/f",
         "link", "tolink", "newlink", "badlink", "caf\u00e9", "caf\u00e8", "both", "theirs", "bothnew",
         "f2l", "f2l2", "f2lr", "f2l2r", "l2f", "empty"]
FORMS = [[], ["--"], ["-s"], ["--porcelain", "--"], ["--line-porcelain"], ["-L1,1", "--"],
         ["-L9"], ["-L2,"], ["-L9,1"], ["-L,2"], ["-L4,+2"], ["-L4"], ["-w"], ["--end-of-options"], ["HEAD"], ["HEAD", "--"]]


def git(repo, *args, ok=True):
    p = subprocess.run(["git"] + list(args), cwd=repo, env=ENV, capture_output=True)
    assert not ok or p.returncode == 0, (args, p.stderr)


def write(repo, name, text):
    os.makedirs(os.path.dirname(os.path.join(repo, name)) or repo, exist_ok=True)
    with open(os.path.join(repo, name), "w") as f:
        f.write(text)


def build(repo, merging):
    os.mkdir(repo)
    git(repo, "init", "-q", "-b", "main")
    for name in ["same", "edited", "gone", "staged-rm", "rmcached", "d/f", "todir", "dfile/f",
                 "tolink", "caf\u00e9", "both"]:
        write(repo, name, "one\ntwo\nthree\n")
    os.symlink("same", os.path.join(repo, "link"))
    git(repo, "add", ".")
    git(repo, "commit", "-qm", "base")
    # Committed changes between a file and a link, once with the same bytes.
    for name, old, new in [("f2l", "same", "same"), ("f2l2", "a\nb\n", "same")]:
        write(repo, name, old)
        os.symlink("same", os.path.join(repo, name + "r"))
        git(repo, "add", ".")
        git(repo, "commit", "-qm", "before " + name)
        os.remove(os.path.join(repo, name))
        os.symlink(new, os.path.join(repo, name))
        os.remove(os.path.join(repo, name + "r"))
        write(repo, name + "r", "same")
        git(repo, "add", ".")
        git(repo, "commit", "-qm", "after " + name)
    os.symlink("same", os.path.join(repo, "l2f"))
    write(repo, "empty", "")
    git(repo, "add", ".")
    git(repo, "commit", "-qm", "links")
    os.remove(os.path.join(repo, "l2f"))
    write(repo, "l2f", "same")
    if merging:
        git(repo, "commit", "-qam", "link to file")
        git(repo, "switch", "-qc", "side")
        write(repo, "both", "one\nside\nthree\nfour\n")
        write(repo, "theirs", "their\nfile\n")
        write(repo, "bothnew", "x\nside\n")
        git(repo, "add", ".")
        git(repo, "commit", "-qm", "side")
        git(repo, "switch", "-q", "main")
        write(repo, "both", "zero\none\nmain\nthree\n")
        write(repo, "bothnew", "x\nmain\n")
        git(repo, "add", ".")
        git(repo, "commit", "-qm", "main")
        git(repo, "merge", "side", ok=False)
        assert os.path.exists(os.path.join(repo, ".git/MERGE_HEAD"))
    write(repo, "edited", "one\n2\nthree\nfour")
    os.remove(os.path.join(repo, "gone"))
    write(repo, "new", "new\n")
    write(repo, "addgone", "new\n")
    git(repo, "add", "new", "addgone")
    os.remove(os.path.join(repo, "addgone"))
    git(repo, "rm", "-q", "staged-rm")
    git(repo, "rm", "-q", "--cached", "rmcached")
    write(repo, "untracked", "u\n")
    write(repo, "udir/x", "u\n")
    os.remove(os.path.join(repo, "todir"))
    os.mkdir(os.path.join(repo, "todir"))
    shutil.rmtree(os.path.join(repo, "dfile"))
    write(repo, "dfile", "now a file\n")
    os.remove(os.path.join(repo, "tolink"))
    os.symlink("d/f", os.path.join(repo, "tolink"))
    os.symlink("udir", os.path.join(repo, "newlink"))
    os.symlink("nowhere", os.path.join(repo, "badlink"))
    git(repo, "add", "newlink", "badlink")


def run(program, repo, args):
    p = subprocess.run([program, "blame"] + args, cwd=repo, env=ENV, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=100)
    out = re.sub(rb"(Not Committed Yet) \d{4}-\d\d-\d\d \d\d:\d\d:\d\d \+0000", rb"\1 NOW", p.stdout)
    # Only the uncommitted lines carry the clock.
    out = re.sub(rb"((?:author|committer)-time) (?!1700000000)\d+", rb"\1 NOW", out)
    return p.returncode, out, p.stderr


def main():
    top = tempfile.mkdtemp(prefix="blame-worktree.")
    ngit = os.path.join(ROOT, "bin", "ngit")
    failures = 0
    try:
        jobs = []
        for merging in (False, True):
            repo = os.path.join(top, "merge" if merging else "plain")
            build(repo, merging)
            jobs += [(repo, form + [path]) for form in FORMS for path in PATHS]
        run(ngit, jobs[0][0], jobs[0][1])
        with ThreadPoolExecutor(4) as pool:
            for (repo, args), a, b in pool.map(
                    lambda job: (job, run("git", *job), run(ngit, *job)), jobs):
                if a != b:
                    failures += 1
                    if failures <= 25:
                        print("FAIL", os.path.basename(repo), args, "\n  git ", a, "\n  ngit", b)
    finally:
        shutil.rmtree(top)
    print("blame-worktree: %d comparisons, %d failures" % (len(jobs), failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
