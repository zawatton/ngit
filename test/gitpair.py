"""Run the same steps with git and ngit in twin repositories and compare them."""

import os
import re
import shutil
import subprocess
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
STATE = ("MERGE_HEAD", "MERGE_MSG", "MERGE_MODE", "ORIG_HEAD", "SQUASH_MSG",
         "AUTO_MERGE", "MERGE_AUTOSTASH", "CHERRY_PICK_HEAD", "REBASE_HEAD")

ENV = dict(os.environ,
           LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="A U Thor", GIT_AUTHOR_EMAIL="a@example.com",
           GIT_COMMITTER_NAME="C O Mitter", GIT_COMMITTER_EMAIL="c@example.com",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
           GIT_MERGE_AUTOEDIT="no", GIT_EDITOR="true")


def run(cwd, argv, env=None):
    p = subprocess.run(argv, cwd=cwd, env=env or ENV, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=60)
    return p.returncode, p.stdout, p.stderr


def git(cwd, *args, check=True):
    rc, out, err = run(cwd, ["git"] + list(args))
    if check and rc:
        raise RuntimeError("git %s: %s" % (" ".join(args), err.decode()))
    return out


def write(cwd, path, text):
    full = os.path.join(cwd, path)
    os.makedirs(os.path.dirname(full), exist_ok=True)
    with open(full, "w") as f:
        f.write(text)


def normalize(data, cwd):
    data = data.replace(cwd.encode(), b"<REPO>")
    return re.sub(rb"\.merge_file_[A-Za-z0-9]{6}", b".merge_file_XXXXXX", data)


def snapshot(cwd):
    """Everything a user or git can observe afterwards."""
    out = {}
    for name, args in (("head", ["symbolic-ref", "-q", "HEAD"]),
                       ("refs", ["for-each-ref"]),
                       ("index", ["ls-files", "-s", "-t"]),
                       ("status", ["status", "--porcelain=v1"]),
                       ("reflog", ["log", "-g", "--format=%H %gd %gs", "HEAD"]),
                       ("stash", ["log", "-g", "--format=%H %T %P %gs", "refs/stash"]),
                       ("commit", ["cat-file", "-p", "HEAD"])):
        rc, stdout, _ = run(cwd, ["git"] + args)
        out[name] = (rc, stdout)
    gitdir = os.path.join(cwd, ".git")
    for name in STATE + ("rebase-merge/autostash", "rebase-apply/autostash"):
        path = os.path.join(gitdir, name)
        if os.path.exists(path):
            with open(path, "rb") as f:
                out[name] = normalize(f.read(), cwd)
    out["operation"] = sorted(n for n in os.listdir(gitdir) if n.startswith("rebase"))
    tree = {}
    for base, dirs, files in os.walk(cwd):
        if ".git" in dirs:
            dirs.remove(".git")
        for name in files + [d for d in dirs if os.path.islink(os.path.join(base, d))]:
            path = os.path.join(base, name)
            rel = os.path.relpath(path, cwd)
            if os.path.islink(path):
                tree[rel] = ("link", os.readlink(path))
            else:
                with open(path, "rb") as f:
                    tree[rel] = (os.access(path, os.X_OK), normalize(f.read(), cwd))
    out["worktree"] = tree
    return out


class Pair:
    """Twin copies of the repository SETUP builds."""

    def __init__(self, scratch, label, setup):
        self.label = label
        self.base = tempfile.mkdtemp(prefix="pair-", dir=scratch)
        origin = os.path.join(self.base, "seed")
        os.mkdir(origin)
        git(origin, "init", "-q", "-b", "main")
        setup(origin)
        self.a = os.path.join(self.base, "git")
        self.b = os.path.join(self.base, "ngt")
        shutil.copytree(origin, self.a, symlinks=True)
        shutil.copytree(origin, self.b, symlinks=True)
        for d in (self.a, self.b):
            run(d, ["git", "update-index", "-q", "--refresh"])

    def both(self, do):
        for d in (self.a, self.b):
            do(d)
            run(d, ["git", "update-index", "-q", "--refresh"])

    def check(self, *args, env=None, ngit=None, output=True):
        """Run `git ARGS` with each program and compare the results."""
        e = dict(ENV, **(env or {}))
        ra = run(self.a, ["git"] + list(args), e)
        rb = run(self.b, [ngit or NGIT] + list(args), e)
        problems = []
        if ra[0] != rb[0]:
            problems.append("status %d != %d" % (ra[0], rb[0]))
        if output:
            for i, stream in ((1, "stdout"), (2, "stderr")):
                x, y = normalize(ra[i], self.a), normalize(rb[i], self.b)
                if x != y:
                    problems.append("%s\n  git:  %r\n  ngit: %r" % (stream, x, y))
        sa, sb = snapshot(self.a), snapshot(self.b)
        for key in sorted(set(sa) | set(sb)):
            if sa.get(key) != sb.get(key):
                problems.append("%s\n  git:  %r\n  ngit: %r" % (key, sa.get(key), sb.get(key)))
        rc, out, err = run(self.b, ["git", "fsck", "--no-dangling"])
        if rc:
            problems.append("fsck: %r %r" % (out, err))
        if problems:
            raise AssertionError("%s: git %s (stderr ngit: %r)\n%s" %
                                 (self.label, " ".join(args), rb[2], "\n".join(problems)))
        return rb
