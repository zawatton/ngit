#!/usr/bin/env python3
"""Compare NGIT with git while another program holds a lock file.

usage: lock-held.py [NGIT]

Every command runs in two copies of one repository which already holds the
lock.  Exit status, the lock's content and the repository state must agree, so
a runtime that overwrites an existing lock is found.  Set NGIT_NELISP to test
another runtime.
"""
import os
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
NGIT = os.path.abspath(sys.argv[1]) if len(sys.argv) > 1 else os.path.join(HERE, "..", "bin", "ngit")
ENV = dict(os.environ, LC_ALL="C", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@example.com", GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@example.com",
           GIT_COMMITTER_DATE="1700000000 +0000", GIT_EDITOR="true")
CASES = [(lock, command.split()) for lock, commands in {
    "index.lock": ["add new", "add -A", "add --chmod=+x file", "rm --cached file", "rm file",
                   "mv file moved", "commit -qm x", "commit -qam x", "reset -q", "reset -q --hard",
                   "checkout -q side", "switch -q side", "checkout -- file", "restore --staged staged",
                   "stash", "merge -q side", "read-tree HEAD", "update-index --add new",
                   "cherry-pick side", "rebase side", "apply --index ../patch", "apply --3way ../patch",
                   "apply --cached ../patch", "status --short"],
    "HEAD.lock": ["commit -qm x", "checkout -q --detach", "symbolic-ref HEAD refs/heads/side",
                  "update-ref --no-deref HEAD side"],
    "refs/heads/main.lock": ["commit -qm x", "update-ref refs/heads/main side", "reset -q --soft side"],
    "refs/heads/side.lock": ["branch -D side", "branch -f side main", "branch -m side other"],
    "refs/heads/new.lock": ["branch new", "checkout -q -b new", "update-ref refs/heads/new main"],
    "refs/tags/t.lock": ["tag t", "tag -a -m x t"],
    "refs/stash.lock": ["stash"],
    "packed-refs.lock": ["pack-refs --all", "branch -D side", "tag -d packed"],
    "config.lock": ["config a.b c", "config --unset core.bare", "remote add o url", "branch -m side other"],
}.items() for command in commands]


def run(program, args, cwd):
    return subprocess.run([program] + args, cwd=cwd, env=ENV, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=100)


def build(root):
    repo = os.path.join(root, "日本 base")
    os.mkdir(repo)

    def git(*args):
        result = run("git", list(args), repo)
        assert result.returncode == 0, (args, result.stderr)
        return result.stdout

    def write(name, text):
        with open(os.path.join(repo, name), "w") as stream:
            stream.write(text)

    git("init", "-qb", "main")
    write("file", "one\n")
    git("add", "file")
    git("commit", "-qm", "one")
    git("tag", "packed")
    git("pack-refs", "--all")
    git("checkout", "-qb", "side")
    write("other", "side\n")
    git("add", "other")
    git("commit", "-qm", "side")
    with open(os.path.join(root, "patch"), "wb") as stream:
        stream.write(git("diff", "HEAD^", "HEAD"))
    git("checkout", "-q", "main")
    write("two", "two\n")
    git("add", "two")
    git("commit", "-qm", "two")
    write("staged", "staged\n")
    git("add", "staged")
    write("file", "changed\n")
    write("new", "new\n")
    return repo


def state(repo, lock):
    out = []
    for args in (["ls-files", "-s"], ["show-ref", "--head"], ["config", "--local", "--list"]):
        out.append(run("git", args, repo).stdout)
    with open(os.path.join(repo, ".git", "HEAD"), "rb") as stream:
        out.append(stream.read())
    try:
        with open(os.path.join(repo, ".git", lock), "rb") as stream:
            out.append(stream.read())
    except FileNotFoundError:
        out.append(None)
    locks = []
    for folder, _, names in os.walk(os.path.join(repo, ".git")):
        locks += [os.path.relpath(os.path.join(folder, n), repo) for n in names if n.endswith(".lock")]
    tree = {}
    for name in sorted(os.listdir(repo)):
        if name != ".git":
            with open(os.path.join(repo, name), "rb") as stream:
                tree[name] = stream.read()
    return out + [sorted(locks), tree]


def check(root, base, number, case):
    lock, args = case
    results = []
    for side, program in (("git", "git"), ("ngit", NGIT)):
        home = os.path.join(root, "%d-%s" % (number, side))
        os.mkdir(home)
        shutil.copy(os.path.join(root, "patch"), home)
        repo = os.path.join(home, "日本")
        shutil.copytree(base, repo, symlinks=True)
        path = os.path.join(repo, ".git", lock)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "wb") as stream:
            stream.write(b"held\n")
        result = run(program, args, repo)
        results.append((result.returncode, state(repo, lock), result.stderr))
    (code, want, _), (ncode, got, err) = results
    if (code, want) == (ncode, got):
        return None
    where = [i for i, (a, b) in enumerate(zip(want, got)) if a != b]
    return "%s: %s: exit %d/%d state %s %r" % (lock, " ".join(args), code, ncode, where, err[-160:])


def main():
    with tempfile.TemporaryDirectory(prefix="ngit-lock-") as root:
        base = build(root)
        with ThreadPoolExecutor(6) as pool:
            found = list(pool.map(lambda item: check(root, base, *item), enumerate(CASES)))
    bad = [line for line in found if line]
    for line in bad:
        print("DIFF", line)
    print("lock-held: %d cases, %d differ" % (len(CASES), len(bad)))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
