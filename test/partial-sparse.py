#!/usr/bin/env python3
"""Everyday work in a clone made with --filter=blob:none --sparse, against git.

Each step runs with git and with ngit in a clone of its own.  Output, status,
work tree, index and refs must agree.  Steps marked EXACT must also fetch
exactly the objects that git fetches: a sparse partial clone is pointless when
files outside the checkout arrive too.  PARTIAL_SPARSE_CONTROL=1 is the
negative control: one side clones everything, and the test must fail.
"""
import os
import shutil
import subprocess
import sys
import tempfile

NGIT = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "bin/ngit")
WORK = tempfile.mkdtemp(prefix="partial-sparse-")
ENV = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
ENV.update(HOME=WORK, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null", GIT_EDITOR=":",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b", GIT_COMMITTER_NAME="a",
           GIT_COMMITTER_EMAIL="a@b", GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000")
NO_FETCH = dict(ENV, GIT_NO_LAZY_FETCH="1")
EXACT = True
STEPS = [
    (EXACT, "clone -q --filter=blob:none --sparse -u @UP @URL ."),
    (EXACT, "config remote.origin.uploadpack @UP"),
    (EXACT, "status"), (EXACT, "sparse-checkout set a"), (EXACT, "ls-files -t"),
    (EXACT, "sparse-checkout add b/y"),
    (False, "log -p -1 -- a"), (False, "merge origin/p"), (False, "merge origin/p origin/q"),
    (False, "checkout -q origin/old"), (False, "checkout main"), (False, "EDIT"),
    (False, "merge --autostash --no-ff origin/q"), (False, "stash"), (False, "stash pop"),
    (False, "reset -q --hard"), (False, "rebase origin/q"), (False, "gc -q"),
    (False, "status --porcelain"), (False, "sparse-checkout disable"), (False, "status"),
    (False, "fsck"),
    (False, "rev-list --objects --missing=print HEAD --filter=tree:2 --filter=blob:none"),
    (False, "push -q origin HEAD:refs/heads/new")]


def run(program, cwd, *args, env=ENV):
    return subprocess.run([program, *args], cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                          capture_output=True, timeout=90)


def git(cwd, *args):
    result = run("git", cwd, *args)
    assert result.returncode == 0, (args, result.stderr)
    return result.stdout


def append(path, text, mode="a"):
    with open(path, mode) as stream:
        stream.write(text)


def make_source(src):
    git(WORK, "init", "-q", "-b", "main", src)
    for version in range(3):
        for directory in ("", "a/", "a/x/", "b/", "b/y/", "c/"):
            os.makedirs(os.path.join(src, directory), exist_ok=True)
            for name in "123":
                if version == 0 or (version + int(name) + len(directory)) % 2:
                    lines = ["%s%s line %d %d\n" % (directory, name, i, version * (i == version * 3))
                             for i in range(12)]
                    append(os.path.join(src, directory, name), "".join(lines), "w")
        git(src, "add", "-A")
        git(src, "commit", "-qm", "v%d" % version)
        if version == 0:
            git(src, "branch", "old")
    for branch, path in (("p", "b/1"), ("q", "c/1")):
        git(src, "checkout", "-q", "-b", branch, "old")
        append(os.path.join(src, path), branch + "\n")
        git(src, "commit", "-qam", branch)
    git(src, "checkout", "-q", "main")
    git(src, "config", "uploadpack.allowFilter", "true")
    git(src, "config", "uploadpack.allowAnySHA1InWant", "true")


def state(repo):
    files = {}
    for directory, names, found in os.walk(repo):
        if ".git" in names:
            names.remove(".git")
        for name in found:
            path = os.path.join(directory, name)
            with open(path, "rb") as stream:
                files[os.path.relpath(path, repo)] = stream.read()
    return (files, run("git", repo, "ls-files", "-s", "-t", env=NO_FETCH).stdout,
            run("git", repo, "for-each-ref", env=NO_FETCH).stdout)


def main():
    control = os.environ.get("PARTIAL_SPARSE_CONTROL") == "1"
    src, failures = os.path.join(WORK, "src"), 0
    make_source(src)
    sides = [(program, os.path.join(WORK, name)) for name, program in (("g", "git"), ("n", NGIT))]
    for _, repo in sides:
        os.mkdir(repo)
    for exact, line in STEPS:
        seen = []
        for program, repo in sides:
            if line == "EDIT":
                append(os.path.join(repo, "a/1"), "mine\n")
                continue
            args = line.replace("@UP", "git-upload-pack").replace("@URL", "file://" + src).split()
            if control and program == NGIT and args[0] == "clone":
                args.remove("--filter=blob:none")
            result = run(program, repo, *args)
            objects = run("git", repo, "cat-file", "--batch-check", "--batch-all-objects",
                          env=NO_FETCH).stdout if exact else None
            seen.append({"status": result.returncode, "state": state(repo), "objects": objects,
                         "stdout": result.stdout.replace(repo.encode(), b"REPO"),
                         "stderr": result.stderr.replace(repo.encode(), b"REPO")})
        if seen and seen[0] != seen[1]:
            failures += 1
            for key in seen[0]:
                if seen[0][key] != seen[1][key]:
                    print("FAIL %s: %s\n  git:  %.400r\n  ngit: %.400r"
                          % (line, key, seen[0][key], seen[1][key]))
    print("partial-sparse: %d steps, %d failures" % (len(STEPS) - 1, failures))
    return 1 if failures else 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    finally:
        shutil.rmtree(WORK, ignore_errors=True)
