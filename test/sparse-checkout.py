#!/usr/bin/env python3
"""Sparse checkout: compare ngit with git.

Table part: each case runs once with git and once with ngit in fresh copies of
one repository.  Random part: a repository driven by git alone is compared,
step by step, with a twin in which every step runs git or ngit at random.

usage: test/sparse-checkout.py [--seed N] [--rounds N] [--steps N] [--table-only]
"""
import argparse
import os
import random
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.path.join(ROOT, "bin", "ngit")
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x",
           GIT_AUTHOR_DATE="2026-01-01T00:00:00 +0000",
           GIT_COMMITTER_DATE="2026-01-01T00:00:00 +0000")


def run(cwd, argv, stdin=b""):
    p = subprocess.run(argv, cwd=cwd, env=ENV, input=stdin,
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60)
    return p.returncode, p.stdout, p.stderr


def git(cwd, *args):
    status, out, err = run(cwd, ["git", *args])
    if status:
        raise SystemExit("setup failed: git %s: %s" % (" ".join(args), err.decode()))
    return out


def write(repo, path, text):
    full = os.path.join(repo, path)
    os.makedirs(os.path.dirname(full), exist_ok=True)
    with open(full, "w") as f:
        f.write(text)


def work_tree(repo):
    out = []
    for base, dirs, files in os.walk(repo):
        if base == repo and ".git" in dirs:
            dirs.remove(".git")
        dirs.sort()
        rel = os.path.relpath(base, repo)
        if not files and not dirs:
            out.append((rel + "/", ""))
        for name in sorted(files):
            with open(os.path.join(base, name), "rb") as f:
                out.append((os.path.normpath(os.path.join(rel, name)), f.read()))
    return out


def state(repo):
    result = {}
    for name in (".git/info/sparse-checkout", ".git/config.worktree", ".git/config"):
        path = os.path.join(repo, name)
        result[name] = open(path, "rb").read() if os.path.exists(path) else None
    result["files"] = work_tree(repo)
    for label, args in (("index", ["ls-files", "-s", "-t", "--full-name"]),
                        ("status", ["status", "--porcelain"]),
                        ("refs", ["for-each-ref"]),
                        ("head", ["rev-parse", "--symbolic-full-name", "HEAD"])):
        result[label] = run(repo, ["git", *args])[:2]
    return result


def differences(a, b):
    return ["%s:\n  git  %r\n  ngit %r" % (k, a[k], b[k]) for k in a if a[k] != b[k]]


def base_repo(path):
    git(os.path.dirname(path), "init", "-q", "-b", "main", path)
    for name in ("root", "in/a", "in/deep/d", "out/o", "out/sub/s"):
        write(path, name, name + "\n")
    git(path, "add", ".")
    git(path, "commit", "-qm", "one")
    git(path, "branch", "side")
    for name, text in (("out/o", "o2\n"), ("in/a", "a2\n"), ("out/new", "n\n")):
        write(path, name, text)
    git(path, "add", ".")
    git(path, "commit", "-qm", "two")
    git(path, "checkout", "-q", "side")
    write(path, "root", "side\n")
    write(path, "in/z", "z\n")
    git(path, "add", ".")
    git(path, "commit", "-qm", "side")
    git(path, "checkout", "-q", "main")


SET = ["sparse-checkout", "set", "in"]
# (name, git setup commands, files to write afterwards, commands under test)
TABLE = [
    ("set", [], {}, [SET, ["sparse-checkout", "list"], ["status"], ["ls-files", "-t"]]),
    ("set-add-disable", [], {}, [SET, ["sparse-checkout", "add", "out/sub"],
                                 ["sparse-checkout", "list"], ["sparse-checkout", "disable"]]),
    ("no-cone", [], {}, [["sparse-checkout", "set", "--no-cone", "/in/", "!/in/deep/"],
                         ["sparse-checkout", "list"]]),
    ("dirty-untracked", [], {"in/deep/d": "m\n", "out/u": "u\n"},
     [["sparse-checkout", "set", "out"], ["sparse-checkout", "set", "nothing"]]),
    ("errors", [], {}, [["sparse-checkout", "list"], ["sparse-checkout", "add", "in"],
                        ["sparse-checkout", "reapply"], ["sparse-checkout", "set", "root"],
                        ["sparse-checkout", "set", "/in"], ["sparse-checkout", "set", "i*"]]),
    ("switch", [SET], {}, [["switch", "side"], ["switch", "main"]]),
    ("reset", [SET], {}, [["reset", "--hard", "side"], ["reset", "--keep", "main"],
                          ["reset", "side"]]),
    ("merge", [SET], {}, [["merge", "side"]]),
    ("rebase", [SET, ["checkout", "-q", "side"]], {}, [["rebase", "main"]]),
    ("pick-revert", [SET], {}, [["cherry-pick", "side"], ["revert", "--no-edit", "HEAD~1"]]),
    ("read-tree", [SET], {}, [["read-tree", "-m", "-u", "HEAD", "side"]]),
    ("stash", [SET], {"in/a": "m\n"}, [["stash"], ["stash", "pop"], ["status"]]),
    ("add", [SET], {"out/o": "x\n", "out/q": "q\n"},
     [["add", "out/o"], ["add", "."], ["add", "--sparse", "out/o"]]),
    ("rm-mv", [SET], {}, [["rm", "out/o"], ["mv", "in/a", "out/a"], ["mv", "out/o", "in/o"],
                          ["rm", "--sparse", "out/o"]]),
    ("checkout-index", [SET], {}, [["checkout-index", "-f", "out/o"], ["checkout-index", "-a"]]),
    ("ls-files", [SET], {"in/a": "m\n"}, [["ls-files", "-t", "-m", "-d", "-c"],
                                          ["ls-files", "-v", "--sparse"]]),
    # An untracked file where a directory belongs must survive.
    ("blocked-directory", [SET], {"out": "mine\n"}, [["sparse-checkout", "disable"]]),
    ("untracked-outside", [["checkout", "-q", "side"], ["mv", "in/z", "in/new2"],
                           ["commit", "-qm", "n"], ["checkout", "-q", "main"], SET],
     {"out/keep": "mine\n"}, [["switch", "side"], ["reset", "--hard", "main"]]),
    ("sparse-index", [["sparse-checkout", "set", "--sparse-index", "in"],
                      ["config", "advice.sparseIndexExpanded", "false"]],
     {}, [["ls-files", "-s", "-t"], ["switch", "side"], ["switch", "main"],
          ["sparse-checkout", "disable"]]),
]


def table(tmp):
    failures = 0
    base = os.path.join(tmp, "base")
    base_repo(base)
    for name, setup, files, commands in TABLE:
        twins = []
        for side in ("g", "n"):
            repo = os.path.join(tmp, "%s-%s" % (side, name))
            shutil.copytree(base, repo, symlinks=True)
            git(repo, "update-index", "-q", "--refresh")
            for args in setup:
                git(repo, *args)
            for path, text in files.items():
                write(repo, path, text)
            twins.append(repo)
        for args in commands:
            a = run(twins[0], ["git", *args])
            b = run(twins[1], [NGIT, *args])
            diff = [] if a == b else ["output:\n  git  %r\n  ngit %r" % (a, b)]
            diff += differences(state(twins[0]), state(twins[1]))
            if diff:
                failures += 1
                print("FAIL table %s: %s\n%s" % (name, " ".join(args), "\n".join(diff)))
                break
    # Negative control: ngit told that the checkout is not sparse must differ.
    twins = []
    for side in ("g", "n"):
        repo = os.path.join(tmp, side + "-control")
        shutil.copytree(base, repo, symlinks=True)
        git(repo, "update-index", "-q", "--refresh")
        git(repo, *SET)
        twins.append(repo)
    run(twins[0], ["git", "switch", "side"])
    run(twins[1], [NGIT, "-c", "core.sparseCheckout=false", "switch", "side"])
    if not differences(state(twins[0]), state(twins[1])):
        failures += 1
        print("FAIL negative control: a broken sparse checkout went unnoticed")
    print("table: %d cases, %d failures" % (len(TABLE) + 1, failures))
    return failures


# Data safety: every kind of file Git might have to keep, before each command.
# Outside the cone "in": modified tracked files, untracked and ignored files
# beside tracked ones and in directories of their own, and an untracked file
# where the other branch adds a tracked one.
AT_RISK = {
    "modified": {"out/o": "edited\n"},
    "untracked": {"out/u": "u\n", "new/u": "u\n", "out/new2": "mine\n"},
    "ignored": {"out/i.ign": "i\n", "out/sub/i.ign": "i\n", "new/i.ign": "i\n"},
    "all": {"out/o": "edited\n", "out/u": "u\n", "out/sub/i.ign": "i\n",
            "out/new2": "mine\n", "in/a": "edited\n"},
}
# (name, whether the checkout is sparse before the files appear, command)
RISKY = [
    ("set", False, SET),
    ("add", True, ["sparse-checkout", "add", "out"]),
    ("reapply", True, ["sparse-checkout", "reapply"]),
    ("disable", True, ["sparse-checkout", "disable"]),
    ("switch", True, ["switch", "other"]),
    ("reset-hard", True, ["reset", "--hard", "other"]),
    ("merge", True, ["merge", "--no-edit", "other"]),
    ("stash", True, ["stash", "push"]),
    ("stash-u", True, ["stash", "push", "-u"]),
    ("checkout-force", True, ["checkout", "-f", "other"]),
]


def safety(tmp):
    failures = 0
    base = os.path.join(tmp, "safety-base")
    base_repo(base)
    with open(os.path.join(base, ".git", "info", "exclude"), "a") as f:
        f.write("*.ign\n")
    git(base, "checkout", "-q", "-b", "other", "side")
    write(base, "out/new2", "theirs\n")
    write(base, "out/o", "other\n")
    git(base, "add", ".")
    git(base, "commit", "-qm", "other")
    git(base, "checkout", "-q", "main")
    number = 0
    for name, sparse, command in RISKY:
        for kind, files in AT_RISK.items():
            number += 1
            twins = []
            for side in "gn":
                repo = os.path.join(tmp, "s%d-%s" % (number, side))
                shutil.copytree(base, repo, symlinks=True)
                git(repo, "update-index", "-q", "--refresh")
                if sparse:
                    git(repo, *SET)
                for path, text in files.items():
                    write(repo, path, text)
                twins.append(repo)
            a = run(twins[0], ["git", *command])
            b = run(twins[1], [NGIT, *command])
            kept, got = dict(work_tree(twins[0])), dict(work_tree(twins[1]))
            # Losing what Git keeps is the failure that matters; report it apart.
            lost = [p for p, data in files.items()
                    if kept.get(p) == data.encode() and got.get(p) != data.encode()]
            diff = differences(state(twins[0]), state(twins[1]))
            if a[0] != b[0]:
                diff.append("status:\n  git  %r\n  ngit %r" % (a, b))
            if lost or diff:
                failures += 1
                print("FAIL safety %s/%s%s\n%s" % (name, kind,
                                                  " LOST %s" % lost if lost else "",
                                                  "\n".join(diff)))
    print("safety: %d cases, %d failures" % (number, failures))
    return failures


DIRS = ["", "a/", "a/b/", "a/b/c/", "d/", "d/e/", "f/"]


def random_repo(rng, path):
    git(os.path.dirname(path), "init", "-q", "-b", "main", path)
    names = [d + "f%d" % i for d in DIRS for i in range(2) if rng.random() < 0.7] + ["top"]
    for name in names:
        write(path, name, name + "\n")
    git(path, "add", ".")
    git(path, "commit", "-qm", "base")
    for branch in ("b1", "b2"):
        git(path, "checkout", "-q", "-b", branch, "main")
        for name in rng.sample(names, max(1, len(names) // 3)):
            write(path, name, "%s %s\n" % (name, branch))
        write(path, rng.choice(DIRS) + "new-" + branch, branch + "\n")
        git(path, "add", ".")
        git(path, "commit", "-qm", branch)
    git(path, "checkout", "-q", "main")
    return names


def random_step(rng, repo, names):
    """Return (files to write, argv without the program)."""
    dirs = [d.rstrip("/") for d in DIRS if d]
    pick = lambda: rng.sample(dirs, rng.randint(1, 2))
    kind = rng.choice(["set", "set", "add", "nocone", "reapply", "disable", "switch", "switch",
                       "reset", "merge", "commit", "edit-add", "untracked", "restore",
                       "stash", "status", "rm"])
    if kind == "set":
        return {}, ["sparse-checkout", "set", "--cone", *pick()]
    if kind == "add":
        return {}, ["sparse-checkout", "add", *pick()]
    if kind == "nocone":
        pool = ["/*", "!/*/", "a/", "!a/b/", "/d/e/", "f1", "!/top", "/a/**/f0", "b/", "!f0"]
        return {}, ["sparse-checkout", "set", "--no-cone", *rng.sample(pool, rng.randint(1, 4))]
    if kind in ("reapply", "disable"):
        return {}, ["sparse-checkout", kind]
    if kind == "switch":
        return {}, ["switch", rng.choice(["main", "b1", "b2"])]
    if kind == "reset":
        return {}, ["reset", rng.choice(["--hard", "--mixed", "--keep", "--merge"]),
                    rng.choice(["main", "b1", "b2", "HEAD"])]
    if kind == "merge":
        return {}, ["merge", "--no-edit", rng.choice(["b1", "b2"])]
    present = [n for n in names if os.path.isfile(os.path.join(repo, n))]
    if kind == "commit":
        files = {rng.choice(present): "c%d\n" % rng.randrange(99)} if present else {}
        return files, ["commit", "-a", "-m", "c"]
    if kind == "edit-add":
        name = rng.choice(names)
        return {name: "e%d\n" % rng.randrange(99)}, ["add", name]
    if kind == "untracked":
        return {rng.choice(DIRS) + "u%d" % rng.randrange(3): "u\n"}, ["status"]
    if kind == "restore":
        return {}, ["checkout", "--", "."]
    if kind == "stash":
        return {}, ["stash", rng.choice(["push", "pop"])]
    if kind == "rm":
        return {}, ["rm", "-q", rng.choice(names)]
    return {}, ["status"]


def randomised(tmp, seed, rounds, steps):
    failures = compared = 0
    for number in range(rounds):
        rng = random.Random(seed * 1000 + number)
        twins = [os.path.join(tmp, "r%d-%s" % (number, s)) for s in "gn"]
        names = random_repo(rng, twins[0])
        shutil.copytree(twins[0], twins[1], symlinks=True)
        history = []
        for _ in range(steps):
            files, args = random_step(rng, twins[0], names)
            program = NGIT if rng.random() < 0.7 else "git"
            results = []
            for repo, prog in zip(twins, ("git", program)):
                git(repo, "update-index", "-q", "--unmerged", "--refresh")\
                    if not run(repo, ["git", "ls-files", "-u"])[1] else None
                for path, text in files.items():
                    # A directory can stand where the file belongs.
                    if not os.path.isdir(os.path.join(repo, path)):
                        write(repo, path, text)
                results.append(run(repo, [prog, *args]))
            history.append("%s %s" % (os.path.basename(program), " ".join(args)))
            compared += 1
            diff = differences(state(twins[0]), state(twins[1]))
            if results[0][0] != results[1][0]:
                diff.append("status:\n  git  %r\n  ngit %r" % (results[0], results[1]))
            if diff:
                failures += 1
                print("FAIL random seed %d round %d after:\n  %s\n%s"
                      % (seed, number, "\n  ".join(history), "\n".join(diff)))
                break
            if run(twins[1], ["git", "ls-files", "-u"])[1]:
                break           # a conflicted merge ends the round
        status, out, err = run(twins[1], ["git", "fsck", "--no-progress"])
        if status:
            failures += 1
            print("FAIL random round %d: fsck: %s" % (number, err.decode()))
    print("random: %d rounds, %d steps, %d failures" % (rounds, compared, failures))
    return failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--seed", type=int, default=1)
    parser.add_argument("--rounds", type=int, default=5)
    parser.add_argument("--steps", type=int, default=16)
    parser.add_argument("--table-only", action="store_true")
    parser.add_argument("--random-only", action="store_true")
    parser.add_argument("--safety-only", action="store_true")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as tmp:
        failures = 0
        if not (args.random_only or args.safety_only):
            failures += table(tmp)
        if not (args.random_only or args.table_only):
            failures += safety(tmp)
        if not (args.table_only or args.safety_only):
            failures += randomised(tmp, args.seed, args.rounds, args.steps)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
