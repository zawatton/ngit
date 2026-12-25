#!/usr/bin/env python3
"""Merges with several heads, compared with git.  Seed: NGIT_OCTOPUS_SEED."""

import os
import random
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from gitpair import NGIT, Pair, git, run, write  # noqa: E402

EMPTY = False


def commit(d, msg):
    git(d, "add", "-A")
    git(d, "commit", "-q", "-m", msg)


def branch(d, name, edit, base="main"):
    git(d, "checkout", "-q", "-b", name, base)
    edit(d)
    commit(d, "on " + name)
    git(d, "checkout", "-q", "main")


def standard(d):
    write(d, "f", "1\n2\n3\n4\n5\n6\n7\n8\n")
    write(d, "keep", "k\n")
    write(d, "dir/g", "g\n")
    commit(d, "base")
    for n in "abc":
        branch(d, n, lambda d, n=n: write(d, n + ".txt", n + "\n"))
    branch(d, "top", lambda d: write(d, "f", "top\n2\n3\n4\n5\n6\n7\n8\n"))
    branch(d, "bottom", lambda d: write(d, "f", "1\n2\n3\n4\n5\n6\n7\nbottom\n"))
    branch(d, "p", lambda d: (write(d, "f", "1\np\n3\n4\n5\n6\n7\n8\n"), write(d, "same", "p\n"),
                              write(d, "keep", "k2\n")))
    branch(d, "q", lambda d: (write(d, "f", "1\nq\n3\n4\n5\n6\n7\n8\n"), write(d, "same", "q\n"),
                              os.remove(os.path.join(d, "keep"))))
    branch(d, "x", lambda d: os.chmod(os.path.join(d, "keep"), 0o755))
    branch(d, "rm", lambda d: os.remove(os.path.join(d, "dir/g")))
    branch(d, "over", lambda d: write(d, "a2.txt", "2\n"), base="a")
    git(d, "tag", "v1", "b")
    git(d, "update-ref", "refs/remotes/origin/r", "c")
    write(d, "m.txt", "m\n")
    commit(d, "main")


SCENARIOS = [
    [["merge", "a", "b", "c"], ["log", "--format=%P %s", "-3"]],
    [["merge", "--stat", "--log", "v1", "origin/r", "a"]],
    [["merge", "--no-commit", "--log=1", "c", "main~1", "a", "over"], ["commit", "--no-edit"]],
    [["merge", "--no-ff", "--no-commit", "a", "b"], ["merge", "--abort"]],
    [["merge", "--no-commit", "a", "b"], ["merge", "--continue"]],
    [["merge", "--no-commit", "a", "b"], ["merge", "--quit"]],
    [["merge", "--squash", "a", "b"], ["commit", "--no-edit"]],
    [["merge", "--signoff", "-m", "one", "-m", "two", "a", "b"]],
    [["merge", "-q", "--into-name", "other", "a", "b"]],
    [["merge", "a", "over", "a", "main~1"]],
    [["merge", "main~1", "main"]],
    [["merge", "--ff-only", "a", "b"]],
    [["merge", "--ff-only", "a", "over"]],
    [["merge", "-s", "octopus", "a", "b"]],
    [["merge", "-s", "ours", "a", "b"]],
    [["merge", "--strategy=ours", "a"]],
    [["merge", "-s", "ort", "a"]],
    [["merge", "-s", "recursive", "a", "b"]],
    [["merge", "-sort", "a", "b"]],
    [["merge", "-s", "resolve", "a", "b"]],
    [["merge", "-s", "bogus", "a", "b"]],
    [["merge", "top", "bottom", "a"]],
    [["merge", "a", "p", "q"], ["commit", "--no-edit"]],
    [["merge", "a", "p", "q"], ["merge", "--abort"]],
    [["merge", "--squash", "p", "q"]],
    [["merge", "p", "q", "a"]],
    [["merge", "a", "x", "rm"]],
    [["merge", "rm", "x", "q"]],
]


BAD = []


def fixed(scratch):
    for n, steps in enumerate(SCENARIOS):
        pair = Pair(scratch, "scenario %d" % n, standard)
        try:
            for args in steps:
                pair.check(*args)
        except AssertionError as error:
            BAD.append(str(error))
    # Another starting point: HEAD contained in a merged head.
    for args in (["merge", "a", "b"], ["merge", "--no-ff", "a", "b"],
                 ["merge", "--no-commit", "over", "b"]):
        pair = Pair(scratch, "behind " + " ".join(args), standard)
        pair.both(lambda d: git(d, "checkout", "-q", "-b", "behind", "main~1"))
        pair.check(*args)
        if "--no-commit" in args:
            pair.check("commit", "--no-edit")
    # Unborn branch.
    pair = Pair(scratch, "unborn", standard)
    pair.both(lambda d: (git(d, "checkout", "-q", "--orphan", "u"), git(d, "rm", "-rqf", ".")))
    pair.check("merge", "a", "b")


def dirty(scratch):
    def case(label, prepare, *args):
        pair = Pair(scratch, label, standard)
        pair.both(prepare)
        try:
            pair.check(*args)
        except AssertionError as error:
            BAD.append(str(error))

    case("staged", lambda d: (write(d, "z", "z\n"), git(d, "add", "z")), "merge", "a", "b")
    case("staged-ours", lambda d: (write(d, "z", "z\n"), git(d, "add", "z")),
         "merge", "-s", "ours", "a", "b")
    case("untracked", lambda d: write(d, "b.txt", "mine\n"), "merge", "a", "b")
    case("unstaged", lambda d: write(d, "f", "mine\n"), "merge", "a", "top")
    case("unrelated-edit", lambda d: write(d, "m.txt", "mine\n"), "merge", "a", "b")
    case("unrelated-edit-fail", lambda d: write(d, "keep", "mine\n"), "merge", "a", "q", "c")
    case("mergehead", lambda d: run(d, ["git", "merge", "--no-commit", "a", "b"]), "merge", "c", "p")


def pulls(scratch):
    """pull with several branches, from the repository itself."""
    def setup(d):
        standard(d)
        git(d, "remote", "add", "origin", ".")

    cases = [["pull", "origin", "a", "b"], ["pull", "--no-rebase", "origin", "a", "b"],
             ["pull", "--no-rebase", "origin", "a", "p", "q"], ["pull", "--ff-only", "origin", "a", "b"],
             ["pull", "--rebase", "origin", "a", "b"], ["pull", "--no-rebase", "origin", "a", "main"],
             ["pull", "--no-ff", "origin", "a", "over", "v1"]]
    for n, args in enumerate(cases):
        pair = Pair(scratch, "pull %d" % n, setup)
        try:
            pair.check(*args)
        except AssertionError as error:
            BAD.append(str(error))
    for label, prepare in (("unborn", lambda d: (git(d, "checkout", "-q", "--orphan", "u"),
                                                 git(d, "rm", "-rqf", "."))),
                           ("behind", lambda d: git(d, "reset", "-q", "--hard", "HEAD~1"))):
        pair = Pair(scratch, "pull " + label, setup)
        pair.both(prepare)
        try:
            pair.check("pull", "--no-rebase", "origin", "a", "b")
        except AssertionError as error:
            BAD.append(str(error))


def fetch_head(scratch):
    def setup(d):
        standard(d)
        git(d, "remote", "add", "origin", ".")

    for n, flags in enumerate(([], ["--log"], ["--no-commit", "--log"])):
        for heads in (["a", "p"], ["a", "main"], ["a", "over", "v1"]):
            pair = Pair(scratch, "FETCH_HEAD %d %s" % (n, heads), setup)
            pair.both(lambda d: git(d, "fetch", "-q", "origin", *heads))
            try:
                pair.check("merge", *flags, "FETCH_HEAD")
            except AssertionError as error:
                BAD.append(str(error))


def history(rng, d):
    names = ["f%d" % i for i in range(5)]
    for name in names:
        write(d, name, "".join("%s %d\n" % (name, i) for i in range(12)))
    commit(d, "base")
    heads = []
    for k in range(rng.randint(2, 4)):
        def edit(d, k=k):
            for _ in range(rng.randint(1, 3)):
                name = rng.choice(names + ["n%d" % rng.randint(0, 3)])
                path = os.path.join(d, name)
                kind = rng.choice(["edit", "edit", "edit", "delete", "mode", "new"])
                if not os.path.exists(path) or kind == "new":
                    write(d, name, "new %d\n" % rng.randint(0, 1))
                elif kind == "delete":
                    os.remove(path)
                elif kind == "mode":
                    os.chmod(path, 0o755)
                else:
                    with open(path) as f:
                        lines = f.readlines()
                    lines[rng.randrange(len(lines))] = "h%d %d\n" % (k, rng.randint(0, 3))
                    write(d, name, "".join(lines))
            write(d, "own%d" % k, "x\n")
        base = rng.choice(["main"] + heads)
        branch(d, "h%d" % k, edit, base=base)
        heads.append("h%d" % k)
    if rng.random() < 0.7:
        write(d, "main.txt", "main\n")
        commit(d, "main moves")
    # With the empty blob around git merges added files instead of failing.
    run(d, ["git", "hash-object", "-w", "/dev/null"])


def randomised(scratch, seed, count):
    for n in range(count):
        rng = random.Random(seed * 1000 + n)
        state = rng.getstate()

        def setup(d):
            rng.setstate(state)
            history(rng, d)

        pair = Pair(scratch, "random %d seed %d" % (n, seed), setup)
        heads = git(pair.a, "for-each-ref", "--format=%(refname:short)", "refs/heads/h*").decode().split()
        rng.shuffle(heads)
        flags = rng.choice([[], [], ["--no-ff"], ["--no-commit"], ["--squash"], ["--log"]])
        pair.check("merge", *flags, *heads)


def control(scratch):
    """The comparison must notice a merge that differs."""
    wrong = os.path.join(scratch, "wrong-ngit")
    with open(wrong, "w") as f:
        f.write('#!/bin/sh\nexec "%s" "$@" -m broken\n' % NGIT)
    os.chmod(wrong, 0o755)
    pair = Pair(scratch, "control", standard)
    try:
        pair.check("merge", "a", "b", ngit=wrong)
    except AssertionError:
        return
    raise SystemExit("negative control: a different merge message went unnoticed")


def main():
    seed = int(os.environ.get("NGIT_OCTOPUS_SEED", "1"))
    parts = sys.argv[1:] or ["fixed", "dirty", "pulls", "random", "control"]
    failures = []
    with tempfile.TemporaryDirectory(prefix="octopus-") as scratch:
        for part in parts:
            try:
                if part == "random":
                    randomised(scratch, seed, int(os.environ.get("NGIT_OCTOPUS_COUNT", "8")))
                elif part == "fixed":
                    fixed(scratch)
                elif part == "pulls":
                    pulls(scratch)
                    fetch_head(scratch)
                elif part == "dirty":
                    dirty(scratch)
                else:
                    control(scratch)
                print("ok", part)
            except AssertionError as error:
                print("FAIL", part, error)
                failures.append(part)
    for message in BAD:
        print("FAIL", message[:900])
    return 1 if failures or BAD else 0


if __name__ == "__main__":
    sys.exit(main())
