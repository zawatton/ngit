#!/usr/bin/env python3
"""--autostash for merge, rebase and pull, compared with git.  Seed: NGIT_AUTOSTASH_SEED."""

import os
import random
import stat
import subprocess
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from gitpair import ENV, NGIT, Pair, git, run, write  # noqa: E402

BAD = []


def commit(d, msg):
    git(d, "add", "-A")
    git(d, "commit", "-q", "-m", msg)


def setup(d):
    write(d, "f", "1\n2\n3\n")
    write(d, "u", "u\n")
    write(d, "s", "s\n")
    write(d, "dir/t", "t\n")
    commit(d, "base")
    for name, path, text, base in (("side", "side", "side\n", "main"),
                                   ("conf", "f", "conf\n2\n3\n", "main"),
                                   ("ahead", "a", "a\n", "main")):
        git(d, "checkout", "-q", "-b", name, base)
        write(d, path, text)
        commit(d, name)
        git(d, "checkout", "-q", "main")
    write(d, "f", "main\n2\n3\n")
    commit(d, "main")
    git(d, "remote", "add", "origin", ".")


def dirty(d):
    write(d, "u", "u\ndirty\n")
    write(d, "s", "s\nstaged\n")
    git(d, "add", "s")
    write(d, "untracked", "new\n")


def behind(d):
    git(d, "reset", "-q", "--hard", "HEAD~1")


def hook(d):
    path = os.path.join(d, ".git", "hooks", "pre-rebase")
    write(d, ".git/hooks/pre-rebase", "#!/bin/sh\nexit 1\n")
    os.chmod(path, 0o755)


def resolve(d):
    write(d, "f", "resolved\n2\n3\n")
    git(d, "add", "f")


def scenario(scratch, label, prepare, steps):
    pair = Pair(scratch, label, setup)
    for step in prepare:
        pair.both(step)
    try:
        for step in steps:
            if callable(step):
                pair.both(step)
            else:
                pair.check(*step)
    except AssertionError as error:
        BAD.append(str(error))


M = ["merge", "--autostash"]
R = ["rebase", "--autostash"]
CONFLICT = M + ["conf"]
STOP = R + ["conf"]

MERGE = [
    ("ff", [behind, dirty], [M + ["ahead"]]),
    ("true", [dirty], [M + ["side"]]),
    ("quiet-noff", [dirty], [["merge", "-q", "--autostash", "--no-ff", "ahead"]]),
    ("octopus", [dirty], [M + ["side", "ahead"]]),
    ("octopus-conflict", [dirty], [M + ["side", "conf"], ["merge", "--abort"]]),
    ("ours", [dirty], [M + ["-s", "ours", "side"]]),
    ("up-to-date", [dirty], [M + ["main~1"]]),
    ("ff-only", [dirty], [M + ["--ff-only", "side"]]),
    ("no-such", [dirty], [M + ["nosuch"]]),
    ("clean", [], [M + ["side"]]),
    ("untracked-only", [lambda d: write(d, "new", "x\n")], [M + ["side"]]),
    ("config", [dirty], [["-c", "merge.autoStash=true", "merge", "side"]]),
    ("no-autostash", [dirty], [["-c", "merge.autoStash=true", "merge", "--no-autostash", "side"]]),
    ("deleted", [lambda d: (os.remove(os.path.join(d, "u")), git(d, "rm", "-q", "dir/t"))],
     [M + ["side"]]),
    ("cached-removal", [lambda d: (git(d, "rm", "-q", "--cached", "u"), write(d, "u", "kept\n"))],
     [M + ["side"]]),
    ("detached", [lambda d: git(d, "checkout", "-q", "--detach"), dirty], [M + ["side"]]),
    ("apply-conflict", [behind, lambda d: (write(d, "a", "mine\n"), git(d, "add", "a"))],
     [M + ["ahead"]]),
    ("untracked-blocks-ort", [dirty, lambda d: write(d, "side", "mine\n")], [M + ["side"]]),
    ("untracked-blocks-ff", [behind, dirty, lambda d: write(d, "a", "mine\n")], [M + ["ahead"]]),
    ("no-commit", [dirty], [M + ["--no-commit", "side"], ["status"], ["commit", "-m", "x"]]),
    ("no-commit-continue", [dirty], [M + ["--no-commit", "side"], ["merge", "--continue"]]),
    ("squash", [dirty], [M + ["--squash", "side"], ["status"], ["commit", "-m", "x"]]),
    ("squash-ff", [behind, dirty], [M + ["--squash", "ahead"], ["commit", "-m", "x"]]),
    ("squash-twice", [dirty], [M + ["--squash", "side"], M + ["ahead"]]),
    ("conflict-commit", [dirty], [CONFLICT, ["status"], resolve, ["commit", "--no-edit"]]),
    ("abort", [dirty], [CONFLICT, ["merge", "--abort"]]),
    ("quit", [dirty], [CONFLICT, ["merge", "--quit"]]),
    ("reset-hard", [dirty], [CONFLICT, ["reset", "--hard"]]),
    ("reset", [dirty], [CONFLICT, ["reset"]]),
    ("reset-merge", [dirty], [CONFLICT, ["reset", "--merge"]]),
    ("checkout-f", [dirty], [CONFLICT, ["checkout", "-f", "side"]]),
    ("checkout", [dirty], [M + ["--no-commit", "side"], ["checkout", "side"]]),
    ("stash-push", [dirty], [M + ["--no-commit", "side"],
                             lambda d: write(d, "u", "again\n"), ["stash", "push"]]),
]

REBASE = [
    ("pick", [dirty], [R + ["side"]]),
    ("up-to-date", [dirty], [R + ["main~1"]]),
    ("ff", [behind, dirty], [R + ["ahead"]]),
    ("branch", [lambda d: git(d, "checkout", "-q", "side"), dirty], [R + ["main", "side"]]),
    ("detached", [lambda d: git(d, "checkout", "-q", "--detach"), dirty], [R + ["side"]]),
    ("config", [dirty], [["-c", "rebase.autoStash=true", "rebase", "side"]]),
    ("no-autostash", [dirty], [R + ["--no-autostash", "side"]]),
    ("clean", [], [R + ["side"]]),
    ("no-such", [dirty], [R + ["nosuch"]]),
    ("hook", [dirty, hook], [STOP]),
    ("untracked-blocks", [dirty, lambda d: write(d, "side", "mine\n")], [R + ["side"]]),
    ("apply-conflict", [lambda d: write(d, "f", "main\n2\n3\nmine\n")],
     [["rebase", "--autostash", "--onto", "conf", "main~1", "main"]]),
    ("abort", [dirty], [STOP, ["status"], ["rebase", "--abort"]]),
    ("quit", [dirty], [STOP, ["rebase", "--quit"]]),
    ("skip", [dirty], [STOP, ["rebase", "--skip"]]),
    ("continue", [dirty], [STOP, resolve, ["rebase", "--continue"]]),
    ("reset-during", [dirty], [STOP, ["reset", "--hard"], ["rebase", "--abort"]]),
]

PULL = [
    ("merge", [dirty], [["pull", "--no-rebase", "--autostash", "origin", "side"]]),
    ("merge-ff", [behind, dirty], [["pull", "--autostash", "origin", "ahead"]]),
    ("merge-conflict", [dirty], [["pull", "--no-rebase", "--autostash", "origin", "conf"],
                                 ["merge", "--abort"]]),
    ("merge-config", [dirty], [["-c", "merge.autoStash=true", "pull", "--no-rebase",
                                "origin", "side"]]),
    ("octopus", [dirty], [["pull", "--no-rebase", "--autostash", "origin", "side", "ahead"]]),
    ("rebase", [dirty], [["pull", "--rebase", "--autostash", "origin", "side"]]),
    ("rebase-ff", [behind, dirty], [["pull", "--rebase", "--autostash", "origin", "ahead"]]),
    ("rebase-conflict", [dirty], [["pull", "--rebase", "--autostash", "origin", "conf"],
                                  ["rebase", "--abort"]]),
    ("rebase-config", [dirty], [["-c", "rebase.autoStash=true", "pull", "--rebase",
                                 "origin", "side"]]),
]


def tables(scratch, names):
    for name in names:
        for label, prepare, steps in {"merge": MERGE, "rebase": REBASE, "pull": PULL}[name]:
            scenario(scratch, name + " " + label, prepare, steps)


def preserved(repo, wanted):
    """Every (path, text) of WANTED is in the work tree or a reachable stash."""
    roots = []
    for rev in ("MERGE_AUTOSTASH", "refs/stash"):
        rc, out, _ = run(repo, ["git", "rev-parse", "-q", "--verify", rev])
        if rc == 0:
            roots.append(out.decode().strip())
    for name in ("rebase-merge/autostash",):
        path = os.path.join(repo, ".git", name)
        if os.path.exists(path):
            with open(path) as f:
                roots.append(f.read().strip())
    for path, text in wanted:
        full = os.path.join(repo, path)
        if os.path.exists(full):
            with open(full) as f:
                if text in f.read():
                    continue
        if not any(run(repo, ["git", "show", "%s:%s" % (root, path)])[1].decode().count(text)
                   for root in roots):
            raise AssertionError("lost %s=%r (roots %s)" % (path, text, roots))


def lock(name):
    return lambda d: write(d, ".git/" + name, "")


def readonly(name):
    return lambda d: os.chmod(os.path.join(d, name), stat.S_IRUSR | stat.S_IXUSR)


def injections(scratch):
    """Make each step fail: nothing the user wrote may disappear."""
    faults = [("index-lock", lock("index.lock")),
              ("autostash-lock", lock("MERGE_AUTOSTASH.lock")),
              ("orig-head-lock", lock("ORIG_HEAD.lock")),
              ("head-lock", lock("refs/heads/main.lock")),
              ("stash-lock", lock("refs/stash.lock")),
              ("readonly-objects", readonly(".git/objects")),
              ("readonly-dir", readonly("dir")),
              ("readonly-gitdir", readonly(".git")),
              ("rebase-dir", lambda d: write(d, ".git/rebase-merge", "in the way\n")),
              ("untracked", lambda d: (write(d, "side", "mine\n"), write(d, "a", "mine\n")))]
    commands = [M + ["side"], M + ["conf"], R + ["side"], R + ["conf"],
                ["merge", "--autostash", "ahead"]]
    wanted = [("u", "dirty"), ("s", "staged"), ("untracked", "new"), ("dir/t", "changed")]
    for fault, inject in faults:
        for n, args in enumerate(commands):
            label = "inject %s %s" % (fault, " ".join(args))
            pair = Pair(scratch, label, setup)
            repo = pair.b
            if n == 4:
                behind(repo)
            dirty(repo)
            write(repo, "dir/t", "t\nchanged\n")
            inject(repo)
            try:
                run(repo, [NGIT] + args)
                for name in (".git", ".git/objects", "dir"):
                    os.chmod(os.path.join(repo, name), 0o755)
                preserved(repo, wanted)
            except AssertionError as error:
                BAD.append(label + ": " + str(error))
            finally:
                for name in (".git", ".git/objects", "dir"):
                    if os.path.isdir(os.path.join(repo, name)):
                        os.chmod(os.path.join(repo, name), 0o755)


def locked_stash(scratch):
    """The apply conflicts and refs/stash cannot be written: keep the record."""
    pair = Pair(scratch, "inject stash-lock on conflict", setup)
    repo = pair.b
    behind(repo)
    write(repo, "a", "mine\n")
    git(repo, "add", "a")
    lock("refs/stash.lock")(repo)
    rc, _, _ = run(repo, [NGIT] + M + ["ahead"])
    try:
        if rc == 0 or not os.path.exists(os.path.join(repo, ".git", "MERGE_AUTOSTASH")):
            raise AssertionError("the only record of the changes went away (status %d)" % rc)
        preserved(repo, [("a", "mine")])
    except AssertionError as error:
        BAD.append(str(error))


def crosswise(scratch):
    """Each program finishes what the other one started."""
    for start, finish in ((NGIT, "git"), ("git", NGIT)):
        for first, then in ((CONFLICT, ["merge", "--abort"]), (CONFLICT, ["reset", "--hard"]),
                            (STOP, ["rebase", "--abort"]), (STOP, ["rebase", "--skip"])):
            pair = Pair(scratch, "cross %s %s" % (os.path.basename(start), first[0]), setup)
            dirty(pair.b)
            try:
                run(pair.b, [start] + first)
                rc, out, err = run(pair.b, [finish] + then)
                if rc:
                    raise AssertionError("%s failed: %r" % (then, err))
                preserved(pair.b, [("u", "dirty"), ("s", "staged")])
            except AssertionError as error:
                BAD.append("cross %s %s %s: %s" % (start, first, then, error))


def randomised(scratch, seed, count):
    everything = [("merge", MERGE), ("rebase", REBASE)]
    for n in range(count):
        rng = random.Random(seed * 1000 + n)
        kind, _ = rng.choice(everything)
        other = rng.choice(["side", "conf", "ahead"])
        edits = []
        for path in rng.sample(["f", "u", "s", "dir/t", "new", "side", "a"], rng.randint(1, 4)):
            edits.append((path, rng.choice(["edit", "stage", "delete"]), rng.randint(0, 9)))

        def change(d, edits=edits):
            for path, how, value in edits:
                full = os.path.join(d, path)
                if how == "delete" and os.path.exists(full):
                    os.remove(full)
                else:
                    write(d, path, "value %d\n" % value)
                    if how == "stage":
                        git(d, "add", path)

        prepare = ([behind] if rng.random() < 0.4 else []) + [change]
        flags = rng.choice([[], ["--no-ff"], ["--no-commit"], ["--squash"]]) if kind == "merge" else []
        steps = [[kind, "--autostash"] + flags + [other]]
        if rng.random() < 0.5:
            steps.append([kind, "--abort"] if kind == "rebase" else ["reset", "--hard"])
        scenario(scratch, "random %d seed %d %s %s" % (n, seed, edits, steps), prepare, steps)


def control(scratch):
    """The comparison and the preservation check must be able to fail."""
    pair = Pair(scratch, "control", setup)
    pair.both(dirty)
    wrong = os.path.join(scratch, "wrong-ngit")
    with open(wrong, "w") as f:
        f.write('#!/bin/sh\n"%s" "$@"; s=$?; git checkout -q -- u; exit $s\n' % NGIT)
    os.chmod(wrong, 0o755)
    try:
        pair.check(*(M + ["side"]), ngit=wrong)
        BAD.append("negative control: lost changes went unnoticed")
    except AssertionError:
        pass
    try:
        preserved(pair.b, [("u", "dirty")])
        BAD.append("negative control: preservation check accepted a lost change")
    except AssertionError:
        pass


def main():
    seed = int(os.environ.get("NGIT_AUTOSTASH_SEED", "1"))
    count = int(os.environ.get("NGIT_AUTOSTASH_COUNT", "8"))
    parts = sys.argv[1:] or ["merge", "rebase", "pull", "inject", "cross", "random", "control"]
    with tempfile.TemporaryDirectory(prefix="autostash-") as scratch:
        for part in parts:
            if part in ("merge", "rebase", "pull"):
                tables(scratch, [part])
            elif part == "inject":
                injections(scratch)
                locked_stash(scratch)
            elif part == "cross":
                crosswise(scratch)
            elif part == "random":
                randomised(scratch, seed, count)
            else:
                control(scratch)
            print("ran", part, "failures so far:", len(BAD), flush=True)
    for message in BAD:
        print("FAIL", message[:700])
    return 1 if BAD else 0


if __name__ == "__main__":
    sys.exit(main())
