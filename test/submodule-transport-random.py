#!/usr/bin/env python3
"""Random fetch, pull and push with --recurse-submodules, git against ngit.

Usage: submodule-transport-random.py BIN COUNT SCRATCH [SEED]

Each case changes the servers and a clone at random, then runs one command
with git and with ngit on copies at the same path.  The exit status, the
refs of every repository, FETCH_HEAD, the index, the work tree and the
checked out submodule commits must be equal.  A push that ngit refuses by
the documented stricter rule, leaving every ref alone, is counted apart.
"""
import os
import random
import shutil
import subprocess
import sys
import tempfile

GIT = "/usr/bin/git"
BIN, COUNT, SCRATCH = os.path.abspath(sys.argv[1]), int(sys.argv[2]), os.path.abspath(sys.argv[3])
SEED = int(sys.argv[4]) if len(sys.argv) > 4 else 1
W = tempfile.mkdtemp(dir=SCRATCH)
ENV = dict(os.environ, LC_ALL="C", GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=W + "/gitconfig",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x", GIT_COMMITTER_NAME="a",
           GIT_COMMITTER_EMAIL="a@x", GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000")


def sh(script, cwd):
    subprocess.run(["sh", "-c", script], cwd=cwd, env=ENV, stdout=subprocess.DEVNULL,
                   stderr=subprocess.DEVNULL, timeout=60)


def out(cwd, *args):
    r = subprocess.run((GIT,) + args, cwd=cwd, env=ENV, capture_output=True, timeout=60)
    return r.stdout.decode("utf-8", "replace")


def fixture():
    with open(W + "/gitconfig", "w") as f:
        f.write('[protocol "file"]\n\tallow = always\n[init]\n\tdefaultBranch = main\n')
    base = W + "/base"
    os.mkdir(base)
    g = "git"
    sh(f"""
{g} init -q inner; (cd inner; echo i1 >i; {g} add i; {g} commit -qm i1)
{g} init -q sub; (cd sub; echo 1 >f; {g} add f; {g} commit -qm s1; {g} submodule add -q ../inner in; {g} commit -qm s1b)
{g} init -q super; (cd super; echo t >t; {g} add t; {g} commit -qm c0; {g} submodule add -q ../sub sm
 {g} submodule add -q ../sub 'sm two'; {g} submodule update -q --init --recursive; {g} commit -qm c1)
for r in inner sub super; do {g} -C $r config receive.denyCurrentBranch ignore; done
{g} clone -q --recurse-submodules super work
""", base)


C = "git commit -qm x"
SERVER = [
    f"cd inner; echo $RANDOM_N >i; git commit -qam x",
    f"cd sub; echo $RANDOM_N >f; git add f; {C}",
    f"cd sub/in; git fetch -q; git checkout -q origin/main; cd ..; git add in; {C}",
    f"cd super/sm; git fetch -q; git checkout -q origin/main; cd ..; git add sm; {C}",
    f"cd 'super/sm two'; git fetch -q; git checkout -q origin/main; cd ..; git add 'sm two'; {C}",
    f"cd super; echo $RANDOM_N >t; git add t; {C}",
    f"cd super; git mv 'sm two' moved; {C}",
    f"cd super; git rm -qr 'sm two'; {C}",
]
CLIENT = [
    f"cd work/sm; git checkout -q -B main; echo $RANDOM_N >m; git add m; {C}",
    f"cd 'work/sm two'; git checkout -q -B main; echo $RANDOM_N >m; git add m; {C}",
    f"cd work/sm/in; git checkout -q -B main; echo $RANDOM_N >n; git add n; {C}",
    f"cd work/sm; git add in; {C}",
    f"cd work; git add sm; {C}",
    f"cd work; git add 'sm two'; {C}",
    f"cd work; echo $RANDOM_N >k; git add k; {C}",
    "cd work; echo d >sm/f",
    "cd work; git submodule -q deinit -f sm",
    "cd work; git submodule -q deinit -f 'sm two'",
    "cd work/sm; git checkout -q --detach",
    "cd work/sm; git push -q origin HEAD:main",
    "cd work; git config submodule.recurse true",
    "cd work; git config submodule.sm.fetchRecurseSubmodules false",
    "cd work; git config push.recurseSubmodules check",
    "cd work; git -C sm config push.recurseSubmodules on-demand",
    "cd work; git remote add two ../super",
    "cd work; git -C sm remote set-url origin /nonexistent",
]
FETCH = [[], ["--recurse-submodules"], ["--recurse-submodules=on-demand"],
         ["--no-recurse-submodules"], ["-q"], ["--dry-run"], ["--all"], ["-j", "3"]]
PULL = [["--ff-only"], ["--no-rebase", "--no-edit"], ["--rebase"],
        ["--recurse-submodules", "--no-rebase", "--no-edit"],
        ["--recurse-submodules", "--rebase"], ["-q", "--recurse-submodules", "--ff-only"]]
PUSH = [["--recurse-submodules=check"], ["--recurse-submodules=on-demand"],
        ["--recurse-submodules=only"], [], ["--dry-run", "--recurse-submodules=on-demand"],
        ["-q", "--recurse-submodules=on-demand"], ["--recurse-submodules=no"],
        ["--all", "--recurse-submodules=check"]]


def state(root):
    result = []
    for top, dirs, files in os.walk(root):
        dirs.sort()
        rel = os.path.relpath(top, root)
        if "HEAD" in files and "objects" in dirs:
            result.append("== " + rel)
            result.append(out(top, "--git-dir=.", "--work-tree=.", "for-each-ref"))
            result.append(open(top + "/HEAD").read())
            for name in ("FETCH_HEAD", "ORIG_HEAD", "MERGE_HEAD"):
                if name in files:
                    result.append(name + " " + open(top + "/" + name).read())
            dirs[:] = [d for d in dirs if d == "modules"]
    work = root + "/work"
    result.append(out(work, "ls-files", "-s"))
    result.append(out(work, "status", "--porcelain"))
    result.append(out(work, "submodule", "status", "--recursive"))
    return "\n".join(result).replace(root, "@")


def place(source, run):
    """Copy SOURCE to RUN and point the absolute URLs at the copy."""
    if os.path.exists(run):
        shutil.move(run, tempfile.mkdtemp(dir=W))
    shutil.copytree(source, run, symlinks=True)
    for top, _, files in os.walk(run + "/work"):
        if "config" in files and ".git" in top:
            path = top + "/config"
            text = open(path).read().replace(source + "/", run + "/")
            open(path, "w").write(text)
    for path in (".", "sm", "sm/in", "sm two", "sm two/in"):
        sh("git update-index -q --refresh", run + "/work/" + path) if os.path.isdir(
            run + "/work/" + path) else None


def main():
    fixture()
    passed = stricter = 0
    failed = []
    run = W + "/run"
    for case in range(COUNT):
        rng = random.Random(SEED * 100000 + case)
        command = rng.choice(["fetch", "pull", "push"])
        steps = []
        if command != "push" or rng.random() < 0.3:
            steps += [rng.choice(SERVER) for _ in range(rng.randint(1, 4))]
        steps += [rng.choice(CLIENT) for _ in range(rng.randint(0, 5) if command != "push"
                                                    else rng.randint(2, 7))]
        args = [command] + rng.choice({"fetch": FETCH, "pull": PULL, "push": PUSH}[command])
        if os.path.exists(run):
            shutil.move(run, tempfile.mkdtemp(dir=W))
        shutil.copytree(W + "/base", run, symlinks=True)
        place(W + "/base", run)
        for number, step in enumerate(steps):
            sh(step.replace("$RANDOM_N", str(number)), run)
        saved = tempfile.mkdtemp(dir=W) + "/case"
        os.rename(run, saved)
        results = []
        for program in (GIT, BIN):
            if os.path.exists(run):
                shutil.move(run, tempfile.mkdtemp(dir=W))
            shutil.copytree(saved, run, symlinks=True)
            before = state(run)
            try:
                r = subprocess.run([program] + args, cwd=run + "/work", env=ENV,
                                   capture_output=True, timeout=60)
                status, errors = r.returncode, r.stderr
            except subprocess.TimeoutExpired:
                status, errors = "timeout", b""
            results.append((status, state(run), errors.decode("utf-8", "replace"), before))
        a, b = results
        if a[:2] == b[:2]:
            passed += 1
        elif (command == "push" and b[0] == 128 and b[1] == b[3]
              and "submodule paths contain changes" in b[2]
              and any("deinit" in s for s in steps)):
            stricter += 1
        else:
            failed.append(case)
            print("FAIL case", case, args, steps)
            print(" status", a[0], b[0])
            x, y = a[1].split("\n"), b[1].split("\n")
            print(" git only", [line for line in x if line not in y][:4])
            print(" ngit only", [line for line in y if line not in x][:4])
            print(" git", a[2][-400:])
            print(" ngit", b[2][-400:])
    print(f"submodule-transport-random: {passed} passed, {stricter} stricter by rule, "
          f"{len(failed)} failed")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
