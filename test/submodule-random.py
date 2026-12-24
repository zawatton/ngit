#!/usr/bin/env python3
"""Random submodule states, random read commands: Git against ngit.

Usage: submodule-random.py BIN COUNT SCRATCH [SEED]
Every case copies one fixture to the same path for each program.
"""
import os, random, shlex, shutil, subprocess, sys

ngit, count, scratch = os.path.abspath(sys.argv[1]), int(sys.argv[2]), os.path.abspath(sys.argv[3])
seed = int(sys.argv[4]) if len(sys.argv) > 4 else 0
here = os.path.dirname(os.path.abspath(__file__))
env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null", LC_ALL="C.UTF-8",
           GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.org",
           GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.org",
           GIT_AUTHOR_DATE="1700000000 +0900", GIT_COMMITTER_DATE="1700000000 +0900")
os.makedirs(scratch, exist_ok=True)
base, run = os.path.join(scratch, "fixture"), os.path.join(scratch, "run")
for d in (base, run):
    if os.path.exists(d):
        shutil.rmtree(d)
subprocess.run(["sh", os.path.join(here, "make-submodule-fixture.sh"), base], env=env,
               check=True, stdout=subprocess.DEVNULL)

SM = ["sm", "dir/s m", "sm/inner"]
STATES = [
    "(cd {s} && git checkout -q HEAD~1)",
    "(cd {s} && echo n >n && git add n && git commit -qm 'moved {r}')",
    "(cd {s} && git checkout -qB side HEAD~1 && echo s >s && git add s && git commit -qm side)",
    "echo d >>{s}/{f}",
    "echo u >{s}/untracked",
    "(cd {s} && echo st >staged && git add staged)",
    "git add {t}",
    "git add {t} && git commit -qm 'record {r}'",
    "git rm -q --cached {t}",
    "git update-index --cacheinfo 160000,1111111111111111111111111111111111111111,{t}",
    "rm -rf {s}",
    "git config submodule.{t}.ignore {ig}",
    "git config -f .gitmodules submodule.{t}.ignore {ig}",
    "git config diff.ignoreSubmodules {ig}",
    "git config diff.submodule {fmt}",
    "echo p >>a",
    "conflict",
]
FILE = {"sm": "l", "dir/s m": "i", "sm/inner": "i"}
CONFLICT = ("c=$(git rev-parse HEAD:sm); printf '0 %s\\tsm\\n160000 %s 1\\tsm\\n160000 %s 2\\tsm\\n"
            "160000 %s 3\\tsm\\n' 0000000000000000000000000000000000000000 $c $c "
            "1111111111111111111111111111111111111111 | "
            "git update-index --index-info")
DIFF = ["diff", "diff --cached", "diff HEAD", "diff HEAD~1", "diff --stat", "diff --raw",
        "diff -R", "diff-files -p", "diff-index -p HEAD", "diff-index --cached HEAD",
        "diff-tree -p -r HEAD~1 HEAD", "log -p -2", "log --raw --oneline -3", "show",
        "show --stat HEAD~1", "format-patch -1 --stdout", "stash show -p"]
DIFF_OPT = ["", "", "--submodule=log", "--submodule=diff", "--submodule=short", "--submodule",
            "--ignore-submodules=none", "--ignore-submodules=dirty", "--ignore-submodules=untracked",
            "--ignore-submodules", "--color --submodule=log"]
OTHER = ["status", "status -s", "status --porcelain", "status --porcelain=v2", "status -uno",
         "status --ignore-submodules=all", "status --ignore-submodules=dirty", "commit --dry-run",
         "ls-files --recurse-submodules", "ls-files --recurse-submodules -s",
         "grep --recurse-submodules i", "grep --recurse-submodules --cached l",
         "grep --recurse-submodules i HEAD"]

def state(rng):
    s = rng.choice(SM)
    template = rng.choice(STATES)
    if template == "conflict":
        return CONFLICT
    top = s if s != "sm/inner" else "sm"
    return template.format(s=shlex.quote(s), t=shlex.quote(top), f=FILE[s], r=rng.randrange(99),
                           ig=rng.choice(["all", "dirty", "untracked", "none"]),
                           fmt=rng.choice(["short", "log", "diff"]))

def command(rng):
    if rng.random() < 0.55:
        words = rng.choice(DIFF)
        option = rng.choice(DIFF_OPT)
        if words == "stash show -p":
            return words
        head, _, tail = words.partition(" ")
        return " ".join(x for x in (head, option, tail) if x)
    return rng.choice(OTHER)

def snapshot(script):
    if os.path.exists(run):
        shutil.rmtree(run)
    shutil.copytree(base, run, symlinks=True)
    cwd = os.path.join(run, "repo")
    subprocess.run(["sh", "-c", script], cwd=cwd, env=dict(env, HOME=os.path.join(run, "home")),
                   stdin=subprocess.DEVNULL, capture_output=True)
    return cwd

failures = 0
for number in range(seed, seed + count):
    rng = random.Random(number)
    setup = "; ".join(state(rng) for _ in range(rng.randint(1, 4)))
    words = command(rng)
    results = []
    for tool in ("git", ngit):
        cwd = snapshot(setup)
        p = subprocess.run([tool, *shlex.split(words)], cwd=cwd,
                           env=dict(env, HOME=os.path.join(run, "home")),
                           stdin=subprocess.DEVNULL, capture_output=True, timeout=60)
        results.append((p.returncode, p.stdout, p.stderr))
    if results[0] != results[1]:
        failures += 1
        print("FAIL seed %d: %s  ||  %s" % (number, setup, words))
        for label, a, b in zip(("status", "stdout", "stderr"), *results):
            if a != b:
                print("  %s git  %r\n  %s ngit %r" % (label, a if label == "status" else a[:300],
                                                   label, b if label == "status" else b[:300]))
print("submodule-random: %d/%d passed (seeds %d..%d)" % (count - failures, count, seed, seed + count - 1))
sys.exit(1 if failures else 0)
