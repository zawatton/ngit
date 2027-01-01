#!/usr/bin/env python3
"""Compare details a rebase leaves behind with Git.

Usage: test/rebase-stop-details.py NGIT
Covers AUTO_MERGE after `--skip' before an empty commit, the text of an
invalid todo line, and the sign-off of `fixup -C' after a squash.
"""
import os
import shutil
import subprocess
import sys
import tempfile

GIT = "/usr/bin/git"
NGIT = os.path.abspath(sys.argv[1])
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b",
           GIT_COMMITTER_NAME="c", GIT_COMMITTER_EMAIL="c@b",
           GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000", GIT_EDITOR="sed -i 1iedited")

SKIP = ("echo a >a && git add a && git commit -qm base && git checkout -qb side && "
        "echo s >a && git commit -qam s && git checkout -q main && "
        "echo 1 >a && git commit -qam c1 && git commit -q --allow-empty -m e")
CHAIN = ("git commit -q --allow-empty -m base && for i in 1 2 3; do "
         "echo $i >f$i && git add f$i && git commit -qm c$i || exit 1; done")

CASES = [
    ("skip before an empty commit", SKIP, {},
     [["rebase", "side"], ["rebase", "--skip"]]),
    ("invalid todo line", CHAIN, {"GIT_SEQUENCE_EDITOR": "sed -i '1a break now'"},
     [["rebase", "-i", "HEAD~3"]]),
    ("sign-off after a squash", CHAIN,
     {"GIT_SEQUENCE_EDITOR": "sed -i -e '2s/^pick/squash/' -e '3s/^pick/fixup -C/'"},
     [["rebase", "-i", "--signoff", "HEAD~3"]]),
]


def run(tool, cwd, args, env):
    p = subprocess.run([tool, *args], cwd=cwd, env=env, capture_output=True,
                       timeout=120, stdin=subprocess.DEVNULL)
    return p.returncode, p.stdout.replace(b"\r", b"\n"), p.stderr.replace(b"\r", b"\n")


def state(repo, env):
    path = os.path.join(repo, ".git", "AUTO_MERGE")
    auto = None
    if os.path.exists(path):
        with open(path, "rb") as handle:
            auto = handle.read()
    return auto, run(GIT, repo, ["log", "--format=%H %B"], env)[1]


failed = 0
for label, setup, extra, commands in CASES:
    env = dict(ENV, **extra)
    top = tempfile.mkdtemp(prefix="rsd-")
    results = []
    for tool in (GIT, NGIT):
        repo = os.path.join(top, str(len(results)))
        os.makedirs(repo)
        subprocess.run("git init -q -b main . && " + setup, shell=True, cwd=repo,
                       env=env, check=True, capture_output=True)
        results.append([run(tool, repo, c, env) for c in commands] + [state(repo, env)])
    if results[0] != results[1]:
        failed += 1
        print("FAIL", label)
        for a, b in zip(*results):
            if a != b:
                print("  git ", str(a)[:300])
                print("  ngit", str(b)[:300])
    shutil.rmtree(top)
print(f"rebase-stop-details: {len(CASES)} cases, {failed} failed")
sys.exit(1 if failed else 0)
