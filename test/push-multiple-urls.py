#!/usr/bin/env python3
"""Differential checks for repeated remote pushurl entries."""
import argparse
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile

REAP = "/tmp/reap.py"
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="Wire Test", GIT_AUTHOR_EMAIL="wire@example.invalid",
           GIT_COMMITTER_NAME="Wire Test", GIT_COMMITTER_EMAIL="wire@example.invalid")


def run(command, env):
    return subprocess.run(command, env=env, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=30)


def case(seed, index, ngit, git, keep):
    rng = random.Random(seed * 1000003 + index)
    root = tempfile.mkdtemp(prefix="ngit-pushurls-")
    script = r'''cd "$(mktemp -d)" || exit 1
gitcmd() { python3 "$REAP" "$WIRE_GIT" "$@"; }
gitcmd init -q -b "$WIRE_BRANCH" work || exit 1
gitcmd -C work config user.name "Wire Test" || exit 1
gitcmd -C work config user.email wire@example.invalid || exit 1
printf '%s\n' "$WIRE_SEED" > work/file
gitcmd -C work add file || exit 1
gitcmd -C work commit -q -m initial || exit 1
cp -a work ngit-work || exit 1
for name in a b c d e f; do
  gitcmd init -q --bare "$name.git" || exit 1
  gitcmd --git-dir="$name.git" config receive.advertisePushOptions true || exit 1
done
gitcmd -C work config push.default current || exit 1
gitcmd -C work config remote.dest.url "$PWD/a.git" || exit 1
gitcmd -C work config --add remote.dest.pushurl "$PWD/b.git" || exit 1
gitcmd -C work config --add remote.dest.pushurl "$PWD/c.git" || exit 1
gitcmd -C ngit-work config push.default current || exit 1
gitcmd -C ngit-work config remote.dest.url "$PWD/d.git" || exit 1
gitcmd -C ngit-work config --add remote.dest.pushurl "$PWD/e.git" || exit 1
gitcmd -C ngit-work config --add remote.dest.pushurl "$PWD/f.git" || exit 1
printf '%s\n' "$PWD"
'''
    home = os.path.join(root, "home")
    os.mkdir(home)
    fixture_env = dict(ENV, HOME=home, REAP=REAP, WIRE_GIT=git,
                       WIRE_BRANCH=rng.choice(["main", "topic", "feature/x"]),
                       WIRE_SEED=str(rng.randrange(1_000_000)))
    made = subprocess.run(["bash", "-c", script], env=fixture_env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60)
    if made.returncode:
        shutil.rmtree(root, ignore_errors=True)
        return False, "fixture: " + made.stderr.decode("utf-8", "replace")[:300]
    repo = made.stdout.decode().strip()
    if not os.path.isdir(repo):
        shutil.rmtree(root, ignore_errors=True)
        return False, "fixture did not report its repository directory"
    options = rng.choice([[], ["--quiet"], ["--force"], ["--atomic"],
                          ["--push-option=wire-test"]])
    config_args = []
    if rng.choice([True, False]):
        config_args = ["-c", "push.pushOption=wire-one", "-c", "push.pushOption=wire-two"]
    git_run = run([sys.executable, REAP, git, "-C", os.path.join(repo, "work"),
                   *config_args, "push", *options, "dest"], dict(ENV, HOME=home))
    ngit_run = run([ngit, "-C", os.path.join(repo, "ngit-work"), *config_args,
                    "push", *options, "dest"],
                   dict(ENV, HOME=home, NGIT_NO_IMAGE="1", NGIT_NO_ELC="1", NGIT_CLIENT="0"))

    def normalized(data):
        data = data.replace(repo.encode(), b"$ROOT")
        data = re.sub(rb"(?m)^To .*\.git$", b"To REMOTE", data)
        return re.sub(rb"reap\.py: collected [0-9]+ orphans\n", b"", data)

    same = (git_run.returncode == ngit_run.returncode
            and normalized(git_run.stdout) == normalized(ngit_run.stdout)
            and normalized(git_run.stderr) == normalized(ngit_run.stderr))
    for name in ("b", "c", "e", "f"):
        a = run([sys.executable, REAP, git, "--git-dir", os.path.join(repo, name + ".git"),
                 "show-ref"], dict(ENV, HOME=home))
        b = run([sys.executable, REAP, git, "--git-dir", os.path.join(repo, name + ".git"),
                 "cat-file", "--batch-all-objects", "--batch-check=%(objectname)"],
                dict(ENV, HOME=home))
        if a.returncode or b.returncode:
            same = False
    for left, right in (("b", "e"), ("c", "f")):
        for command in (("show-ref",), ("cat-file", "--batch-all-objects",
                                         "--batch-check=%(objectname)")):
            a = run([sys.executable, REAP, git, "--git-dir", os.path.join(repo, left + ".git"),
                     *command], dict(ENV, HOME=home))
            b = run([sys.executable, REAP, git, "--git-dir", os.path.join(repo, right + ".git"),
                     *command], dict(ENV, HOME=home))
            if a.returncode != b.returncode or a.stdout != b.stdout:
                same = False
    detail = ("exit=%d/%d out=%r/%r err=%r/%r" %
              (git_run.returncode, ngit_run.returncode, git_run.stdout[:160], ngit_run.stdout[:160],
               git_run.stderr[:200], ngit_run.stderr[:200]))
    if same or not keep:
        shutil.rmtree(repo, ignore_errors=True)
        shutil.rmtree(root, ignore_errors=True)
    return same, detail + (" folder=" + repo if keep and not same else "")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="811")
    parser.add_argument("--cases", type=int, default=10)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    git = shutil.which("git")
    if not git:
        print("push-multiple-urls: git not found", file=sys.stderr)
        return 2
    seed_values = [int(value) for value in args.seeds.split(",")]
    count = 0
    for seed in seed_values:
        for index in range(args.cases):
            ok, detail = case(seed, index, os.path.abspath(args.ngit), git, args.keep)
            count += 1
            if not ok:
                print("seed=%d case=%d %s" % (seed, index, detail), file=sys.stderr)
                return 1
    print("push-multiple-urls: %d cases, 0 differences" % count)
    return 0 if count else 1


if __name__ == "__main__":
    sys.exit(main())
