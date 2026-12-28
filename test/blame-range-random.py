#!/usr/bin/env python3
"""Differential tests for blame range and coloring options.

usage: blame-range-random.py NGIT --seeds S --seconds N [--keep]
"""
import argparse
import os
import random
import subprocess
import sys
import time

GIT = os.environ.get("GIT", "git")
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x")


def run(program, repo, args):
    p = subprocess.run([program] + args, cwd=repo, env=ENV,
                       stdin=subprocess.DEVNULL, capture_output=True, timeout=30)
    return p.returncode, p.stdout, p.stderr


def shell_repo():
    # The shell process creates every test repository in a fresh mktemp dir.
    p = subprocess.run(["bash", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'],
                       env=ENV, capture_output=True, check=True)
    return os.fsdecode(p.stdout).strip()


def git(repo, *args):
    p = subprocess.run([GIT] + list(args), cwd=repo, env=ENV,
                       stdin=subprocess.DEVNULL, capture_output=True)
    if p.returncode:
        raise RuntimeError(p.stderr.decode("utf-8", "replace"))


def commit(repo, message, tick):
    env = dict(ENV, GIT_AUTHOR_DATE="%d +0000" % tick,
               GIT_COMMITTER_DATE="%d +0000" % tick)
    subprocess.run([GIT, "commit", "--allow-empty", "-qm", message], cwd=repo, env=env, check=True)


def make_case(seed, case):
    r = random.Random(seed)
    repo = shell_repo()
    git(repo, "init", "-q")
    git(repo, "config", "user.name", "a")
    git(repo, "config", "user.email", "a@x")
    git(repo, "config", "color.ui", "always")
    git(repo, "config", "blame.coloring", "repeatedLines")
    git(repo, "config", "color.blame.repeatedLines", "red bold")
    git(repo, "config", "color.blame.highlightRecent",
        "red,2023-11-14T22:13:20Z,green,2023-11-14T22:13:22Z,blue")
    lines = ["line-%d base" % i for i in range(r.randrange(3, 16))]
    with open(os.path.join(repo, "file.txt"), "w", encoding="utf-8") as f:
        f.write("\n".join(lines) + "\n")
    git(repo, "add", "file.txt")
    commit(repo, "base", 1700000000 + case * 10)
    git(repo, "tag", "range-base")
    git(repo, "branch", "side")
    # Independent edits on both sides, then resolve the merge deterministically.
    main = list(lines)
    side = list(lines)
    for dest, label in ((main, "main"), (side, "side")):
        for _ in range(r.randrange(1, 4)):
            at = r.randrange(len(dest))
            action = r.choice(("replace", "insert", "delete", "move"))
            if action == "replace":
                dest[at] = "%s-%d" % (label, r.randrange(1000))
            elif action == "insert":
                dest.insert(at, "%s-new-%d" % (label, r.randrange(1000)))
            elif action == "delete" and len(dest) > 2:
                del dest[at]
            elif action == "move" and len(dest) > 2:
                value = dest.pop(at)
                dest.insert(r.randrange(len(dest) + 1), value)
    with open(os.path.join(repo, "file.txt"), "w", encoding="utf-8") as f:
        f.write("\n".join(main) + "\n")
    git(repo, "add", "file.txt")
    commit(repo, "main", 1700000001 + case * 10)
    git(repo, "checkout", "-q", "side")
    with open(os.path.join(repo, "file.txt"), "w", encoding="utf-8") as f:
        f.write("\n".join(side) + "\n")
    git(repo, "add", "file.txt")
    commit(repo, "side", 1700000002 + case * 10)
    git(repo, "checkout", "-q", "master" if os.path.exists(os.path.join(repo, ".git", "refs", "heads", "master")) else "main")
    subprocess.run([GIT, "merge", "--no-ff", "-qm", "merge", "side"], cwd=repo, env=ENV,
                   stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    # A conflict resolution is a legitimate merge result and exercises first parent.
    if subprocess.run([GIT, "rev-parse", "-q", "--verify", "MERGE_HEAD"], cwd=repo,
                      env=ENV, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode == 0:
        with open(os.path.join(repo, "file.txt"), "w", encoding="utf-8") as f:
            f.write("\n".join(main + [x for x in side if x not in main]) + "\n")
        git(repo, "add", "file.txt")
        commit(repo, "merge", 1700000003 + case * 10)
    return repo


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("ngit")
    ap.add_argument("--seeds", type=int, required=True)
    ap.add_argument("--seconds", type=int, required=True)
    ap.add_argument("--keep", action="store_true")
    args = ap.parse_args()
    if args.seeds < 1:
        print("blame-range-random: --seeds must be positive", file=sys.stderr)
        return 2
    seed = int(os.environ.get("NGIT_RANGE_SEED", int.from_bytes(os.urandom(8), "big")))
    count = 0
    failures = 0
    comparisons = 0
    deadline = time.monotonic() + max(1, args.seconds)
    while count < args.seeds and time.monotonic() < deadline:
        case_seed = seed + count
        try:
            repo = make_case(case_seed, count)
            commands = [["--first-parent", "HEAD", "--", "file.txt"],
                        ["-p", "range-base..HEAD", "--", "file.txt"],
                        ["--first-parent", "range-base..HEAD", "--", "file.txt"],
                        ["^range-base", "HEAD", "--", "file.txt"],
                        ["--since=2023-11-14T22:13:22Z", "HEAD", "--", "file.txt"],
                        ["--until=2023-11-14T22:13:22Z", "HEAD", "--", "file.txt"],
                        ["--reverse", "range-base..HEAD", "--", "file.txt"],
                        ["--reverse", "--first-parent", "range-base..HEAD", "--", "file.txt"],
                        ["--reverse", "range-base", "--", "file.txt"],
                        ["--after", "2023-11-14T22:13:22Z", "HEAD", "--", "file.txt"],
                        ["--before", "2023-11-14T22:13:22Z", "HEAD", "--", "file.txt"],
                        ["--no-color-lines", "HEAD", "--", "file.txt"],
                        ["--no-color-l", "HEAD", "--", "file.txt"],
                        ["--color-lines", "HEAD", "--", "file.txt"],
                        ["--color-l", "HEAD", "--", "file.txt"],
                        ["--color-by-age", "HEAD", "--", "file.txt"],
                        ["--color-b", "HEAD", "--", "file.txt"],
                        ["--no-color-by-age", "HEAD", "--", "file.txt"],
                        ["--no-color-b", "HEAD", "--", "file.txt"],
                        ["--color-lines", "--no-color-lines", "HEAD", "--", "file.txt"],
                        ["-sw", "HEAD", "--", "file.txt"],
                        ["-pne", "HEAD", "--", "file.txt"],
                        ["--porcelain", "HEAD", "--", "file.txt"],
                        ["--color-by-age", "--porcelain", "HEAD", "--", "file.txt"],
                        ["annotate", "--reverse", "range-base..HEAD", "--", "file.txt"],
                        ["annotate", "--color-lines", "HEAD", "--", "file.txt"],
                        ["annotate", "--first-parent", "HEAD", "--", "file.txt"]]
            mismatches = []
            for options in commands:
                command = options[0] if options[0] == "annotate" else "blame"
                command_args = options[1:] if command == "annotate" else options
                want = run(GIT, repo, [command] + command_args)
                got = run(args.ngit, repo, [command] + command_args)
                comparisons += 1
                if want != got:
                    mismatches.append(options)
            git(repo, "config", "blame.coloring", "highlightRecent")
            want = run(GIT, repo, ["blame", "HEAD", "--", "file.txt"])
            got = run(args.ngit, repo, ["blame", "HEAD", "--", "file.txt"])
            comparisons += 1
            if want != got:
                mismatches.append(["blame.coloring=highlightRecent"])
            for options in (["--since"], ["--until"], ["bad..HEAD", "--", "file.txt"],
                            ["--reverse", "--", "file.txt"],
                            ["--reverse", "range-base..missing", "--", "file.txt"]):
                want = run(GIT, repo, ["blame"] + options)
                got = run(args.ngit, repo, ["blame"] + options)
                comparisons += 1
                if want != got:
                    mismatches.append(["error"] + options)
            if mismatches:
                failures += 1
                print("DIFF seed=%d case=%d args=%r" %
                      (case_seed, count, mismatches), file=sys.stderr)
                if args.keep:
                    print("kept=" + repo, file=sys.stderr)
                else:
                    import shutil
                    shutil.rmtree(repo, ignore_errors=True)
                if failures >= 10:
                    break
            else:
                import shutil
                shutil.rmtree(repo, ignore_errors=True)
        except Exception as e:
            failures += 1
            print("ERROR seed=%d case=%d %s" % (case_seed, count, e), file=sys.stderr)
            if not args.keep and "repo" in locals():
                import shutil
                shutil.rmtree(repo, ignore_errors=True)
        count += 1
    print("blame-range-random: seed=%d %d cases, %d comparisons, %d differences" %
          (seed, count, comparisons, failures))
    return 1 if failures or count == 0 else 0


if __name__ == "__main__":
    sys.exit(main())
