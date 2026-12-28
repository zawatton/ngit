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
    name = ["file.txt", "café name.txt", 'quoted" name.txt', "line\nbreak.txt"][case % 4]
    eol = "\r\n" if r.randrange(4) == 0 else "\n"
    final_newline = bool(r.randrange(2))

    def save(lines):
        data = eol.join(lines) + (eol if final_newline else "")
        with open(os.path.join(repo, name), "wb") as f:
            f.write(data.encode("utf-8"))

    git(repo, "init", "-q", *( ["--object-format=sha256"] if case % 7 == 6 else []))
    git(repo, "config", "user.name", "a")
    git(repo, "config", "user.email", "a@x")
    git(repo, "config", "color.ui", "always")
    git(repo, "config", "blame.coloring", "repeatedLines")
    git(repo, "config", "color.blame.repeatedLines", "red bold")
    git(repo, "config", "color.blame.highlightRecent",
        "red,2023-11-14T22:13:20Z,green,2023-11-14T22:13:22Z,blue")
    lines = ["line-%d base" % i for i in range(r.randrange(3, 16))]
    save(lines)
    git(repo, "add", name)
    commit(repo, "base", 1700000000 + case * 10)
    git(repo, "tag", "range-base")
    git(repo, "branch", "side")
    # Independent edits on both sides, then resolve the merge deterministically.
    main = list(lines)
    side = list(lines)
    for dest, label in ((main, "main"), (side, "side")):
        for _ in range(r.randrange(1, 4)):
            at = r.randrange(len(dest))
            action = r.choice(("replace", "insert", "delete", "move", "copy", "split", "join", "indent"))
            if action == "replace":
                dest[at] = "%s-%d" % (label, r.randrange(1000))
            elif action == "insert":
                dest.insert(at, "%s-new-%d" % (label, r.randrange(1000)))
            elif action == "delete" and len(dest) > 2:
                del dest[at]
            elif action == "move" and len(dest) > 2:
                value = dest.pop(at)
                dest.insert(r.randrange(len(dest) + 1), value)
            elif action == "copy":
                dest.insert(at, dest[r.randrange(len(dest))])
            elif action == "split":
                dest[at:at + 1] = [dest[at] + " left", "right-%d" % r.randrange(1000)]
            elif action == "join" and len(dest) > 1:
                at = min(at, len(dest) - 2)
                dest[at:at + 2] = [dest[at] + " " + dest[at + 1]]
            elif action == "indent":
                dest[at] = ("  " + dest[at]) if r.random() < 0.5 else dest[at].strip()
    save(main)
    git(repo, "add", name)
    commit(repo, "main", 1700000001 + case * 10)
    git(repo, "checkout", "-q", "side")
    save(side)
    git(repo, "add", name)
    commit(repo, "side", 1700000002 + case * 10)
    git(repo, "checkout", "-q", "master" if os.path.exists(os.path.join(repo, ".git", "refs", "heads", "master")) else "main")
    subprocess.run([GIT, "merge", "--no-ff", "-qm", "merge", "side"], cwd=repo, env=ENV,
                   stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    # A conflict resolution is a legitimate merge result and exercises first parent.
    if subprocess.run([GIT, "rev-parse", "-q", "--verify", "MERGE_HEAD"], cwd=repo,
                      env=ENV, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode == 0:
        save(main + [x for x in side if x not in main])
        git(repo, "add", name)
        commit(repo, "merge", 1700000003 + case * 10)
    renamed = case % 5 == 4
    if renamed:
        new_name = "renamed " + name
        git(repo, "mv", name, new_name)
        commit(repo, "rename", 1700000004 + case * 10)
        name = new_name
    return repo, name, renamed


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("ngit")
    ap.add_argument("--seeds", type=int, required=True)
    ap.add_argument("--seconds", type=int, required=True)
    ap.add_argument("--keep", action="store_true")
    ap.add_argument("--range-only", action="store_true",
                    help="test just the A..B revision argument")
    ap.add_argument("--color-only", action="store_true",
                    help="test blame color and coloring settings only")
    ap.add_argument("--prefix-only", action="store_true",
                    help="test blame option prefixes and diagnostics only")
    ap.add_argument("--repo-only", action="store_true",
                    help="test repository formats and path encodings only")
    ap.add_argument("--reverse-only", action="store_true",
                    help="test reverse blame cases only")
    args = ap.parse_args()
    args.ngit = os.path.abspath(args.ngit)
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
            repo, name, renamed = make_case(case_seed, count)
            if args.repo_only:
                commands = [["HEAD", "--", name],
                            ["range-base..HEAD", "--", name],
                            ["--first-parent", "HEAD", "--", name]]
            elif args.reverse_only:
                commands = [["--reverse", "range-base..HEAD", "--", name],
                            ["--reverse", "--first-parent", "range-base..HEAD", "--", name],
                            ["--reverse", "range-base", "--", name],
                            ["annotate", "--reverse", "range-base..HEAD", "--", name]]
            elif args.prefix_only:
                commands = [["--first-p", "HEAD", "--", name],
                            ["--si=2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--si", "2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--af=2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--un=2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--be", "2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--no-color-l", "HEAD", "--", name],
                            ["--no-color-b", "HEAD", "--", name],
                            ["--col", "HEAD", "--", name],
                            ["--no-color", "HEAD", "--", name],
                            ["--not-a-blame-option"], ["--si"]]
            elif args.color_only:
                commands = [["--color-lines", "HEAD", "--", name],
                            ["--color-l", "HEAD", "--", name],
                            ["--no-color-lines", "HEAD", "--", name],
                            ["--no-color-l", "HEAD", "--", name],
                            ["--color-by-age", "HEAD", "--", name],
                            ["--color-b", "HEAD", "--", name],
                            ["--no-color-by-age", "HEAD", "--", name],
                            ["--no-color-b", "HEAD", "--", name],
                            ["--color-lines", "--no-color-lines", "HEAD", "--", name],
                            ["--color-by-age", "--no-color-by-age", "HEAD", "--", name],
                            ["--color-by-age", "--porcelain", "HEAD", "--", name],
                            ["annotate", "--color-lines", "HEAD", "--", name],
                            ["annotate", "--color-by-age", "HEAD", "--", name],
                            ["annotate", "--no-color-lines", "HEAD", "--", name],
                            ["annotate", "--no-color-by-age", "HEAD", "--", name]]
            elif args.range_only:
                commands = [["range-base..HEAD", "--", name],
                            ["^range-base", "HEAD", "--", name],
                            ["--since=2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--after", "2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--until=2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--before", "2023-11-14T22:13:22Z", "HEAD", "--", name],
                            ["--first-parent", "HEAD", "--", name],
                            ["--first-parent", "range-base..HEAD", "--", name]]
            else:
                commands = [
                        ["--first-parent", "HEAD", "--", name],
                        ["-p", "range-base..HEAD", "--", name],
                        ["--first-parent", "range-base..HEAD", "--", name],
                        ["^range-base", "HEAD", "--", name],
                        ["--since=2023-11-14T22:13:22Z", "HEAD", "--", name],
                        ["--until=2023-11-14T22:13:22Z", "HEAD", "--", name],
                        ["--after", "2023-11-14T22:13:22Z", "HEAD", "--", name],
                        ["--before", "2023-11-14T22:13:22Z", "HEAD", "--", name],
                        ["--minimal", "HEAD", "--", name],
                        ["--no-minimal", "HEAD", "--", name],
                        ["--root", "range-base..HEAD", "--", name],
                        ["--date=unix", "HEAD", "--", name],
                        ["--abbrev=12", "HEAD", "--", name],
                        ["-L", "1,3", "HEAD", "--", name],
                        ["--no-color-lines", "HEAD", "--", name],
                        ["--no-color-l", "HEAD", "--", name],
                        ["--color-lines", "HEAD", "--", name],
                        ["--color-l", "HEAD", "--", name],
                        ["--color-by-age", "HEAD", "--", name],
                        ["--color-b", "HEAD", "--", name],
                        ["--no-color-by-age", "HEAD", "--", name],
                        ["--no-color-b", "HEAD", "--", name],
                        ["--color-lines", "--no-color-lines", "HEAD", "--", name],
                        ["-sw", "HEAD", "--", name],
                        ["-pne", "HEAD", "--", name],
                        ["--porcelain", "HEAD", "--", name],
                        ["--line-porcelain", "HEAD", "--", name],
                        ["--incremental", "HEAD", "--", name],
                        ["--color-by-age", "--porcelain", "HEAD", "--", name],
                        ["annotate", "--color-lines", "HEAD", "--", name],
                        ["annotate", "--first-parent", "HEAD", "--", name]]
            if not args.color_only and not args.prefix_only and not args.repo_only and not args.reverse_only and not renamed:
                commands.extend([["--reverse", "range-base..HEAD", "--", name],
                                 ["--reverse", "--first-parent", "range-base..HEAD", "--", name],
                                 ["--reverse", "range-base", "--", name],
                                 ["annotate", "--reverse", "range-base..HEAD", "--", name]])
            # Spread option coverage across cases while keeping 1,000-case runs practical.
            selected = (commands if args.range_only or args.color_only or args.prefix_only or args.repo_only or args.reverse_only else
                        random.Random(case_seed ^ 0xB1A6E).sample(commands, min(1, len(commands))))
            mismatches = []
            # Keep the first revision-range form in every full random case.
            if not args.range_only and not args.color_only and not args.prefix_only:
                range_args = ["range-base..HEAD", "--", name]
                want = run(GIT, repo, ["blame"] + range_args)
                got = run(args.ngit, repo, ["blame"] + range_args)
                comparisons += 1
                if want != got:
                    mismatches.append(range_args)
            for options in selected:
                command = options[0] if options[0] == "annotate" else "blame"
                command_args = options[1:] if command == "annotate" else options
                want = run(GIT, repo, [command] + command_args)
                got = run(args.ngit, repo, [command] + command_args)
                comparisons += 1
                if want != got:
                    mismatches.append(options)
            if args.color_only:
                for setting in ("repeatedLines", "highlightRecent", "none"):
                    git(repo, "config", "blame.coloring", setting)
                    want = run(GIT, repo, ["blame", "HEAD", "--", name])
                    got = run(args.ngit, repo, ["blame", "HEAD", "--", name])
                    comparisons += 1
                    if want != got:
                        mismatches.append(["blame.coloring=" + setting])
            if args.repo_only:
                for kind in ("shallow", "bare"):
                    clone = shell_repo()
                    clone_args = (["clone", "-q", "--depth", "2", "file://" + repo, clone]
                                  if kind == "shallow" else ["clone", "-q", "--bare", repo, clone])
                    subprocess.run([GIT] + clone_args, env=ENV, check=True,
                                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
                    clone_name = name
                    for options in (["HEAD", "--", clone_name],
                                    ["--first-parent", "HEAD", "--", clone_name]):
                        want = run(GIT, clone, ["blame"] + options)
                        got = run(args.ngit, clone, ["blame"] + options)
                        comparisons += 1
                        if want != got:
                            mismatches.append([kind] + options)
                    import shutil
                    shutil.rmtree(clone, ignore_errors=True)
            if args.range_only or args.color_only or args.prefix_only or args.repo_only or args.reverse_only:
                if mismatches:
                    failures += 1
                    print("DIFF seed=%d case=%d args=%r" %
                          (case_seed, count, mismatches), file=sys.stderr)
                    if args.keep:
                        print("kept=" + repo, file=sys.stderr)
                else:
                    import shutil
                    shutil.rmtree(repo, ignore_errors=True)
                count += 1
                continue
            git(repo, "config", "blame.coloring", "highlightRecent")
            want = run(GIT, repo, ["blame", "HEAD", "--", name])
            got = run(args.ngit, repo, ["blame", "HEAD", "--", name])
            comparisons += 1
            if want != got:
                mismatches.append(["blame.coloring=highlightRecent"])
            error_options = [["--since"], ["--until"], ["bad..HEAD", "--", name],
                             ["--reverse", "--", name],
                             ["--reverse", "range-base..missing", "--", name]]
            for options in (random.Random(case_seed ^ 0xD47E).sample(error_options, 1)
                            if count % 5 == 0 else []):
                want = run(GIT, repo, ["blame"] + options)
                got = run(args.ngit, repo, ["blame"] + options)
                comparisons += 1
                if want != got:
                    mismatches.append(["error"] + options)
            if count % 25 == 0:
                for kind in ("shallow", "bare"):
                    clone = shell_repo()
                    clone_args = (["clone", "-q", "--depth", "2", "file://" + repo, clone]
                                  if kind == "shallow" else ["clone", "-q", "--bare", repo, clone])
                    subprocess.run([GIT] + clone_args, env=ENV, check=True,
                                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
                    for options in (["HEAD", "--", name], ["--first-parent", "HEAD", "--", name]):
                        want = run(GIT, clone, ["blame"] + options)
                        got = run(args.ngit, clone, ["blame"] + options)
                        comparisons += 1
                        if want != got:
                            mismatches.append([kind] + options)
                    if not (mismatches and args.keep):
                        import shutil
                        shutil.rmtree(clone, ignore_errors=True)
            if mismatches:
                failures += 1
                print("DIFF seed=%d case=%d args=%r" %
                      (case_seed, count, mismatches), file=sys.stderr)
                if args.keep:
                    print("kept=" + repo, file=sys.stderr)
                else:
                    import shutil
                    shutil.rmtree(repo, ignore_errors=True)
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
