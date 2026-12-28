#!/usr/bin/env python3
"""Compare same-file blame move detection with Git on fresh histories.

usage: blame-move-random.py NGIT --seeds COUNT --seconds SECONDS [--keep] [--moves-only] [--copy-basic-only] [--copy-deep-only]
"""
import os
import random
import shutil
import subprocess
import sys
import time
import difflib


ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="Mover", GIT_AUTHOR_EMAIL="m@x",
           GIT_COMMITTER_NAME="Mover", GIT_COMMITTER_EMAIL="m@x",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")


def run(argv, cwd):
    command = [sys.executable, "/tmp/reap.py"] + argv
    p = subprocess.run(command, cwd=cwd, env=ENV, stdin=subprocess.DEVNULL,
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=30)
    # Keep the reference program's stderr byte-for-byte comparable while the
    # reaper reports its own maintenance-child count outside that output.
    p.stderr = b"\n".join(line for line in p.stderr.splitlines()
                           if not line.startswith(b"reap.py: collected "))
    return p


def temp_repo():
    p = subprocess.run('cd "$(mktemp -d)" || exit 1; pwd', shell=True, executable="/bin/sh",
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=True)
    return p.stdout.decode().strip()


def case(seed, ngit, moves_only=False, copy_basic_only=False, mode=""):
    r = random.Random(seed)
    repo = temp_repo()
    try:
        def git(*args):
            p = run(["git", *args], repo)
            if p.returncode:
                raise RuntimeError(p.stderr.decode(errors="replace"))
            return p

        git("init", "-q")
        git("config", "user.name", "Mover")
        git("config", "user.email", "m@x")
        count = r.randrange(8, 45)
        lines = ["item%03d-%s" % (i, "".join(r.choice("abcdefghijklmno0123456789")
                                                  for _ in range(r.randrange(8, 46))))
                 for i in range(count)]
        copied = ["copied%03d-%s" % (i, "".join(r.choice("abcdefghijklmno0123456789")
                                                  for _ in range(40))) for i in range(2)]
        copied2 = ["other%03d-%s" % (i, "".join(r.choice("abcdefghijklmno0123456789")
                                                   for _ in range(40))) for i in range(2)]
        with open(os.path.join(repo, "f"), "w", newline="") as f:
            f.write("\n".join(lines) + "\n")
        with open(os.path.join(repo, "source"), "w", newline="") as f:
            f.write("\n".join(copied) + "\n")
        with open(os.path.join(repo, "source2"), "w", newline="") as f:
            f.write("\n".join(copied2) + "\n")
        git("add", "f")
        git("add", "source")
        git("add", "source2")
        git("commit", "-qm", "base")
        moved = list(lines)
        for _ in range(r.randrange(1, 6)):
            if len(moved) < 3:
                break
            start = r.randrange(len(moved))
            block = moved[start:start + r.randrange(1, 5)]
            del moved[start:start + len(block)]
            at = r.randrange(len(moved) + 1)
            moved[at:at] = block
        if r.random() < .35:
            moved.insert(r.randrange(len(moved) + 1), r.choice(moved))
        if r.random() < .3:
            at = r.randrange(len(moved))
            moved[at] = "edited-%d" % seed
        moved.extend(copied + copied2)
        with open(os.path.join(repo, "f"), "w", newline="") as f:
            f.write("\n".join(moved) + "\n")
        with open(os.path.join(repo, "source"), "a", newline="") as f:
            f.write("source-edited-%d\n" % seed)
        with open(os.path.join(repo, "source2"), "a", newline="") as f:
            f.write("other-edited-%d\n" % seed)
        git("add", "f", "source", "source2")
        git("commit", "-qm", "move")
        begin = r.randrange(1, len(moved) + 1)
        span = "%d,+%d" % (begin, r.randrange(1, 8))
        commands = [["blame", "-M", "f"], ["blame", "-M20", "f"],
                    ["blame", "-M1", "f"], ["blame", "-M60", "f"],
                    ["blame", "-w", "-M", "f"],
                    ["blame", "-C", "f"], ["blame", "-C40", "f"],
                    ["blame", "-C", "-C", "f"], ["blame", "-C", "-C", "-C", "f"],
                    ["blame", "-C", "--show-name", "f"],
                    ["blame", "-wM", "f"], ["annotate", "f"],
                    ["annotate", "-M", "f"], ["annotate", "-C", "f"],
                    ["blame", "-M", "-L", span, "HEAD", "--", "f"],
                    ["blame", "-M", "-p", "HEAD", "--", "f"],
                    ["blame", "-M5", "f"], ["blame", "-C5", "f"],
                    ["blame", "-C", "-C5", "f"], ["blame", "-C", "-C", "-C5", "f"]]
        if moves_only:
            commands = [commands[i] for i in (0, 1, 2, 3, 4, 10, 14, 15)]
        elif copy_basic_only:
            commands = [commands[i] for i in (5, 6, 7, 9, 13, 17, 18)]
        elif "deep" in mode:
            commands = [commands[i] for i in (8, 19)]
        for number, args in enumerate(commands):
            expected = run(["git", *args], repo)
            actual = run([ngit, *args], repo)
            if (expected.returncode, expected.stdout, expected.stderr) != \
               (actual.returncode, actual.stdout, actual.stderr):
                cause = "status %d/%d" % (expected.returncode, actual.returncode)
                if expected.stderr != actual.stderr:
                    cause = "stderr differs"
                elif expected.stdout != actual.stdout:
                    cause = "stdout differs"
                    left = expected.stdout.decode(errors="replace").splitlines()
                    right = actual.stdout.decode(errors="replace").splitlines()
                    for i, pair in enumerate(zip(left, right)):
                        if pair[0] != pair[1]:
                            cause += " at line %d: git=%r ngit=%r" % (i + 1, pair[0], pair[1])
                            break
                    else:
                        if len(left) != len(right):
                            cause += " line count %d/%d" % (len(left), len(right))
                return "seed %d case %d (%s): %s" % (seed, number, " ".join(args), cause), repo
        return None, repo
    except Exception as e:
        return "seed %d case setup: %s" % (seed, e), repo


def main(argv):
    if len(argv) < 1:
        print(__doc__.strip(), file=sys.stderr)
        return 2
    ngit = os.path.abspath(argv[0])
    try:
        n = int(argv[argv.index("--seeds") + 1])
        seconds = int(argv[argv.index("--seconds") + 1])
    except (ValueError, IndexError):
        print(__doc__.strip(), file=sys.stderr)
        return 2
    keep = "--keep" in argv
    moves_only = "--moves-only" in argv
    copy_basic_only = "--copy-basic-only" in argv
    copy_deep_only = "--copy-deep-only" in argv
    mode = "deep" if copy_deep_only else ""
    comparisons_per_seed = 9 if moves_only else (7 if copy_basic_only else (2 if copy_deep_only else 20))
    if n < 0 or seconds < 0:
        print("seed and time counts must be nonnegative", file=sys.stderr)
        return 2
    deadline = time.monotonic() + seconds
    completed = 0
    failures = []
    while completed < n and time.monotonic() < deadline:
        seed = random.SystemRandom().randrange(1, 2**63)
        failure, repo = case(seed, ngit, moves_only, copy_basic_only, mode)
        completed += 1
        if failure:
            failures.append(failure)
            print(failure, file=sys.stderr)
            if keep:
                print("kept " + repo, file=sys.stderr)
            else:
                shutil.rmtree(repo, ignore_errors=True)
        else:
            shutil.rmtree(repo, ignore_errors=True)
    print("cases %d, comparisons %d, failures %d" % (completed, completed * comparisons_per_seed, len(failures)))
    return 1 if completed != n or failures else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
