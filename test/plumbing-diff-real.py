"""Compare random plumbing diff calls with Git in a dirty clone.

Usage: plumbing-diff-real.py NGIT [COUNT [SEED]]
"""

from concurrent.futures import ThreadPoolExecutor
import random
import subprocess
import sys


OPTIONS = [
    "-r", "-t", "-p", "-M", "-C", "-R", "-z", "--name-only", "--name-status",
    "--numstat", "--stat", "--shortstat", "--summary", "--abbrev", "--abbrev=9",
    "--full-index", "-U1", "-w", "--ignore-blank-lines", "--diff-filter=AM",
    "--diff-filter=d", "--patience", "--histogram", "-B", "--dirstat", "--raw",
    "-s", "--check", "--word-diff", "--function-context", "--no-renames",
    "-Gdefun", "--exit-code", "--src-prefix=x/", "--no-prefix", "--minimal",
    "--compact-summary", "--stat=60", "-l5", "--find-renames=70", "--color=always",
    "--output-indicator-new=>", "--line-prefix=|", "--text", "--inter-hunk-context=3",
    "--patch-with-raw", "--patch-with-stat", "-b", "--ignore-space-at-eol",
    "--no-indent-heuristic", "-Sdefun", "--pickaxe-all", "--no-abbrev", "--quiet",
    "--dirstat-by-file", "--stat-count=3", "--relative=tests",
    "--find-copies-harder", "--rename-empty", "--no-color",
]
TREE_OPTIONS = [
    "-m", "-c", "--cc", "--root", "-v", "--no-commit-id", "--pretty",
    "--pretty=raw", "--format=%h %s", "--pretty=short", "--pretty=fuller",
    "--oneline", "--abbrev-commit", "--format=format:%s", "--format=tformat:%s",
]
PATHS = [[], [], ["--", "lisp"], ["--", "*.el"], ["--", "README.org", "tests"]]


def cases(revisions, count, seed):
    rng = random.Random(seed)
    for number in range(count):
        options = rng.sample(OPTIONS, rng.randrange(1, 4))
        pathspec = rng.choice(PATHS)
        stdin = b""
        if number % 4 < 2:
            if rng.random() < .4:
                tree_options = rng.sample(TREE_OPTIONS, rng.randrange(0, 3))
                args = ["diff-tree", *options, *tree_options, rng.choice(revisions)]
            else:
                args = ["diff-tree", *options, *rng.sample(revisions, 2)]
            if rng.random() < .15:
                args = ["diff-tree", "--stdin", *options, *rng.sample(TREE_OPTIONS, 1)]
                stdin = ("\n".join(rng.sample(revisions, 4)) + "\n").encode()
        elif number % 4 == 2:
            index_options = rng.choice([[], ["--cached"], ["-m"]])
            args = ["diff-index", *options, *index_options, rng.choice(["HEAD", "HEAD~4"])]
        else:
            args = ["diff-files", *options]
        yield args + pathspec, stdin


def compare(ngit, case):
    args, stdin = case
    results = []
    for command in ("git", ngit):
        result = subprocess.run([command, *args], input=stdin, capture_output=True)
        results.append((result.returncode, result.stdout, result.stderr))
    return args, stdin, *results


def first_difference(expected, actual):
    for offset, (a, b) in enumerate(zip(expected, actual)):
        if a != b:
            break
    else:
        offset = min(len(expected), len(actual))
    return offset, expected[offset:offset + 120], actual[offset:offset + 120]


def main():
    ngit = sys.argv[1]
    count = int(sys.argv[2]) if len(sys.argv) > 2 else 420
    seed = int(sys.argv[3]) if len(sys.argv) > 3 else 11
    revisions = subprocess.run(
        ["git", "rev-list", "-120", "HEAD"], stdin=subprocess.DEVNULL,
        capture_output=True, check=True, text=True,
    ).stdout.split()
    failures = 0
    with ThreadPoolExecutor(6) as executor:
        jobs = executor.map(lambda case: compare(ngit, case), cases(revisions, count, seed))
        for args, stdin, git, actual in jobs:
            if git == actual:
                continue
            failures += 1
            if failures < 40:
                print("DIFF", args, flush=True)
                if stdin:
                    print("  stdin", stdin.split(), flush=True)
                for label, expected, observed in zip(("status", "stdout", "stderr"), git, actual):
                    if expected != observed:
                        difference = (expected, observed) if label == "status" else (
                            first_difference(expected, observed)
                        )
                        print(" ", label, difference, flush=True)
    print(f"Seed {seed}: {count} calls, {failures} differ", flush=True)
    return bool(failures)


if __name__ == "__main__":
    raise SystemExit(main())
