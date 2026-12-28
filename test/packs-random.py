#!/usr/bin/env python3
"""Compare ngit's show-index implementation with Git on generated indexes.

Usage: packs-random.py NGIT --seeds S[,S2|A-B] --seconds N [--keep]
"""
import argparse
import os
import random
import subprocess
import sys
import tempfile
import time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x")


def run(argv, cwd):
    return subprocess.run(argv, cwd=cwd, env=ENV, stdin=subprocess.DEVNULL,
                          capture_output=True, timeout=60)


def seedspec(value):
    result = []
    for part in value.split(","):
        if "-" in part:
            first, last = map(int, part.split("-", 1))
            result.extend(range(first, last + 1))
        else:
            result.append(int(part))
    return result


def one_case(ngit, seed, number, keep):
    rng = random.Random(seed * 100003 + number)
    root = tempfile.mkdtemp(prefix="ngit-packs-")
    try:
        run(["git", "init", "-q", "-b", "main", root], root)
        for i in range(rng.randrange(1, 5)):
            name = rng.choice(["plain", "space name", "é_日本", "line\nname"])
            with open(os.path.join(root, name), "wb") as stream:
                stream.write(rng.randbytes(rng.randrange(1, 100)))
            run(["git", "add", "-A"], root)
            run(["git", "commit", "-qm", "pack case %d" % i], root)
        version = rng.choice([1, 2])
        run(["git", "config", "pack.indexVersion", str(version)], root)
        run(["git", "repack", "-ad"], root)
        indexes = [os.path.join(root, ".git", "objects", "pack", f)
                   for f in os.listdir(os.path.join(root, ".git", "objects", "pack"))
                   if f.endswith(".idx")]
        if not indexes:
            raise RuntimeError("Git did not write a pack index")
        with open(indexes[0], "rb") as stream:
            index = stream.read()
        variant = rng.randrange(8)
        options = [[], ["-h"], ["--object-format=sha1"],
                   ["--object-f=sha1"], ["--object-format", "sha1"],
                   ["--bogus"], ["--object-format"], ["stray"]][variant]
        results = []
        for program in (["git", "show-index"] + options,
                        [ngit, "show-index"] + options):
            results.append(subprocess.run(program, cwd=root, env=ENV, input=index,
                                          capture_output=True, timeout=60))
        a, b = results
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d version=%d options=%r" %
                  (seed, number, version, options), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if keep:
            print("kept=" + root)
        else:
            import shutil
            shutil.rmtree(root)
        return True
    except Exception:
        print("seed=%d case=%d kept=%s" % (seed, number, root), file=sys.stderr)
        raise


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", required=True)
    parser.add_argument("--seconds", type=float, required=True)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    started = time.monotonic()
    cases = 0
    for seed in seedspec(args.seeds):
        number = 0
        while time.monotonic() - started < args.seconds:
            cases += 1
            number += 1
            if not one_case(args.ngit, seed, number, args.keep):
                return 1
    if not cases:
        print("0 cases", file=sys.stderr)
        return 1
    print("packs-random: %d show-index cases passed" % cases)
    return 0


if __name__ == "__main__":
    sys.exit(main())
