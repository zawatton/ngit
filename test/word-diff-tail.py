#!/usr/bin/env python3
"""Compare word diffs of git and ngit where the common tail matters.

usage: word-diff-tail.py [SEED] [--count N]

git compares the words of a change without context, so it first drops the
common tail in whole 1024-byte blocks.  In a long run of one word that
decides where a change is shown.  Every line differs in its indentation, so
that no unchanged line splits the run.
"""
import os, random, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
ENV = dict(os.environ, LC_ALL="C", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
MODES = [["--word-diff=porcelain"], ["--color-words"], ["--word-diff", "-U0"]]


def text(r, words, indent):
    out, i = [], 0
    while i < len(words):
        k = r.randrange(3, 14)
        out.append(indent + " ".join(words[i:i + k]))
        i += k
    return ("\n".join(out) + "\n").encode()


def case(seed):
    r = random.Random(seed)
    if seed % 2:
        vocabulary = ["a"] * 9 + ["b"]
        old = ["a"] * r.choice([900, 1500])
    else:
        vocabulary = ["a", "b", "x", "}", "if", "the", "foo", "(x)", "1", "end"]
        old = [r.choice(vocabulary) for _ in range(r.choice([20, 400, 1500]))]
    new = list(old)
    for _ in range(r.randrange(1, 6)):
        at, k = r.randrange(len(new) + 1), r.randrange(1, 6)
        if r.random() < 0.5:
            new[at:at] = [r.choice(vocabulary) for _ in range(k)]
        else:
            del new[at:at + k]
    bad = []
    with tempfile.TemporaryDirectory(prefix="word-diff-tail-") as tmp:
        for name, words, indent in (("a", old, " "), ("b", new, "\t")):
            with open(os.path.join(tmp, name), "wb") as f:
                f.write(text(r, words, indent))
        for mode in MODES:
            got = []
            for program in ("git", NGIT):
                p = subprocess.run([program, "diff", "--no-index"] + mode + ["a", "b"], cwd=tmp,
                                   env=ENV, stdin=subprocess.DEVNULL, capture_output=True, timeout=100)
                got.append((p.returncode, p.stdout, p.stderr))
            if got[0] != got[1]:
                bad.append("seed %d: %s" % (seed, " ".join(mode)))
    return bad


def main():
    args, count = sys.argv[1:], 100
    if "--count" in args:
        i = args.index("--count")
        count = int(args[i + 1])
        del args[i:i + 2]
    base = int(args[0]) if args else 1
    with ThreadPoolExecutor(max_workers=4) as pool:
        bad = sum(pool.map(case, range(base * 1000, base * 1000 + count)), [])
    for b in bad[:20]:
        print("FAIL " + b)
    print("word-diff-tail: %d comparisons, %d failures" % (count * len(MODES), len(bad)))
    return 1 if bad else 0


sys.exit(main())
