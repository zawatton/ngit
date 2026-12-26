#!/usr/bin/env python3
"""Compare ngit with git on random files under whitespace and algorithm options.

Usage: test/diff-options-random.py [NGIT [SEED [SECONDS [OPTIONS,...]]]]
Few distinct lines, repeated often, reach the frequency limit of histogram.
Exit 1 on a difference; its files stay in the printed folder.
"""
import os
import random
import shutil
import subprocess
import sys
import tempfile
import time

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
WORDS = [b"a", b"b", b"foo", b"}", b"{", b"\xe3\x81\x82", b"\xff", b"x(y)", b""]
SPACES = [b" ", b"  ", b"\t", b"\r", b" \t ", b"    ", b"", b"\x0b", b"\x0c"]
ENDS = [b"", b"", b" ", b"\r", b"\t", b" \r"]
OPTIONS = ["-w", "-b", "--ignore-space-at-eol", "--ignore-cr-at-eol",
           "--ignore-blank-lines", "-w --ignore-blank-lines",
           "-b --ignore-cr-at-eol", "--patience", "--histogram", "--patience -w",
           "--histogram -b", "--anchored=foo"]
FILES = 12


def main():
    args = sys.argv[1:]
    ngit = os.path.abspath(args[0]) if args else ROOT + "/bin/ngit"
    seed = int(args[1]) if len(args) > 1 else 1
    seconds = float(args[2]) if len(args) > 2 else 20
    options = args[3].split(",") if len(args) > 3 else OPTIONS
    rnd = random.Random(seed)
    env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               LC_ALL="C")

    def line():
        return b"".join(rnd.choice(SPACES) + rnd.choice(WORDS)
                        for _ in range(rnd.randint(0, 4))) + rnd.choice(ENDS)

    def respace(text):
        return b"".join(rnd.choice(SPACES) if c in b" \t\r" and rnd.random() < .5
                        else bytes([c]) for c in text) + rnd.choice(ENDS)

    def body(lines):
        return b"\n".join(lines) + (b"\n" if lines and rnd.random() < .7 else b"")

    def pair():
        pool = [line() for _ in range(rnd.choice([1, 2, 3, 8, 60]))]
        old = [rnd.choice(pool) for _ in range(rnd.choice([0, 1, 6, 40, 200, 300]))]
        new, p = [], rnd.choice([.02, .1, .4])
        for text in old:
            x = rnd.random()
            if x < p:
                continue
            if x < 2 * p:
                new.append(respace(text))
                continue
            if x < 2.5 * p:
                new.append(rnd.choice(pool))
            new.append(text)
        if rnd.random() < .3:
            new = new[len(new) // 3:] + new[:len(new) // 3]
        return body(old), body(new)

    def run(program, *rest):
        r = subprocess.run([program, *rest], cwd=repo, env=env, capture_output=True,
                           stdin=subprocess.DEVNULL)
        return r.returncode, r.stdout, r.stderr

    repo = tempfile.mkdtemp(prefix="diff-options.")
    run("git", "init", "-q", ".")
    runs, end = 0, time.time() + seconds
    while time.time() < end:
        pairs = [pair() for _ in range(FILES)]
        for side in (0, 1):
            for i, files in enumerate(pairs):
                with open("%s/f%d" % (repo, i), "wb") as f:
                    f.write(files[side])
            if side == 0:
                run("git", "read-tree", "--empty")
                run("git", "add", ".")
        option = rnd.choice(options).split()
        for form in (["--stat"], ["--numstat"], ["-p", "-U%d" % rnd.choice([0, 1, 3])]):
            runs += 1
            if run("git", "diff", *option, *form) != run(ngit, "diff", *option, *form):
                print("FAIL seed %d, run %d: diff %s in %s"
                      % (seed, runs, " ".join(option + form), repo))
                return 1
    shutil.rmtree(repo)
    print("diff-options-random: %d comparisons, seed %d, no difference" % (runs, seed))
    return 0


sys.exit(main())
