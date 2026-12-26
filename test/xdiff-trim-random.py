#!/usr/bin/env python3
"""Compare ngit with git on random file pairs, most with long common parts.

Usage: test/xdiff-trim-random.py [SEED] [COUNT]

The pairs target the trimmed diff of lisp/ngit-xdiff.el: few distinct and
many blank lines, records whose counts sit on the mlim steps of
xdl_cleanup_records, changes at the start, middle and end, files without a
final newline and with CRLF.  One git and one ngit run per option set cover
all pairs as two directories.  NGIT names the command under test.
"""
import concurrent.futures
import os
import random
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
VARIANTS = (["-U3"], ["-U0"], ["-U10"], ["-U100"], ["--numstat"],
            ["--numstat", "-U0"], ["--no-indent-heuristic"], ["--minimal"],
            ["--minimal", "--numstat"])


def vocabulary(rng):
    kind = rng.randrange(3)
    words = ["", "}", "{", "  x = 1;", "  return;", "int f(void)", "def g():",
             "    pass", "\tq++;", "# h", "  ", "(defun a ()"]
    if kind == 0:
        return rng.sample(words, rng.randrange(2, 5))
    if kind == 1:
        return words + ["  v%d = %d;" % (i, i) for i in range(rng.randrange(3, 30))]
    return words[:4] + ["line %d" % i for i in range(rng.randrange(200, 2000))]


def block(rng, vocab, n):
    out = []
    while len(out) < n:
        r = rng.random()
        if r < 0.15:
            out.extend([""] * rng.choice([1, 1, 2, 3, 22]))
        elif r < 0.3 and out:
            start = rng.randrange(len(out))
            out.extend(out[start:start + rng.randrange(1, 8)])
        else:
            out.append(rng.choice(vocab))
    return out[:n]


def pair(rng):
    vocab = vocabulary(rng)
    n = rng.choice([rng.randrange(0, 8), rng.randrange(0, 70),
                    rng.randrange(60, 300), rng.randrange(200, 1100),
                    rng.randrange(1000, 3001)])
    old = block(rng, vocab, n)
    # Records seen about mlim times: mlim is 2, 4, 8, ... 64 by file length.
    mlim = 1
    i = n
    while i > 0:
        mlim, i = mlim * 2, i // 4
    marks = ["mark %d" % k for k in range(3)]
    for mark in marks:
        for _ in range(max(0, mlim + rng.choice([-2, -1, 0, 1]))):
            old.insert(rng.randrange(len(old) + 1), mark)
    new = list(old)
    large = rng.random() < 0.25
    # Most pairs keep their changes close together, so that long common
    # parts surround them and ngit takes its trimmed path.
    anchor = rng.choice([0, n, rng.randrange(n + 1), rng.randrange(n + 1)])
    near = rng.random() < 0.7
    for _ in range(rng.choice([1, 1, 2, 3, 6])):
        if near:
            where = min(len(new), max(0, anchor + rng.randrange(-30, 31)))
        else:
            where = rng.choice([0, len(new), rng.randrange(len(new) + 1)])
        k = rng.randrange(1, 200 if large else 5)
        add = block(rng, vocab + marks + ["new %d" % rng.randrange(20)],
                    rng.randrange(0, k + 1))
        op = rng.randrange(4)
        if op == 0:
            new[where:where] = add
        elif op == 1:
            del new[max(0, where - k // 2):where + (k + 1) // 2]
        elif op == 2:
            new[max(0, where - k // 2):where + (k + 1) // 2] = add
        else:
            start = rng.randrange(len(new) + 1)
            new[where:where] = new[start:start + k]
    eol = "\r\n" if rng.random() < 0.1 else "\n"

    def text(lines):
        data = "".join(line + eol for line in lines)
        if data and rng.random() < 0.15:
            data = data[:-len(eol)]
        return data.encode()

    return text(old), text(new)


def sections(out):
    """Split diff output by file."""
    result = {}
    key = None
    for line in out.split(b"\n"):
        if line.startswith(b"diff --git "):
            key = line
        elif key is None:
            key = line
            result.setdefault(key, []).append(line)
            key = None
            continue
        result.setdefault(key, []).append(line)
    return result


def run(cmd, args, cwd, env):
    p = subprocess.run([cmd, "diff", "--no-index"] + args + ["a", "b"],
                       cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    return p.returncode, p.stdout, p.stderr


def main():
    seed = int(sys.argv[1]) if len(sys.argv) > 1 else random.randrange(10 ** 6)
    count = int(sys.argv[2]) if len(sys.argv) > 2 else 150
    print("seed %d, %d pairs" % (seed, count))
    rng = random.Random(seed)
    env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_PAGER="cat", LC_ALL="C")
    failed = 0
    with tempfile.TemporaryDirectory() as tmp:
        os.mkdir(os.path.join(tmp, "a"))
        os.mkdir(os.path.join(tmp, "b"))
        for i in range(count):
            for side, data in zip("ab", pair(rng)):
                with open(os.path.join(tmp, side, "f%04d" % i), "wb") as f:
                    f.write(data)

        def check(args):
            return args, run("git", args, tmp, env), run(NGIT, args, tmp, env)

        with concurrent.futures.ThreadPoolExecutor(4) as pool:
            for args, git, ngit in pool.map(check, VARIANTS):
                if git[:2] == ngit[:2]:
                    continue
                failed += 1
                g, n = sections(git[1]), sections(ngit[1])
                bad = [k for k in set(g) | set(n) if g.get(k) != n.get(k)]
                print("FAIL %s: status %d/%d, %d differing sections, e.g. %s %s"
                      % (" ".join(args), git[0], ngit[0], len(bad),
                         sorted(bad)[:2], ngit[2][:200]))
    print("%d of %d option sets differ" % (failed, len(VARIANTS)))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
