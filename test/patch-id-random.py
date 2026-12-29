#!/usr/bin/env python3
"""Compare patch-id with git on random streams of commits, mails and diffs.

Some streams are damaged on purpose: lines dropped, repeated or cut short."""
import argparse
import os
import random
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor


def file_diff(r, out, digits):
    kind = r.choice("tttbBmrne")
    name = r.choice(["f", "a b", '"q\\t"'])
    out.append(f"diff --git a/{name} b/{name}")
    if kind == "m":
        out.extend(["old mode 100644", "new mode 100755"])
    if kind == "r":
        out.extend(["similarity index 90%", "rename from x", "rename to y"])
    if kind == "n":
        out.append("new file mode 100644")
    # A binary file always has its index line: without one git prints an id
    # made of what an earlier file left in memory.
    if kind != "m" and (kind in "bB" or r.random() < .95):
        out.append(f"index {digits(7)}..{digits(7)}" + r.choice([" 100644", "", ""]))
    if kind == "b":
        out.append("Binary files a/x and b/x differ")
    elif kind == "B":
        out.extend(["GIT binary patch", "literal 3", "Kc" + digits(5), "",
                    "literal 0", "HcmV?d00001", ""])
    if kind in "bBme":
        return
    out.extend(["--- " + r.choice(["a/" + name, "/dev/null"]), "+++ b/" + name])
    for _ in range(r.randint(1, 3)):
        body = [r.choice(" +-") + r.choice(["x", "a  b", "", "\tq ", "diff --git", "\u00e9"])
                for _ in range(r.randint(1, 5))]
        counts = [sum(line[0] != sign for line in body) for sign in "+-"]
        old, new = ["" if n == 1 and r.random() < .7 else f",{n}" for n in counts]
        out.append(f"@@ -1{old} +1{new} @@" + r.choice(["", " fn"]))
        out.extend(body)
        if r.random() < .2:
            out.append("\\ No newline at end of file")


def damage(r, out):
    at = r.randrange(len(out))
    kind = r.choice("dxni")
    if kind == "d":
        out.pop(at)
    elif kind == "x":
        out.insert(at, r.choice(out))
    elif kind == "n":
        out[at] = out[at][:3] + "\0" + out[at][3:]
    else:
        out.insert(at, r.choice(["", "\\ x", "zz", " ", "@@ -x", "@@ -3 +", "---"]))


def stream(r):
    out = []

    def digits(n):
        return "".join(r.choice("0123456789abcdef") for _ in range(n))

    for _ in range(r.randint(1, 4)):
        start = r.random()
        if start < .4:
            out.extend([f"commit {digits(40)}" + r.choice(["", " (HEAD)"]), "Author: x", "",
                        "    msg", ""])
        elif start < .7:
            out.extend([f"From {digits(40)} Mon Sep", "Subject: x", "", "---", " f | 1", ""])
        elif start < .8:
            out.append(digits(40).upper())
        for _ in range(r.randint(0, 4)):
            file_diff(r, out, digits)
        end = r.random()
        if end < .4:
            out.extend(["-- ", "2.47.3", ""])
        elif end < .6:
            out.append("")
    if r.random() < .3:
        for _ in range(r.randint(1, 2)):
            if out:
                damage(r, out)
    return ("\n".join(out) + r.choice(["\n", "\n", ""])).encode()


def compare(top, ngit, seed):
    r = random.Random(seed)
    data = stream(r)
    args = ["patch-id"] + r.choice([[], ["--stable"], ["--unstable"], ["--verbatim"]])
    env = dict(os.environ, HOME=top, LC_ALL="C", GIT_CONFIG_NOSYSTEM="1")
    results = []
    for program in ("git", ngit):
        done = subprocess.run([program] + args, input=data, capture_output=True, env=env, cwd=top)
        results.append((done.returncode, done.stdout, done.stderr))
    if results[0] != results[1]:
        return [f"seed {seed}: {args}", data] + results
    return None


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seed", type=int, default=random.randrange(1 << 30))
    parser.add_argument("--cases", type=int, default=300)
    options = parser.parse_args()
    ngit = os.path.abspath(options.ngit)
    with tempfile.TemporaryDirectory() as top, ThreadPoolExecutor(4) as pool:
        seeds = range(options.seed, options.seed + options.cases)
        bad = [one for one in pool.map(lambda seed: compare(top, ngit, seed), seeds) if one]
    for one in bad[:5]:
        print(*one, sep="\n  ")
    print("seed %d: %d cases, %d differences" % (options.seed, options.cases, len(bad)))
    return bool(bad)


if __name__ == "__main__":
    sys.exit(main())
