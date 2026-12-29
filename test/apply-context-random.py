#!/usr/bin/env python3
"""Compare `apply -C<n>' with git on random short files.

The patch is made for one file and applied to a slightly different one."""
import argparse
import os
import random
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor


def edited(r, lines, count):
    lines = lines[:]
    for _ in range(count):
        at = r.randrange(len(lines) + 1)
        kind = r.random()
        if kind < .4:
            lines.insert(at, r.choice("abNM"))
        elif at < len(lines):
            if kind < .7:
                lines[at] = r.choice("PQab")
            elif len(lines) > 1:
                lines.pop(at)
    return lines


def compare(top, ngit, seed):
    r = random.Random(seed)
    env = dict(os.environ, HOME=top, LC_ALL="C", GIT_CONFIG_NOSYSTEM="1")
    old = [r.choice("abcxyz") for _ in range(r.randint(1, 9))]
    new = edited(r, old, r.randint(1, 2))
    target = edited(r, old, r.randint(0, 2))
    folder = os.path.join(top, str(seed))
    subprocess.run(["git", "init", "-q", folder], env=env, check=True)
    path = os.path.join(folder, "f")

    def write(name, lines):
        with open(os.path.join(folder, name), "w") as file:
            file.write("".join(line + "\n" for line in lines))

    write("f", old)
    write("g", new)
    diff = subprocess.run(["diff", "-U" + r.choice("0123"), "f", "g"], cwd=folder,
                          capture_output=True, text=True).stdout
    patch = "--- a/f\n+++ b/f\n" + diff.split("\n", 2)[2] if diff else ""
    args = ["apply", f"-C{r.randint(0, 3)}"] + r.choice(
        [[], ["-v"], ["--unidiff-zero"], ["-R"], ["--reject"], ["--allow-overlap"]])
    results = []
    for program in ("git", ngit):
        write("f", target)
        if os.path.exists(path + ".rej"):
            os.remove(path + ".rej")
        done = subprocess.run([program] + args, cwd=folder, input=patch.encode(),
                              capture_output=True, env=env)
        files = [open(name).read() for name in (path, path + ".rej") if os.path.exists(name)]
        results.append((done.returncode, done.stdout, done.stderr, files))
    if results[0] != results[1]:
        return [f"seed {seed}: {args}", patch, target] + results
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
