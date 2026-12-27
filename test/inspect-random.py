#!/usr/bin/env python3
"""Random options of the listing commands, compared with git.

Each case is a repository built from a seed and a case number (merges,
renames, tags, ignored and killed files, conflicts, SHA-1 or SHA-256) and
a few of ls-files, blame, branch, tag, name-rev, status and clean with
random options, run by git and ngit in equal copies.

  test/inspect-random.py --seeds 1,2 --seconds 60
  test/inspect-random.py --seeds 1 --case 7
"""

import argparse
import concurrent.futures
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

import gitpair

FILES = ("a", "b", "c d", "d/x", "d/y", "e/f/g", "x.ig")


def build(repo, rng, env):
    stamp = [1700000000]

    def g(*args, ok=True):
        stamp[0] += rng.choice((0, 1, 100, 100000))
        dated = dict(env, GIT_COMMITTER_DATE=f"{stamp[0]} +0900",
                     GIT_AUTHOR_DATE=f"{stamp[0] - 50} -0330")
        result = subprocess.run(("git", *args), cwd=repo, env=dated,
                                stdin=subprocess.DEVNULL, capture_output=True)
        if ok and result.returncode:
            raise RuntimeError(f"git {args}: {result.stderr!r}")

    def change(count, names=FILES):
        for _ in range(count):
            path = repo / rng.choice(names)
            for parent in reversed(path.relative_to(repo).parents[:-1]):
                if (repo / parent).is_file():
                    (repo / parent).unlink()
            path.parent.mkdir(parents=True, exist_ok=True)
            if path.is_dir():
                shutil.rmtree(path)
            old = path.read_text().splitlines() if path.exists() else []
            if rng.random() < 0.15:
                path.unlink(missing_ok=True)
                continue
            if len(old) < 3 or rng.random() < 0.2:
                old = [f"line {path.name} {i}" for i in range(rng.randint(1, 9))]
            else:
                for _ in range(rng.randint(1, 3)):
                    i = rng.randrange(len(old))
                    old[i:i + rng.randint(0, 1)] = [f"new {rng.randrange(99)}"]
            path.write_text("".join(line + "\n" for line in old))

    repo.mkdir()
    g("init", "-q", "-b", "main", *(("--object-format=sha256",) if rng.random() < 0.3 else ()))
    (repo / ".gitignore").write_text("*.ig\n")
    change(8, FILES[:-1])
    os.path.lexists(repo / "a") or (repo / "a").write_text("1\n2\n3\n")
    for step in range(rng.randint(2, 7)):
        g("add", "-A")
        g("commit", "-q", "--allow-empty", "-m", rng.choice(("fix", "Add thing\nwrapped", "z")) + f" {step}")
        if rng.random() < 0.35:
            g("tag", *rng.choice(((), ("-m", "note"))), f"v{step}")
        if rng.random() < 0.3:
            g("branch", rng.choice(("side", "topic/one", "Zed")), ok=False)
        if rng.random() < 0.25:
            g("checkout", "-q", rng.choice(("main", "side", "topic/one")), ok=False)
        if rng.random() < 0.2:
            g("merge", "--no-edit", "-q", rng.choice(("main", "side")), ok=False)
            g("add", "-A")
            g("commit", "-qm", "merged", ok=False)
        if rng.random() < 0.3:
            names = [n for n in FILES[:-1] if (repo / n).is_file()]
            if names:
                g("mv", "-f", rng.choice(names), rng.choice(("moved", "other")), ok=False)
        change(rng.randint(1, 3))
    if rng.random() < 0.3:
        g("update-ref", "refs/remotes/origin/main", "HEAD")
    if rng.random() < 0.3:
        g("add", "-A")
        g("commit", "-qm", "ours", ok=False)
        g("checkout", "-qb", "clash", "HEAD~1", ok=False)
        change(3)
        g("add", "-A")
        g("commit", "-qm", "theirs", ok=False)
        g("checkout", "-q", "main")
        g("merge", "clash", ok=False)
    if rng.random() < 0.5:
        g("add", rng.choice(("a", ".", "d")), ok=False)
    change(rng.randint(0, 6))
    for name in rng.sample(("u", "d/u", "n/m", "y.ig", "e/z.o"), rng.randint(0, 4)):
        path = repo / name
        if not any((repo / p).is_file() for p in Path(name).parents):
            path.parent.mkdir(parents=True, exist_ok=True)
            path.is_dir() or path.write_text("u\n")
    if rng.random() < 0.15:
        g("init", "-q", "nested")


def command(rng, repo):
    def some(options, most):
        return [rng.choice(options) for _ in range(rng.randint(0, most))]

    paths = lambda: some(("a", "b", "d", "d/x", "e", "moved", "nothere", "*.ig", "."), 2)
    refs = lambda: some(("HEAD", "HEAD~1", "HEAD~3", "v1", "side", "main", "HEAD^2"), 2)
    kind = rng.choice(("ls-files", "ls-files", "blame", "branch", "tag", "name-rev",
                       "status", "clean"))
    if kind == "ls-files":
        args = some(("-c", "-s", "-u", "-m", "-d", "-o", "-i", "-k", "-t", "-v", "-z", "--directory",
                     "--no-empty-directory", "--empty-directory", "--exclude-standard",
                     "--resolve-undo", "--exclude=u", "--exclude=*.o", "--exclude-per-directory=.gitignore",
                     "--error-unmatch", "--with-tree=HEAD", "--abbrev", "--abbrev=9",
                     "--deduplicate", "--full-name", "--killed", "--others"), 4) + paths()
    elif kind == "blame":
        names = [n for n in (*FILES, "moved", "other") if (repo / n).is_file()] or ["a"]
        args = some(("-s", "-e", "-f", "-n", "-w", "-p", "--line-porcelain", "--incremental",
                     "--root", "--show-name", "--show-number", "--show-email", "--abbrev=7",
                     "--no-abbrev", "--progress", "--contents=a"), 3)
        if rng.random() < 0.2:
            args += ["-L", rng.choice(("1,2", "2,+2", "/line/,3"))]
        if rng.random() < 0.6:
            args += [rng.choice(("HEAD", "HEAD~1", "side"))]
        args += ["--", rng.choice(names)]
    elif kind == "branch":
        sort = ("--sort=" + rng.choice(("", "-")) + rng.choice((
            "refname", "objectname", "committerdate", "authorname", "subject", "objectsize",
            "upstream", "HEAD", "worktreepath", "numparent", "version:refname", "objecttype")))
        args = some((sort, sort, "-v", "-vv", "-a", "-r", "-i", "--abbrev", "--abbrev=0", "--abbrev=11",
                     "--no-abbrev", "--no-sort", "--merged=HEAD", "--column", "--create-reflog"), 3)
        if rng.random() < 0.2:
            args += [rng.choice(("new", "side", "--set-upstream")), *refs()[:1]]
    elif kind == "tag":
        sort = ("--sort=" + rng.choice(("", "-")) + rng.choice((
            "refname", "objectname", "taggerdate", "creatordate", "authorname", "subject",
            "objecttype", "*objectname", "version:refname", "objectsize")))
        if rng.random() < 0.4:
            args = some(("--create-reflog", "-f", "--no-sign", "--no-edit"), 2)
            args += some(("-a", "-mmsg"), 1) + [rng.choice(("new", "v1")), *refs()[:1]]
        else:
            args = some((sort, sort, "-n", "-i", "--column", "--no-sort", "-l"), 3)
    elif kind == "name-rev":
        args = some(("--name-only", "--tags", "--always", "--no-undefined", "--undefined",
                     "--peel-tag", "--refs=v*", "--refs=side", "--refs=refs/heads/*",
                     "--exclude=main", "--exclude=v1"), 3) + (refs() or ["HEAD"])
    elif kind == "status":
        args = some(("-s", "-b", "--long", "--porcelain", "--column", "--column=row,dense",
                     "--no-column", "--find-renames", "--find-renames=20", "-M90%", "--no-renames",
                     "--ignored", "-uall", "--no-ignored"), 3)
    else:
        args = [rng.choice(("-n", "-f"))] + some(("-d", "-x", "-X", "--quiet", "--no-quiet", "-e", "u"), 3)
    return [kind, *args]


def run_case(tool, top, seed, number, show=False):
    """Run case NUMBER of SEED; return a line describing a difference, or None."""
    rng = random.Random(f"{seed}:{number}")
    env = dict(gitpair.ENV, HOME=str(top))
    base = Path(tempfile.mkdtemp(dir=top))
    build(base / "b", rng, env)
    steps = [command(rng, base / "b") for _ in range(4)]
    env.update(GIT_COMMITTER_DATE="1800000000 +0900", GIT_AUTHOR_DATE="1800000000 +0900")
    results = []
    for program in ("git", tool):
        work = base / "w"
        shutil.copytree(base / "b", work, symlinks=True)
        subprocess.run(("git", "update-index", "-q", "--refresh"), cwd=work, env=env,
                       capture_output=True)
        seen = []
        for argv in steps:
            result = subprocess.run((program, *argv), cwd=work, env=env,
                                    stdin=subprocess.DEVNULL, capture_output=True, timeout=60)
            state = gitpair.snapshot(str(work))
            out = gitpair.normalize(result.stdout, str(work))
            if argv[0] == "blame":
                # The time of uncommitted lines is the time of the run.
                out = re.sub(rb"202[6-9]-\d\d-\d\d \d\d:\d\d:\d\d \+0000|-time (?!170)\d+", b"NOW", out)
            state["stdout"] = out
            state["stderr"] = gitpair.normalize(result.stderr, str(work))
            state["status-code"] = result.returncode
            seen.append(state)
        shutil.rmtree(work, True)
        results.append(seen)
    shutil.rmtree(base, True)
    for index, (want, got) in enumerate(zip(*results)):
        keys = [k for k in sorted(set(want) | set(got)) if want.get(k) != got.get(k)]
        if keys:
            key = next((k for k in ("stderr", "stdout", "status-code") if k in keys), keys[0])
            a, b = str(want.get(key)), str(got.get(key))
            at = max(0, next((i for i, (x, y) in enumerate(zip(a, b)) if x != y), 0) - 40)
            if show:
                print(a, b, sep="\n---\n")
            return (f"seed {seed} case {number}: {'; '.join(map(' '.join, steps[:index + 1][-1:]))}"
                    f" | {','.join(keys)} | {a[at:at + 110]} / {b[at:at + 110]}")
    return None


def main():
    parser = argparse.ArgumentParser(description="Random options of the listing commands.")
    parser.add_argument("ngit", nargs="?",
                        default=os.path.join(os.path.dirname(os.path.dirname(
                            os.path.abspath(__file__))), "bin", "ngit"))
    cpus = len(os.sched_getaffinity(0))
    parser.add_argument("--seeds", default=",".join(map(str, range(1, cpus + 1))))
    parser.add_argument("--seconds", type=float, default=60)
    parser.add_argument("--case", type=int)
    args = parser.parse_args()
    tool = os.path.abspath(args.ngit)
    seeds = [int(s) for s in args.seeds.split(",")]
    with tempfile.TemporaryDirectory(prefix="inspect-random-") as top:
        if args.case is not None:
            line = run_case(tool, top, seeds[0], args.case, True)
            print(line or "no difference")
            return bool(line)
        start = time.time()
        workers = min(cpus, len(seeds))

        def lane(index):
            mine = seeds[index::workers]
            runs = bad = 0
            for k, seed in enumerate(mine):
                stop = start + args.seconds * (k + 1) / len(mine)
                number = 0
                while time.time() < stop:
                    number += 1
                    runs += 1
                    line = run_case(tool, top, seed, number)
                    if line:
                        bad += 1
                        print(line, flush=True)
            return runs, bad

        with concurrent.futures.ThreadPoolExecutor(workers) as pool:
            totals = list(pool.map(lane, range(workers)))
    runs, bad = map(sum, zip(*totals))
    print(f"inspect-random: {4 * runs} commands in {runs} repositories, {bad} differ")
    return bool(bad)


if __name__ == "__main__":
    sys.exit(main())
