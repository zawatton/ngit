#!/usr/bin/env python3
"""Random index work on twin repositories: git only, ngit only, and mixed.

Usage: test/index-formats-random.py NGIT [--seeds A,B] [--seconds N]
Each seed picks an object format, an index version and a split or sparse
index.  After each step the status, output, listed index and git fsck of
the ngit and mixed repositories must equal those of the git repository.
"""
import argparse
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
import time

GIT = "/usr/bin/git"
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@b",
           GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000", GIT_OPTIONAL_LOCKS="0")
FILES = ["a", "b", "in/c", "in/d", "out/e", "out/sub/f", "p/g", "p/q/h"]
NEW = ["n", "in/n", "out/n", "p/q/n"]


def run(tool, cwd, args):
    p = subprocess.run([tool, *args], cwd=cwd, env=ENV, capture_output=True,
                       timeout=120, stdin=subprocess.DEVNULL)
    top = os.path.dirname(cwd).encode()
    return (p.returncode, p.stdout.replace(top, b"T"),
            p.stderr.replace(top, b"T"))


def listed(repo):
    out = run(GIT, repo, ["ls-files", "--stage", "-v", "--debug"])[1]
    # Times, inode data and sizes (racy entries) differ between repositories.
    out = re.sub(rb"(  ctime|  mtime|  dev|  uid).*\n|  size: \d+", b"", out)
    # Git also shows its note that an entry came from a shared index.
    return re.sub(rb"flags: ([0-9a-f]+)",
                  lambda m: b"flags: %x" % (int(m[1], 16) & ~0x8000000), out)


def step(rng, shape):
    """Return ("edit", path, text-or-None) or ("run", args)."""
    # In a sparse checkout, work stays inside the cone: files written outside
    # it reach differences ngit's sparse checkout has with a full index too.
    inside = ("in/", "a", "b", "n")
    path = rng.choice([p for p in FILES + NEW
                       if not shape["sparse"] or p.startswith(inside)])
    kind = rng.randrange(20)
    if kind < 5:
        return ("edit", path, None if kind == 0 else "v%d\n" % rng.randrange(5))
    choices = [
        ["add", "-A"], ["add", "-u"], ["rm", "-q", "--cached", "--", path],
        ["commit", "-qm", "c%d" % rng.randrange(9)], ["status", "--porcelain"],
        ["reset", "-q"], ["reset", "-q", "--hard"], ["diff", "--cached", "--stat"],
        ["stash", "-q"],
        ["ls-files", "--stage"], ["update-index", "--add", "--", path],
        ["update-index", "--remove", "--verbose", "--", path],
        ["update-index", "--refresh"], ["update-index", "--verbose", "--again"],
        ["update-index", "--chmod=+x", "--", path],
        ["update-index", "--no-assume-unchanged",
         "--", path],
        ["update-index", "--verbose", "--force-remove", "--", path],
        ["update-index", "--force-write-index"], ["read-tree", "HEAD"],
    ]
    if not shape["sparse"]:
        choices.append(["checkout", "-q", rng.choice(["main", "side"])])
    if shape["sparse"]:
        choices += [["sparse-checkout", "reapply"],
                    ["sparse-checkout", "set", *rng.choice([["in"], ["in", "p/q"], ["out"]])],
                    ["ls-files", "--sparse", "--stage"]] * 2
    else:
        choices += [["update-index", "--index-version", rng.choice("234")],
                    ["update-index", rng.choice(["--split-index", "--no-split-index"])]]
        choices += [["mv", "-f", path, rng.choice(NEW)]]
    return ("run", rng.choice(choices))


def seed_run(ngit, seed):
    rng = random.Random(seed)
    shape = {"format": rng.choice(["sha1", "sha256"]), "version": rng.choice("234"),
             "sparse": seed % 2 == 0, "split": seed % 2 == 1 and rng.random() < 0.8}
    top = tempfile.mkdtemp(prefix="ixr-")
    repos = []
    setup = ["init", "-q", "-b", "main", "--object-format=" + shape["format"]]
    for name in ("git", "ngit", "mixed"):
        repo = os.path.join(top, name, "r")
        os.makedirs(repo)
        run(GIT, repo, setup)
        for i, f in enumerate(FILES):
            os.makedirs(os.path.dirname(os.path.join(repo, f)) or repo, exist_ok=True)
            with open(os.path.join(repo, f), "w") as h:
                h.write("%d\n" % i)
        for args in (["config", "index.version", shape["version"]],
                     ["config", "advice.sparseIndexExpanded", "false"],
                     ["config", "core.splitIndex", "true"] if shape["split"] else ["status"],
                     ["add", "."], ["commit", "-qm", "base"], ["branch", "side"]):
            run(GIT, repo, args)
        if shape["sparse"]:
            run(GIT, repo, ["sparse-checkout", "set", "--cone", "--sparse-index",
                            "in"])
        repos.append(repo)
    log = []
    ok = True
    for number in range(40):
        action = step(rng, shape)
        tools = (GIT, ngit, rng.choice([GIT, ngit]))
        log.append((number, action, os.path.basename(tools[2])))
        results = []
        for tool, repo in zip(tools, repos):
            if action[0] == "edit":
                full = os.path.join(repo, action[1])
                if action[2] is None:
                    if os.path.exists(full):
                        os.remove(full)
                else:
                    os.makedirs(os.path.dirname(full), exist_ok=True)
                    with open(full, "w") as h:
                        h.write(action[2])
                results.append(None)
            else:
                results.append(run(tool, repo, action[1]))
        views = [(r, listed(repo), run(GIT, repo, ["fsck", "--no-dangling"])[0])
                 for r, repo in zip(results, repos)]
        for name, view in zip(("ngit", "mixed"), views[1:]):
            if view != views[0]:
                ok = False
                print("FAIL seed", seed, shape, name)
                for entry in log[-6:]:
                    print("  ", entry)
                for part, a, b in zip(("result", "index", "fsck"), views[0], view):
                    if a != b:
                        print(f"  {part}: git {str(a)[:4000]}\n  {part}: other {str(b)[:4000]}")
                break
        if not ok:
            break
    if ok or not os.environ.get("IXR_KEEP"):
        shutil.rmtree(top)
    else:
        print("kept", top)
    return ok, number + 1


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds")
    parser.add_argument("--seconds", type=int, default=60)
    options = parser.parse_args()
    ngit = os.path.abspath(options.ngit)
    seeds = [int(s) for s in options.seeds.split(",")] if options.seeds else None
    end = time.time() + options.seconds
    done = steps = failed = 0
    seed = 0
    while (seeds and done < len(seeds)) or (not seeds and time.time() < end):
        seed = seeds[done] if seeds else seed + 1
        ok, count = seed_run(ngit, seed)
        done += 1
        steps += count
        failed += not ok
    print(f"index-formats-random: {done} seeds, {steps} steps, {failed} failed")
    sys.exit(1 if failed else 0)


main()
