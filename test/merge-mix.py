#!/usr/bin/env python3
"""Random histories of merges, rebases, stashes and resets, with and without
a sparse checkout.  Every step runs with git and with ngit on copies of one
repository and compares output, status, index, work tree, refs and state.

Independently of git, a step must not lose data: work-tree content that is in
no object of the repository has to survive ngit's step in the work tree, the
index or something a ref or a waiting autostash reaches.

usage: merge-mix.py [--seed N] [--count N] [--mode sparse|nosparse|both]
                    [--jobs N] [--keep DIR] [--no-control]
"""

import argparse
import collections
import concurrent.futures
import hashlib
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
GIT = "/usr/bin/git"
STATE = ("MERGE_HEAD", "MERGE_MSG", "MERGE_MODE", "ORIG_HEAD", "CHERRY_PICK_HEAD",
         "REVERT_HEAD", "SQUASH_MSG", "AUTO_MERGE", "MERGE_AUTOSTASH",
         "rebase-merge/autostash", "rebase-merge/done", "rebase-merge/git-rebase-todo")
DIRS = ["a", "a/x", "b", "b/y", "c"]
FILES = [d + "/" + f for d in DIRS for f in ("1", "2")] + ["top"]
STEPS = 7


def environment(home):
    return dict(os.environ, HOME=home, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
                GIT_CONFIG_NOSYSTEM="1", GIT_EDITOR=":", GIT_AUTHOR_NAME="a",
                GIT_AUTHOR_EMAIL="a@b", GIT_COMMITTER_NAME="c", GIT_COMMITTER_EMAIL="c@d",
                GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")


class World:
    """The scratch directory of one seed."""

    def __init__(self, scratch, ngit):
        self.home, self.ngit, self.env = scratch, ngit, environment(scratch)

    def run(self, program, cwd, *args, data=None):
        p = subprocess.run([program, *args], cwd=cwd, env=self.env, input=data or b"",
                           capture_output=True, timeout=90)
        return p.returncode, p.stdout, p.stderr

    def git(self, cwd, *args):
        rc, out, err = self.run(GIT, cwd, *args)
        if rc:
            raise RuntimeError("git %s: %s" % (" ".join(args), err.decode(errors="replace")))
        return out


def worktree(d):
    out = {}
    for base, dirs, files in os.walk(d):
        if ".git" in dirs:
            dirs.remove(".git")
        for name in files:
            path = os.path.join(base, name)
            with open(path, "rb") as f:
                data = f.read()
            out[os.path.relpath(path, d)] = re.sub(
                rb"\.merge_file_[A-Za-z0-9]{6}", b".merge_file_XXXXXX", data)
        if not dirs and not files:
            out[os.path.relpath(base, d) + "/"] = b""
    return out


def read(path):
    if not os.path.exists(path):
        return None
    with open(path, "rb") as f:
        return f.read()


def state(w, d):
    s = {"wt": worktree(d),
         "index": w.git(d, "ls-files", "-s", "-t", "-v"),
         "refs": w.git(d, "for-each-ref") + w.git(d, "log", "-1", "--format=%H %P%n%B"),
         "stash": w.run(GIT, d, "stash", "list", "--format=%T")[1],
         "reflog": w.git(d, "reflog", "--format=%gs %H"),
         "status": w.git(d, "status", "--porcelain")}
    for name in STATE:
        s[name] = read(d + "/.git/" + name)
    return s


def blob_id(data):
    return hashlib.sha1(b"blob %d\0" % len(data) + data).hexdigest()


def unsaved(w, d):
    """Work-tree files whose content no object of the repository holds."""
    have = set(w.git(d, "cat-file", "--batch-all-objects",
                     "--batch-check=%(objectname)").decode().split())
    return {p: data for p, data in worktree(d).items()
            if not p.endswith("/") and blob_id(data) not in have}


def reachable(w, d):
    """Every blob the work tree, index, refs, reflogs or autostashes hold."""
    held = {blob_id(data) for data in worktree(d).values()}
    for line in w.git(d, "ls-files", "-s").decode(errors="replace").splitlines():
        held.add(line.split()[1])
    tips = []
    for name in ("MERGE_AUTOSTASH", "rebase-merge/autostash"):
        data = read(d + "/.git/" + name)
        if data:
            tips.append(data.decode().strip())
    listed = w.git(d, "rev-list", "--objects", "--all", "--reflog", *tips)
    held.update(line.split()[0] for line in listed.decode(errors="replace").splitlines())
    return held


def discards(command, unmerged):
    """The paths COMMAND may drop on purpose: None means any."""
    if command[:2] == ["reset", "--hard"] or command[:2] == ["checkout", "-f"]:
        return None
    return unmerged if "--abort" in command else set()


def lost(w, before, indexed, command, unmerged, after):
    """The files of BEFORE whose content AFTER holds nowhere.  A file also
    counts as held when the lines it had beyond its INDEXED version are all in
    the file AFTER has, as after a merge of the change."""
    allowed = discards(command, unmerged)
    if allowed is None:
        return []
    held = reachable(w, after)
    files = worktree(after)
    gone = []
    for p, data in before.items():
        if p in allowed or blob_id(data) in held:
            continue
        added = set(data.split(b"\n")) - set(indexed.get(p, b"").split(b"\n"))
        if not (p in indexed and added and added <= set(files.get(p, b"").split(b"\n"))):
            gone.append(p)
    return sorted(gone)


def index_contents(w, d, paths):
    """What the index holds for each of PATHS."""
    out = {}
    for p in paths:
        rc, data, _ = w.run(GIT, d, "cat-file", "blob", ":" + p)
        if not rc:
            out[p] = data
    return out


# git's two ways of saying that a modified file stays outside the patterns.
# ngit does not always pick the same one; only this text is excused.
STALE = re.compile(
    rb"error: Path '[^\n]*' not uptodate; will not remove from working tree\.\n"
    rb"|warning: The following paths are not up to date and were left despite "
    rb"sparse patterns:\n(\t[^\n]*\n)+\n"
    rb"|After fixing the above paths, you may want to run `git sparse-checkout reapply`\.\n")


def kept_from_git(work, unstaged, git_state, ngit_state):
    """Paths where git drops an unstaged change outside the patterns and ngit
    keeps it: a refused merge in a sparse checkout does that."""
    return {p for p in unstaged
            if p not in git_state["wt"] and ngit_state["wt"].get(p) == work.get(p)}


def without(state_, paths):
    out = dict(state_)
    out["wt"] = {p: v for p, v in state_["wt"].items() if p.rstrip("/") not in paths
                 and not any(q.startswith(p) for q in paths if p.endswith("/"))}
    names = {p.encode() for p in paths}
    out["index"] = b"".join(
        line for line in state_["index"].splitlines(True)
        if line.rstrip(b"\n").split(b"\t", 1)[-1] not in names)
    out["status"] = b"".join(
        line for line in state_["status"].splitlines(True) if line[3:].rstrip(b"\n") not in names)
    return out


def edit(rng, d, n):
    for _ in range(n):
        f = rng.choice(FILES)
        p = d + "/" + f
        os.makedirs(os.path.dirname(p), exist_ok=True)
        if rng.random() < .15 and os.path.exists(p):
            os.remove(p)
            continue
        if os.path.exists(p):
            with open(p) as stream:
                lines = stream.read().split("\n")
        else:
            lines = ["l%d" % i for i in range(12)]
        lines[rng.randrange(len(lines))] = "e%d" % rng.randrange(1000)
        with open(p, "w") as stream:
            stream.write("\n".join(lines))


def build(w, rng, repo, sparse):
    w.git(w.home, "init", "-q", "-b", "main", repo)
    for f in FILES:
        os.makedirs(os.path.dirname(repo + "/" + f), exist_ok=True)
        with open(repo + "/" + f, "w") as stream:
            stream.write("\n".join("l%d" % i for i in range(12)))
    with open(repo + "/.gitignore", "w") as stream:
        stream.write("*.o\n")
    w.git(repo, "add", "-A")
    w.git(repo, "commit", "-qm", "base")
    for b in "pqr":
        w.git(repo, "checkout", "-q", "-b", b, "main")
        for i in range(rng.randint(1, 2)):
            edit(rng, repo, rng.randint(1, 2))
            w.git(repo, "add", "-A")
            w.git(repo, "commit", "-q", "--allow-empty", "-m", b + str(i))
    w.git(repo, "checkout", "-q", "main")
    edit(rng, repo, 1)
    w.git(repo, "add", "-A")
    w.git(repo, "commit", "-q", "--allow-empty", "-m", "m1")
    if sparse:
        w.git(repo, "sparse-checkout", "set",
              *(["--cone"] if rng.random() < .7 else ["--no-cone"]),
              *rng.sample(DIRS, rng.randint(1, 2)))


def choose(w, rng, repo, step, sparse):
    """Prepare REPO and pick the command of the next step."""
    s = state(w, repo)
    operation = ("merge" if s["MERGE_HEAD"] else
                 "rebase" if os.path.isdir(repo + "/.git/rebase-merge") else
                 "cherry-pick" if s["CHERRY_PICK_HEAD"] else
                 "revert" if s["REVERT_HEAD"] else None)
    if operation:
        c = rng.choice(["--abort", "--continue", "--abort", "reset", "other"])
        if c == "reset":
            return ["reset", "--hard"]
        if c == "other":
            t = rng.choice("pqr")
            return rng.choice([["cherry-pick", t], ["revert", "--no-edit", "HEAD"], ["merge", t],
                               ["commit", "-am", "w"], ["stash"]])
        if c == "--continue":
            for f, data in worktree(repo).items():
                if b"<<<<<<<" in data:
                    with open(repo + "/" + f, "wb") as stream:
                        stream.write(re.sub(
                            rb"(?m)^(<<<<<<<|=======|>>>>>>>|\|\|\|\|\|\|\|).*\n?", b"", data))
            w.git(repo, "add", "-A", *(["--sparse"] if sparse else []))
        return [operation, c]
    if rng.random() < .5:
        edit(rng, repo, 1)
    if rng.random() < .2:
        with open(repo + "/" + rng.choice(["new", "u.o"]), "w") as stream:
            stream.write("u%d" % step)
    if rng.random() < .25:
        w.run(GIT, repo, "add", "-A")
    t = rng.choice("pqr")
    u = rng.choice([x for x in "pqr" if x != t])
    au = rng.choice([[], ["--autostash"], ["--autostash"]])
    commands = [["merge", *au, t], ["merge", *au, t, u], ["merge", "--no-ff", *au, t],
                ["merge", "--squash", *au, t], ["rebase", *au, t], ["cherry-pick", t],
                ["revert", "HEAD"], ["stash"], ["stash", "-u"], ["stash", "pop"],
                ["checkout", t], ["checkout", "main"], ["reset", "--hard", t],
                ["reset", "--keep", t], ["reset", t], ["merge", "--no-commit", *au, t, u],
                ["commit", "-am", "w"]]
    if sparse:
        commands += [["sparse-checkout", "set", rng.choice("abc")],
                     ["sparse-checkout", "reapply"], ["sparse-checkout", "add", rng.choice("abc")]]
    return rng.choice(commands)


def compare(results, kept):
    (git_run, git_state), (ngit_run, ngit_state) = results
    if kept:
        git_state, ngit_state = without(git_state, kept), without(ngit_state, kept)
    different = [k for k in git_state if git_state[k] != ngit_state[k]]
    if git_run[0] != ngit_run[0]:
        different.append("rc %d/%d" % (git_run[0], ngit_run[0]))
    if git_run[1] != ngit_run[1] and not kept:
        different.append("out")
    if git_run[2] != ngit_run[2]:
        different.append("err")
    return different


def one_seed(seed, sparse, ngit, keep):
    """Return (differences, losses, excused) of the history of SEED."""
    differences, losses, excused = [], [], collections.Counter()
    name = "%s-%d" % ("sp" if sparse else "ns", seed)
    with tempfile.TemporaryDirectory(prefix="merge-mix-") as scratch:
        w = World(scratch, ngit)
        rng = random.Random(seed)
        repo = scratch + "/base"
        build(w, rng, repo, sparse)
        history = []
        for step in range(STEPS):
            command = choose(w, rng, repo, step, sparse)
            work, before = worktree(repo), unsaved(w, repo)
            unmerged = {line.split("\t", 1)[1] for line in
                        w.git(repo, "ls-files", "-u").decode().splitlines()}
            indexed = index_contents(w, repo, before)
            unstaged = set(w.git(repo, "diff", "--name-only").decode().split()) - unmerged
            results, gone, git_gone = [], [], []
            for side, program in (("g", GIT), ("n", w.ngit)):
                d = scratch + "/run"
                shutil.rmtree(d, ignore_errors=True)
                shutil.copytree(repo, d, symlinks=True)
                w.git(d, "status", "--porcelain")
                w.run(GIT, d, "update-index", "-q", "--refresh")
                result = w.run(program, d, *command)
                results.append((result, state(w, d)))
                if side == "n":
                    gone = lost(w, before, indexed, command, unmerged, d)
                else:
                    git_gone = lost(w, before, indexed, command, unmerged, d)
                shutil.rmtree(scratch + "/" + side, ignore_errors=True)
                os.rename(d, scratch + "/" + side)
            kept = kept_from_git(work, unstaged, results[0][1], results[1][1]) if sparse else set()
            different = compare(results, kept)
            # git writes over an untracked file outside the patterns here.
            if (sparse and git_gone and not gone and not results[0][0][0] and results[1][0][0]
                    and b"ntracked working tree file" in results[1][0][2]):
                different = []
                excused["git overwrites an untracked file, ngit refuses"] += 1
            if sparse and "err" in different:
                a, b = (STALE.sub(b"", r[0][2]) for r in results)
                if a == b:
                    different.remove("err")
                    excused["sparse stale-file warning"] += 1
            if kept:
                excused["git drops an unstaged change, ngit keeps it"] += 1
            where = "%s step %d %s after %s" % (name, step, " ".join(command), history[-2:])
            if gone:
                losses.append("%s lost %s" % (where, gone))
            if different:
                differences.append(report(where, different, results))
                if keep:
                    saved = "%s/%s-%d" % (keep, name, step)
                    shutil.rmtree(saved, ignore_errors=True)
                    shutil.copytree(repo, saved, symlinks=True)
                    with open(saved + ".cmd", "w") as stream:
                        stream.write(repr(command))
            history.append(" ".join(command))
            shutil.rmtree(repo)
            os.rename(scratch + "/g", repo)
    return differences, losses, excused


def report(where, different, results):
    lines = ["%s: %s" % (where, different)]
    (git_run, a), (ngit_run, b) = results
    if "wt" in different:
        lines.append("   wt " + str({p: (a["wt"].get(p, b"-")[-30:], b["wt"].get(p, b"-")[-30:])
                                     for p in set(a["wt"]) | set(b["wt"])
                                     if a["wt"].get(p) != b["wt"].get(p)}))
    if "out" in different or "err" in different:
        for label, r in (("git", git_run), ("ngit", ngit_run)):
            lines.append("   %s %r %r" % (label, r[1][-250:], r[2][-350:]))
    return "\n".join(lines)


def run_seeds(seeds, modes, ngit, jobs, keep):
    differences, losses, excused = [], [], collections.Counter()
    with concurrent.futures.ThreadPoolExecutor(jobs) as pool:
        work = [pool.submit(one_seed, seed, sparse, ngit, keep)
                for sparse in modes for seed in seeds]
        for future in work:
            d, l, e = future.result()
            differences += d
            losses += l
            excused += e
    return differences, losses, excused


def control():
    """A ngit that also deletes untracked files must be caught both ways."""
    with tempfile.TemporaryDirectory(prefix="merge-mix-control-") as scratch:
        broken = scratch + "/broken-ngit"
        with open(broken, "w") as stream:
            stream.write('#!/bin/sh\n"%s" "$@"\nrc=$?\nrm -f new u.o a/1 top\nexit $rc\n' % NGIT)
        os.chmod(broken, 0o755)
        differences, losses, _ = run_seeds(range(1, 3), [False], broken, 2, None)
    if not differences or not losses:
        raise SystemExit("negative control: deleted files went unnoticed (%d differences, "
                         "%d losses)" % (len(differences), len(losses)))
    print("control: caught %d differences and %d losses" % (len(differences), len(losses)))


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--seed", type=int, default=1, help="first seed")
    parser.add_argument("--count", type=int, default=8, help="seeds per mode")
    parser.add_argument("--mode", choices=("sparse", "nosparse", "both"), default="both")
    parser.add_argument("--jobs", type=int, default=2)
    parser.add_argument("--keep", help="save the repository of each differing step here")
    parser.add_argument("--no-control", action="store_true")
    args = parser.parse_args()
    modes = {"sparse": [True], "nosparse": [False], "both": [True, False]}[args.mode]
    if args.keep:
        os.makedirs(args.keep, exist_ok=True)
    if not args.no_control:
        control()
    seeds = range(args.seed, args.seed + args.count)
    differences, losses, excused = run_seeds(seeds, modes, NGIT, args.jobs, args.keep)
    for text in differences:
        print("DIFFERENT " + text)
    for text in losses:
        print("DATA LOSS " + text)
    print("merge-mix: %d seeds in %d mode(s), %d steps: %d different, %d data losses, excused %s"
          % (args.count, len(modes), args.count * len(modes) * STEPS, len(differences),
             len(losses), dict(excused)))
    return 1 if differences or losses else 0


if __name__ == "__main__":
    sys.exit(main())
