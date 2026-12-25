#!/usr/bin/env python3
"""Compare `git blame` and `git diff -U0` with ngit on random histories.

usage: blame-random.py [SEED] [--count N] [--negative]

The histories are full of repeated lines, moved and duplicated blocks, edits
at both ends, missing final newlines, CRLF, rewrites, merges and renames,
which is where an incremental diff can go wrong.  Every fourth history is a
long file with several distant edits per commit, so that stretches between
edits are shared, moved, duplicated and deleted.  Any difference in stdout,
stderr or status is a failure.  Blame's -C and -M are not part of ngit.
--negative breaks copies of the diff code and requires failures.
"""
import os, random, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x")


def run(program, repo, args, date=None):
    env = ENV
    if date is not None:
        env = dict(ENV, GIT_AUTHOR_DATE="%d +0000" % date, GIT_COMMITTER_DATE="%d +0000" % date)
    p = subprocess.run([program] + args, cwd=repo, env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=100)
    out = p.stdout
    if b"Not Committed Yet" in out or b"not.committed.yet" in out:
        # The clock differs between the runs.
        out = re.sub(rb"(Not Committed Yet) \d{4}-\d\d-\d\d \d\d:\d\d:\d\d \+0000", rb"\1 NOW", out)
        out = re.sub(rb"((?:author|committer)-time) 2\d{9}", rb"\1 NOW", out)
    return (p.returncode, out, p.stderr)


def line(r):
    roll = r.random()
    if roll < 0.55:
        return r.choice(["", "", "}", "}", "x", "{", "  return;", "    x", "end", "  "])
    if roll < 0.75:
        return "%sfn%d() {" % (r.choice(["", "  ", "\t"]), r.randrange(8))
    return "%sv%d = %d;" % (" " * r.randrange(0, 9, 2), r.randrange(40), r.randrange(10))


def block(r, n):
    return [line(r) for _ in range(n)]


def edit(r, lines):
    lines = list(lines)
    if r.random() < 0.04:
        return block(r, max(1, len(lines)))
    for _ in range(r.choice([1, 1, 1, 2, 2, 4])):
        n = len(lines)
        at = r.choice([0, n, r.randrange(n + 1), r.randrange(n + 1), r.randrange(n + 1)])
        k = r.choice([1, 1, 2, 3, 6, 20])
        kind = r.choice(["ins", "del", "change", "move", "dup", "space"])
        if kind == "ins":
            lines[at:at] = block(r, k)
        elif kind == "del":
            del lines[at:at + k]
        elif kind == "change":
            lines[at:at + k] = block(r, r.randrange(1, k + 2))
        elif kind == "move":
            part = lines[at:at + k]
            del lines[at:at + k]
            to = r.randrange(len(lines) + 1)
            lines[to:to] = part
        elif kind == "dup":
            part = lines[at:at + k]
            to = r.choice([at, r.randrange(n + 1)])
            lines[to:to] = part
        else:
            lines[at:at + k] = [("  " + s if r.random() < 0.5 else s.strip()) for s in lines[at:at + k]]
    return lines or ["x"]


def distinct(r, n):
    """A stretch of mostly different lines, as real files have."""
    return [line(r) if r.random() < 0.4 else "item%d(%d);" % (r.randrange(10 ** 6), i % 7)
            for i in range(n)]


def distant(r, lines):
    """Change several places far apart."""
    lines = list(lines)
    for _ in range(r.randrange(2, 7)):
        n = len(lines)
        at = r.choice([0, n, r.randrange(n + 1), r.randrange(n + 1), r.randrange(n + 1)])
        kind = r.choice(["edit", "edit", "edit", "move", "dup", "del", "space"])
        k = r.randrange(200, 800)
        if kind == "edit":
            lines[at:at + r.choice([0, 1, 3, 30])] = block(r, r.choice([0, 1, 2, 20]))
        elif kind == "move":
            part = lines[at:at + k]
            del lines[at:at + k]
            to = r.randrange(len(lines) + 1)
            lines[to:to] = part
        elif kind == "dup" and n < 7000:
            part = lines[at:at + k]
            to = r.choice([at, at + len(part), r.randrange(n + 1)])
            lines[to:to] = part
        elif kind == "del" and n > 2000:
            del lines[at:at + k]
        elif kind == "space":
            lines[at:at + 5] = [("  " + s if r.random() < 0.5 else s.strip()) for s in lines[at:at + 5]]
    return lines or ["x"]


def write(repo, name, lines, eol, final):
    with open(os.path.join(repo, name), "wb") as f:
        f.write((eol.join(lines) + (eol if final else "")).encode())


def history(r, repo, big=False):
    """Build a repository; return (file name, a middle revision)."""
    git = lambda *a: run("git", repo, list(a), date=clock[0])
    clock = [1000000000]
    git("init", "-q", "-b", "main")
    size = r.choice([3, 8, 30, 60, 150, 400, 400, 1200, 3000])
    name, lines, eol = "f.c", block(r, size), r.choice(["\n", "\n", "\n", "\r\n"])
    change = edit
    if big:
        lines, change = distinct(r, r.randrange(2000, 6001)), distant

    def commit(msg):
        clock[0] += 100
        git("add", "-A")
        git("commit", "-q", "--allow-empty", "-m", msg)

    def save(content):
        write(repo, name, content, eol, r.random() < 0.85)

    save(lines)
    commit("start")
    for i in range(r.randrange(4, 14)):
        roll = r.random()
        if roll < 0.12:
            git("checkout", "-q", "-b", "side%d" % i)
            side = change(r, lines)
            save(side)
            commit("side")
            git("checkout", "-q", "main")
            lines = change(r, lines)
            save(lines)
            commit("main")
            clock[0] += 100
            git("merge", "-q", "--no-ff", "--no-commit", "-s", "ours", "side%d" % i)
            cut1, cut2 = r.randrange(len(lines) + 1), r.randrange(len(side) + 1)
            lines = r.choice([lines[:cut1] + side[cut2:], side, lines]) or ["x"]
            save(lines)
            commit("merge")
        elif roll < 0.18:
            new = "g%d.c" % i
            git("mv", name, new)
            name = new
            if r.random() < 0.5 and len(lines) > 20:
                lines = lines[:]
                lines[len(lines) // 2] = line(r)
                save(lines)
            commit("rename")
        else:
            lines = change(r, lines)
            save(lines)
            commit("edit %d" % i)
    mid = "HEAD~%d" % r.randrange(0, 3)
    if r.random() < 0.5:
        save(change(r, lines))
    return name, mid


def case(seed, ngit):
    """Return (failures, comparisons) of one history."""
    r = random.Random(seed)
    with tempfile.TemporaryDirectory(prefix="blame-random-") as repo:
        name, mid = history(r, repo, seed % 4 == 3)
        with open(os.path.join(repo, name), "rb") as f:
            count = max(1, f.read().count(b"\n"))
        a = r.randrange(1, count + 1)
        span = "%d,+%d" % (a, r.randrange(1, 30))
        commands = [["blame", name], ["blame", "-w", name], ["blame", "-p", "HEAD", "--", name],
                    ["blame", "-w", "--line-porcelain", "-L", span, "HEAD", "--", name],
                    ["blame", "-L", span, "HEAD", "--", name],
                    ["blame", mid, "--", name], ["blame", "-w", mid, "--", name],
                    ["diff", "-U0", "HEAD~2", "HEAD"], ["diff", "-U0", "-w", "HEAD~3"],
                    ["log", "-p", "-U0", "--cc", "--format=%s", "-3"]]
        bad = ["seed %d: %s" % (seed, " ".join(args)) for args in commands
               if run(ngit, repo, args) != run("git", repo, args)]
        return bad, len(commands)


def suite(seeds, ngit):
    with ThreadPoolExecutor(max_workers=4) as pool:
        results = list(pool.map(lambda s: case(s, ngit), seeds))
    return sum((x[0] for x in results), []), sum(x[1] for x in results)


def broken(tmp, label, changes):
    """Copy the tree, apply CHANGES to the module, build, return its ngit."""
    tree = os.path.join(tmp, label)
    shutil.copytree(ROOT, tree, symlinks=True,
                    ignore=shutil.ignore_patterns(".git", "*.elc", ".elc-stamp", "nl-ffi-cache", "test"))
    for name, old, new in changes:
        module = os.path.join(tree, "lisp", name)
        with open(module) as f:
            text = f.read()
        assert old in text, "negative control is out of date: " + old
        with open(module, "w") as f:
            f.write(text.replace(old, new))
    env = dict(ENV)
    env.setdefault("NGIT_NELISP_ROOT", os.path.join(ROOT, "..", "nelisp"))
    subprocess.run(["sh", os.path.join(tree, "tools", "build-elc.sh")], env=env,
                   stdin=subprocess.DEVNULL, capture_output=True, check=True)
    return os.path.join(tree, "bin", "ngit")


def main():
    args = sys.argv[1:]
    negative = "--negative" in args
    if negative:
        args.remove("--negative")
    count = 24
    if "--count" in args:
        i = args.index("--count")
        count = int(args[i + 1])
        del args[i:i + 2]
    base = int(args[0]) if args else 1
    seeds = range(base * 1000, base * 1000 + count)
    ngit = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
    if not negative:
        bad, total = suite(seeds, ngit)
        for b in bad[:20]:
            print("FAIL " + b)
        print("blame-random: %d comparisons, %d failures" % (total, len(bad)))
        return 1 if bad else 0
    module = "ngit-blame-diff.el"
    small = (module, "(defconst ngit-blame-diff--window 100", "(defconst ngit-blame-diff--window 2")
    controls = [
        ("retry", [small], False),
        ("no-edge-check", [small, (module, "(and head (< (car reach)", "(and nil (< (car reach)"),
                           (module, "(and tail (> (cdr reach)", "(and nil (> (cdr reach)")], True),
        ("middle-counts", [(module, "(aref state 8) keys2", "(aref state 10) keys2"),
                           (module, "(aref state 10) keys1", "(aref state 8) keys1")], True),
        ("unmatched-chunk", [(module, "(string= needle (substring old i (+ i len))))))",
                              "t)))")], True),
        ("no-tail-trim", [("ngit-xdiff.el", "(if (= dropped 0)", "(if t")], True),
    ]
    status = 0
    with tempfile.TemporaryDirectory(prefix="blame-negative-") as tmp:
        for label, changes, must_fail in controls:
            bad = suite(seeds, broken(tmp, label, changes))[0]
            ok = bool(bad) == must_fail
            status |= not ok
            print("%s %s: %d failures" % ("ok" if ok else "NOT OK", label, len(bad)))
    return status


if __name__ == "__main__":
    sys.exit(main())
