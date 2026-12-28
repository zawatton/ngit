#!/usr/bin/env python3
"""Differential tests for blame ignore-revision options."""
import argparse, os, random, subprocess, tempfile, time
import re

ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x")


def run(program, repo, args):
    p = subprocess.run([program] + args, cwd=repo, env=ENV, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=20)
    out = re.sub(rb"(Not Committed Yet) \d{4}-\d\d-\d\d \d\d:\d\d:\d\d [+-]\d{4}",
                 rb"\1 NOW", p.stdout)
    out = re.sub(rb"((?:author|committer)-time) 2\d{9}", rb"\1 NOW", out)
    return p.returncode, out, p.stderr


def case(seed, number, ngit, keep):
    r = random.Random(seed)
    tmp = tempfile.mkdtemp(prefix="blame-ignore-")
    repo = tmp
    failed = False
    try:
        def git(*args):
            code, out, err = run("git", repo, list(args))
            if code:
                raise RuntimeError(err.decode("utf-8", "replace"))
            return out
        git("init", "-q", "-b", "main")
        lines = ["item-%02d value-%d;" % (i, r.randrange(30)) for i in range(r.randrange(1, 16))]
        eol = r.choice(["\n", "\r\n"])
        def save(values, final=True):
            with open(os.path.join(repo, "f é.c"), "wb") as f:
                f.write((eol.join(values) + (eol if final else "")).encode())
        save(lines)
        git("add", "-A"); git("commit", "-qm", "base")
        changed = list(lines)
        for _ in range(r.randrange(1, 4)):
            kind = r.choice(["change", "indent", "move", "split", "join", "copy"])
            if kind == "change" and changed:
                i = r.randrange(len(changed)); changed[i] = "edited-%d words-%d;" % (i, r.randrange(30))
            elif kind == "indent" and changed:
                i = r.randrange(len(changed)); changed[i] = "  " + changed[i]
            elif kind == "move" and len(changed) > 1:
                i = r.randrange(len(changed)); changed.insert(r.randrange(len(changed)), changed.pop(i))
            elif kind == "split" and changed:
                i = r.randrange(len(changed)); changed[i:i+1] = [changed[i] + " left", "right " + changed[i]]
            elif kind == "join" and len(changed) > 1:
                i = r.randrange(len(changed)-1); changed[i:i+2] = [changed[i] + " " + changed[i+1]]
            elif kind == "copy" and changed:
                i = r.randrange(len(changed)); changed.insert(r.randrange(len(changed)+1), changed[i])
        save(changed, r.choice([True, True, False]))
        git("add", "-A"); git("commit", "-qm", "ignored edits")
        rev = git("rev-parse", "HEAD").decode().strip()
        if r.randrange(3) == 0:
            changed.insert(r.randrange(len(changed)+1), "later line %d;" % r.randrange(20))
            save(changed); git("add", "-A"); git("commit", "-qm", "later")
        file = "ignores.txt"
        with open(os.path.join(repo, file), "w", encoding="ascii") as f: f.write(rev + "\n# comment\n\n")
        setting = r.randrange(3)
        if setting == 1: git("config", "blame.ignoreRevsFile", file)
        options = [] if setting == 1 else (["--ignore-revs-file", file] if setting == 2
                                             else ["--ignore-rev=" + rev])
        if r.random() < .08: options += ["--no-ignore-revs-file", "--ignore-rev", rev]
        style = r.choice([[], ["-w"], ["-s"], ["-l"], ["-b"], ["-c"], ["-p"],
                          ["--line-porcelain"], ["--incremental"], ["-L", "1,+10"]])
        args = ["blame"] + style + options + ["--", "f é.c"]
        a, b = run("git", repo, args), run(ngit, repo, args)
        if a != b:
            failed = True
            return repo, "case %d seed %d: %s" % (number, seed, " ".join(args))
        return None, None
    finally:
        if not (keep and failed):
            import shutil; shutil.rmtree(repo, ignore_errors=True)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("ngit")
    p.add_argument("--seeds", type=int, required=True, help="first random seed")
    p.add_argument("--seconds", type=float, required=True)
    p.add_argument("--cases", type=int, default=1000)
    p.add_argument("--keep", action="store_true")
    a = p.parse_args()
    end = time.monotonic() + a.seconds
    n = 0; failures = []
    while time.monotonic() < end or n < a.cases:
        repo, failure = case(a.seeds + n, n, a.ngit, a.keep)
        if failure:
            failures.append(failure + (" [" + repo + "]" if a.keep else ""))
            print(failures[-1], flush=True)
        n += 1
    print("blame-ignore-random: %d cases, %d failures" % (n, len(failures)))
    return 1 if not n or failures else 0


if __name__ == "__main__":
    raise SystemExit(main())
