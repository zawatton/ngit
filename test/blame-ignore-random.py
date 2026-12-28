#!/usr/bin/env python3
"""Differential tests for blame ignore-revision options."""
import argparse, os, random, subprocess, tempfile, time
import re
from concurrent.futures import ThreadPoolExecutor, as_completed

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
                raise RuntimeError("git %r exited %d: %r" %
                                   (args, code, err.decode("utf-8", "replace")))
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
        if changed == lines:
            changed[0] += " touched"
        save(changed, r.choice([True, True, False]))
        git("add", "-A"); git("commit", "-qm", "ignored edits")
        rev = git("rev-parse", "HEAD").decode().strip()
        if r.randrange(3) == 0:
            changed.insert(r.randrange(len(changed)+1), "later line %d;" % r.randrange(20))
            save(changed); git("add", "-A"); git("commit", "-qm", "later")
        ignored = [rev]
        # More edits on top, on one line of history or on two that are merged.
        for turn in range(r.choice([0, 0, 1, 3])):
            side = r.random() < .4
            if side:
                git("checkout", "-q", "-b", "side%d" % turn, "HEAD~1")
                other = open(os.path.join(repo, "f é.c"), encoding="utf-8", newline="").read().split(eol)
                other[r.randrange(len(other))] += " side%d" % r.randrange(9)
                save(other); git("commit", "-qam", "side")
                ignored.append(git("rev-parse", "HEAD").decode().strip())
                git("checkout", "-q", "main")
                git("merge", "-q", "-s", "ours", "-m", "merge", "side%d" % turn)
                changed.insert(r.randrange(len(changed) + 1), r.choice(other))
            for _ in range(r.randrange(1, 4)):
                i = r.randrange(len(changed))
                changed[i] = r.choice([changed[i].upper(), " " + changed[i], changed[i] + " t%d" % turn,
                                       "fresh %d text" % r.randrange(99), changed[i - 1]])
            save(changed + ["end %d" % turn]); changed.append("end %d" % turn)
            git(*(("commit", "-q", "--amend", "-am", "merge") if side else ("commit", "-qam", "more")))
            if r.random() < .6: ignored.append(git("rev-parse", "HEAD").decode().strip())
        if r.random() < .1: ignored.append(git("rev-list", "--max-parents=0", "HEAD").decode().split()[0])
        file = "ignores.txt"
        with open(os.path.join(repo, file), "w", encoding="ascii") as f:
            f.write("\n".join(ignored) + " # last\n# comment\n\n")
        if r.random() < .4: git("config", "blame.markIgnoredLines", "true")
        if r.random() < .4: git("config", "blame.markUnblamableLines", "true")
        setting = r.randrange(3)
        if setting == 1: git("config", "blame.ignoreRevsFile", file)
        options = ([] if setting == 1 else ["--ignore-revs-file", file] if setting == 2
                   else ["--ignore-rev=" + one for one in ignored])
        if r.random() < .08: options += ["--no-ignore-revs-file", "--ignore-rev", rev]
        style = r.choice([[], ["-w"], ["-s"], ["-l"], ["-b"], ["-c"], ["-p"],
                          ["--line-porcelain"], ["--incremental"], ["-L", "1,+10"]])
        args = ["blame"] + style + options + ["--", "f é.c"]
        a, b = run("git", repo, args), run(ngit, repo, args)
        if a != b:
            failed = True
            if a[0] != b[0]: detail = "exit %d vs %d" % (a[0], b[0])
            elif a[2] != b[2]: detail = "stderr differs"
            else:
                al, bl = a[1].splitlines(), b[1].splitlines()
                at = next((i for i, pair in enumerate(zip(al, bl)) if pair[0] != pair[1]),
                          min(len(al), len(bl)))
                x = al[at].decode("utf-8", "replace") if at < len(al) else "<EOF>"
                y = bl[at].decode("utf-8", "replace") if at < len(bl) else "<EOF>"
                detail = "stdout line %d git=%r ngit=%r" % (at + 1, x[:90], y[:90])
            return repo, "case %d seed %d: %s (%s)" % (number, seed, " ".join(args), detail)
        return None, None
    except Exception as exc:
        failed = True
        return repo, "case %d seed %d setup: %s: %s" % (
            number, seed, type(exc).__name__, repr(exc)[:160])
    finally:
        if not (keep and failed):
            import shutil; shutil.rmtree(repo, ignore_errors=True)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("ngit")
    p.add_argument("--seeds", type=int, required=True, help="first random seed")
    p.add_argument("--seconds", type=float, required=True)
    p.add_argument("--cases", type=int, default=1000)
    p.add_argument("--report", help="write every differential failure to this file")
    p.add_argument("--keep", action="store_true")
    a = p.parse_args()
    a.ngit = os.path.abspath(a.ngit)
    end = time.monotonic() + a.seconds
    n = 0; failures = []
    with ThreadPoolExecutor(max_workers=4) as pool:
      while time.monotonic() < end or n < a.cases:
        batch = max(1, min(64, max(a.cases - n, 0)))
        futures = [pool.submit(case, a.seeds + n + i, n + i, a.ngit, a.keep)
                   for i in range(batch)]
        for future in as_completed(futures):
            repo, failure = future.result()
            if failure:
                failures.append(failure + (" [" + repo + "]" if a.keep else ""))
                if len(failures) <= 25: print(failures[-1], flush=True)
        n += batch
    print("blame-ignore-random: %d cases, %d failures" % (n, len(failures)))
    if a.report:
        with open(a.report, "w", encoding="utf-8") as f:
            f.write("\n".join(failures) + ("\n" if failures else ""))
    return 1 if not n or failures else 0


if __name__ == "__main__":
    raise SystemExit(main())
