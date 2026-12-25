#!/usr/bin/env python3
"""Compare the ahead/behind counts of `branch -v` on histories whose clocks disagree.

usage: ahead-behind-random.py [SEED] [--count N]
"""
import os, random, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")


def run(program, repo, args, data=None):
    p = subprocess.run([program] + args, cwd=repo, env=ENV, input=data or b"",
                       capture_output=True, timeout=100)
    return p.returncode, p.stdout, p.stderr


def case(top, seed):
    r = random.Random(seed)
    repo = os.path.join(top, str(seed))
    os.mkdir(repo)
    run("git", repo, ["init", "-q", "-b", "main"])
    count, skew = r.randrange(8, 40), r.choice([0, 1, 5, 40])
    text = ""
    for i in range(1, count + 1):
        when = 1700000000 + (i + r.randrange(-skew, skew + 1)) * 10 // r.choice([1, 1, 10])
        parents = r.sample(range(max(1, i - 6), i), min(i - 1, r.choice([1, 1, 1, 2])))
        text += "commit refs/x/%d\nmark :%d\ncommitter a <a@b> %d +0000\ndata 1\nm\n" % (i, i, when)
        text += "".join("%s :%d\n" % ("merge" if k else "from", p) for k, p in enumerate(parents)) + "\n"
    config = '[remote "o"]\n\turl = .\n\tfetch = +refs/heads/*:refs/remotes/o/*\n'
    for b in range(8):
        for ref in ("refs/heads/b%d" % b, "refs/remotes/o/b%d" % b):
            text += "reset %s\nfrom :%d\n\n" % (ref, r.randrange(1, count + 1))
        config += '[branch "b%d"]\n\tremote = o\n\tmerge = refs/heads/b%d\n' % (b, b)
    status, _, err = run("git", repo, ["fast-import", "--quiet"], text.encode())
    assert status == 0, err
    with open(os.path.join(repo, ".git", "config"), "a") as f:
        f.write(config)
    ngit = os.path.join(ROOT, "bin", "ngit")
    return seed, run("git", repo, ["branch", "-v"]), run(ngit, repo, ["branch", "-v"])


def main():
    args = sys.argv[1:]
    count = 150
    if "--count" in args:
        at = args.index("--count")
        count = int(args[at + 1])
        del args[at:at + 2]
    base = int(args[0]) if args else 1
    failures = 0
    with tempfile.TemporaryDirectory(prefix="ahead-behind-") as top:
        with ThreadPoolExecutor(4) as pool:
            seeds = range(base * 1000, base * 1000 + count)
            for seed, a, b in pool.map(lambda s: case(top, s), seeds):
                if a != b:
                    failures += 1
                    print("DIFF", seed, "\n  git ", a, "\n  ngit", b)
    print("ahead-behind-random: %d histories, %d differences" % (count, failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
