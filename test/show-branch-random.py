#!/usr/bin/env python3
"""Compare ngit cherry, whatchanged and show-branch with git on random histories.

Usage: show-branch-random.py NGIT [--seeds S[,S2|A-B]] [--seconds N] [--keep]
Exit status, standard output and standard error must be identical.
"""
import argparse, os, random, shutil, subprocess, sys, tempfile, time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x")


def run(argv, cwd, env=ENV):
    p = subprocess.run(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=60)
    return p.returncode, p.stdout, p.stderr


class Repo:
    def __init__(self, path, rng):
        self.path, self.rng, self.clock = path, rng, 1700000000
        self.branches, self.commits = ["main"], []
        self.git("init", "-q", "-b", "main", ".")

    def git(self, *args):
        if self.rng.random() < 0.7:
            self.clock += self.rng.choice([0, 1, 60, 60, -120, 3600])
        env = dict(ENV, GIT_AUTHOR_DATE="%d +0900" % self.clock,
                   GIT_COMMITTER_DATE="%d +0900" % self.clock)
        return run(["git"] + list(args), self.path, env)

    def write(self, name, text, mode="w"):
        full = os.path.join(self.path, name)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, mode) as f:
            f.write(text)

    def change(self):
        r = self.rng
        name = r.choice(["f", "g", "d/h", "i j", "k"])
        kind = r.randrange(10)
        full = os.path.join(self.path, name)
        if kind == 0 and os.path.exists(full):
            os.unlink(full)
        elif kind == 1 and os.path.exists(full):
            os.chmod(full, os.stat(full).st_mode ^ 0o111)
        elif kind == 2 and os.path.exists(full):
            self.git("mv", "-f", name, "m%d" % r.randrange(3))
        elif kind == 3:
            self.write(name, "\0bin%d\n" % r.randrange(5))
        elif kind == 4 and os.path.exists(full):
            self.write(name, "  \n", "a")
        else:
            self.write(name, "%d\n" % r.randrange(6), r.choice("wa"))

    def commit(self):
        r = self.rng
        if r.random() < 0.07:
            self.git("commit", "-q", "--allow-empty", "-m", "empty")
        else:
            self.change()
            self.git("add", "-A")
            subject = r.choice(["c%d" % len(self.commits), "same", "éè日本 %d" % len(self.commits),
                                "two\nlines", "fixup! c1", "[PATCH] x\n\nbody %d" % r.randrange(9)])
            self.git("commit", "-q", "--allow-empty", "--allow-empty-message", "-m", subject)
        self.note()

    def note(self):
        code, out, _ = self.git("rev-parse", "-q", "--verify", "HEAD")
        if code == 0:
            self.commits.append(out.decode().strip())

    def build(self):
        r = self.rng
        self.commit()
        for _ in range(r.randrange(4, 22)):
            op = r.randrange(12)
            if op == 0 and len(self.branches) < 6:
                name = r.choice(["topic", "dev", "a/b", "x", "y", "main2"])
                if name not in self.branches:
                    start = r.choice(self.commits)
                    if self.git("checkout", "-q", "-b", name, start)[0] == 0:
                        self.branches.append(name)
            elif op in (1, 2):
                self.git("checkout", "-q", r.choice(self.branches))
            elif op in (3, 4):
                others = r.sample(self.branches, min(len(self.branches), r.choice([1, 1, 1, 2, 3])))
                if self.git("merge", "-q", "--no-ff", "-m", "merge %s" % " ".join(others), *others)[0]:
                    if len(others) == 1 and r.random() < 0.8:
                        self.git("checkout", "--theirs", ".")
                        self.change()
                        self.git("add", "-A")
                        self.git("commit", "-q", "-m", "resolved")
                    else:
                        self.git("merge", "--abort")
                        self.git("reset", "-q", "--hard")
                self.note()
            elif op == 5:
                if self.git("cherry-pick", "--allow-empty", r.choice(self.commits))[0]:
                    self.git("cherry-pick", "--abort")
                    self.git("reset", "-q", "--hard")
                self.note()
            elif op == 6:
                if self.git("revert", "--no-edit", r.choice(self.commits))[0]:
                    self.git("revert", "--abort")
                    self.git("reset", "-q", "--hard")
                self.note()
            elif op == 7 and r.random() < 0.3:
                name = "o%d" % len(self.branches)
                if self.git("checkout", "-q", "--orphan", name)[0] == 0:
                    self.commit()
                    self.branches.append(name)
            elif op == 8 and r.random() < 0.4:
                self.git("tag", "-f", "-m", "t", r.choice(["v1", "topic", "v2"]), r.choice(self.commits))
            else:
                self.commit()
        if r.random() < 0.4:
            self.git("update-ref", "refs/remotes/origin/main", r.choice(self.commits))
            self.git("symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/main")
        if r.random() < 0.6:
            branch = r.choice(self.branches)
            self.git("config", "branch.%s.remote" % branch, r.choice([".", "."]))
            self.git("config", "branch.%s.merge" % branch,
                     "refs/heads/" + r.choice(self.branches + ["gone"]))
        for key, values, chance in (("log.showRoot", ["false", "true"], 0.2),
                                    ("showbranch.default", self.branches + ["--all", "--topics"], 0.15),
                                    ("color.showbranch", ["always", "false", "auto"], 0.1),
                                    ("log.abbrevCommit", ["true"], 0.1),
                                    ("i18n.logOutputEncoding", ["ISO-8859-1"], 0.05)):
            if r.random() < chance:
                self.git("config", "--add", key, r.choice(values))
        if r.random() < 0.1:
            self.git("checkout", "-q", "--detach", r.choice(self.commits))
        if r.random() < 0.03:
            self.git("checkout", "-q", "--orphan", "unborn")

    def rev(self):
        r = self.rng
        x = r.choice(self.branches + self.branches + self.commits + ["HEAD", "v1", "topic", "origin/main"])
        if r.random() < 0.15:
            x += r.choice(["~1", "~3", "^", "^2"])
        if r.random() < 0.02:
            x = "nope"
        return x


def cherry_args(repo):
    r = repo.rng
    args = r.sample(["-v", "--abbrev", "--abbrev=5", "--no-abbrev", "--abbrev=2", "-vv", "--verb"],
                    r.choice([0, 1, 1, 2]))
    if r.random() < 0.02:
        args.append(r.choice(["--bogus", "-x", "--abbrev=z", "-h"]))
    args += [repo.rev() for _ in range(r.choice([0, 1, 2, 2, 2, 3]))]
    return ["cherry"] + args


def whatchanged_args(repo):
    r = repo.rng
    options = ["-p", "--stat", "-m", "-c", "--cc", "--format=%h %s", "--oneline", "--since=1700000000",
               "-2", "-n5", "--root", "--name-status", "--numstat", "--name-only", "-s", "--raw",
               "--no-abbrev", "--abbrev=6", "--reverse", "--graph", "--first-parent", "--merges",
               "--no-merges", "--topo-order", "--date-order", "--full-history", "--parents",
               "--skip=1", "--decorate", "-M", "-w", "--summary", "--shortstat", "-z",
               "--left-right", "--full-diff", "--simplify-merges", "--no-walk", "-R",
               "--diff-filter=AM", "-S1", "--pretty=fuller", "--date=unix", "--no-patch"]
    args = r.sample(options, r.choice([0, 1, 1, 2, 3]))
    k = r.random()
    if k < 0.15:
        args.append("%s..%s" % (repo.rev(), repo.rev()))
    elif k < 0.22:
        args.append("%s...%s" % (repo.rev(), repo.rev()))
    elif k < 0.35:
        args += [repo.rev()]
    elif k < 0.42:
        args.append("--all")
    if r.random() < 0.2:
        args += ["--", r.choice(["f", "d", "g", "i j", "m0"])]
    return ["whatchanged"] + args


def show_branch_args(repo):
    r = repo.rng
    if r.random() < 0.12:
        spec = r.choice(["-g", "--reflog", "-g=3", "--reflog=4", "--reflog=3,1", "-g=2,1", "-g=30"])
        if spec[:3] == "-g=":
            spec = "-g" + spec[3:]
        args = [spec] + r.sample(["--list", "--no-name", "--sha1-name", "--color"], r.choice([0, 0, 1]))
        if r.random() < 0.7:
            args.append(r.choice(repo.branches + ["HEAD", "nope"]))
        return ["show-branch"] + args
    options = ["-r", "-a", "--current", "--topo-order", "--date-order", "--sparse", "--more=1",
               "--more=3", "--more=-1", "--list", "--merge-base", "--independent", "--no-name",
               "--sha1-name", "--topics", "--color", "--no-color", "--color=always", "--more",
               "--all", "--remotes", "--topo"]
    args = r.sample(options, r.choice([0, 0, 1, 1, 2]))
    for _ in range(r.choice([0, 0, 1, 2, 2, 3, 4])):
        k = r.random()
        if k < 0.1:
            args.append(r.choice(["*", "t*", "o?", "a/*", "heads/*", "v*", "*/main"]))
        elif k < 0.6:
            args.append(r.choice(repo.branches))
        else:
            args.append(repo.rev())
    if args and r.random() < 0.05:
        args.insert(r.randrange(len(args)), "--")
    if r.random() < 0.02:
        args.append(r.choice(["--bogus", "-x", "--more=z", "-h"]))
    return ["show-branch"] + args


MAKERS = {"cherry": cherry_args, "whatchanged": whatchanged_args, "show-branch": show_branch_args}


def one_seed(seed, ngit, keep, cases, commands):
    rng = random.Random(seed)
    top = tempfile.mkdtemp(prefix="sbr")
    repo = Repo(top, rng)
    repo.build()
    bad = []
    for case in range(cases):
        args = MAKERS[rng.choice(commands)](repo)
        want = run(["git"] + args, top)
        got = run([ngit] + args, top)
        if want != got:
            bad.append((case, args, want, got))
    for case, args, want, got in bad:
        print("seed %d case %d: %s" % (seed, case, " ".join(repr(a) for a in args)))
        for label, value in zip(("status", "stdout", "stderr"), zip(want, got)):
            if value[0] != value[1]:
                print("  %s git  %r" % (label, value[0] if label == "status" else value[0][:300]))
                print("  %s ngit %r" % (label, value[1] if label == "status" else value[1][:300]))
    if bad and keep:
        print("kept", top)
    else:
        shutil.rmtree(top)
    return cases, len(bad)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--cases", type=int, default=20)
    parser.add_argument("--commands", default="cherry,whatchanged,show-branch")
    parser.add_argument("--keep", action="store_true")
    a = parser.parse_args()
    seeds = []
    for part in a.seeds.split(","):
        lo, _, hi = part.partition("-")
        seeds += range(int(lo), int(hi or lo) + 1)
    ngit = os.path.abspath(a.ngit)
    commands = a.commands.split(",")
    start, total, failed, seed_count, n = time.time(), 0, 0, 0, 0
    while True:
        if n < len(seeds):
            seed = seeds[n]
        elif a.seconds:
            seed = seeds[-1] + n - len(seeds) + 1
        else:
            break
        if a.seconds and time.time() - start > a.seconds:
            break
        cases, bad = one_seed(seed, ngit, a.keep, a.cases, commands)
        total, failed, seed_count, n = total + cases, failed + bad, seed_count + 1, n + 1
        sys.stdout.flush()
    print("%d seeds (%d..%d), %d cases, %d differences" % (seed_count, seeds[0], seed, total, failed))
    return 1 if failed or not total else 0


if __name__ == "__main__":
    sys.exit(main())
