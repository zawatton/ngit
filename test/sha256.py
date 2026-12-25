#!/usr/bin/env python3
"""Compare ngit with Git in SHA-256 repositories.

Usage: test/sha256.py [init|local|work|gc|nested|transport|packed|random|widths|bundle|commands|history|thin|http|refuse|negative]...
The same steps run with git and ngit in separate fresh repositories; stdout,
stderr, status, refs and the index must match, and Git must accept what ngit
wrote.  NGIT names the ngit program.
"""
import importlib.util
import os
import random
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
NGIT = os.environ.get("NGIT") or os.path.join(HERE, "..", "bin", "ngit")
GIT = "git"
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="A", GIT_PAGER="cat",
           GIT_AUTHOR_EMAIL="a@example.com", GIT_COMMITTER_NAME="C",
           GIT_COMMITTER_EMAIL="c@example.com", GIT_EDITOR="true",
           GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000")
for name in ("GIT_DEFAULT_HASH", "GIT_DIR", "GIT_WORK_TREE"):
    ENV.pop(name, None)

failures = []
checks = 0


def run(tool, args, cwd, data=None, env=None):
    r = subprocess.run([tool] + args, cwd=cwd, input=data, env=env or ENV,
                       capture_output=True, timeout=60)
    return r.returncode, r.stdout, r.stderr


class Pair:
    """Twin repositories: one driven by git, one by ngit."""

    def __init__(self, base, name):
        # One level down, so that "../x" differs between the two.
        self.dirs = [os.path.join(base, name, "git", "r"),
                     os.path.join(base, name, "ngit", "r")]
        for d in self.dirs:
            os.makedirs(d)

    def both(self, command, data=None, env=None, quiet_err=False):
        global checks
        checks += 1
        args = command.split(" ") if isinstance(command, str) else command
        a = run(GIT, args, self.dirs[0], data, env)
        b = run(NGIT, args, self.dirs[1], data, env)
        a, b = [(rc, o.replace(self.dirs[0].encode(), b"ROOT"),
                 e.replace(self.dirs[0].encode(), b"ROOT"))
                for rc, o, e in (a,)][0], (b[0],
                 b[1].replace(self.dirs[1].encode(), b"ROOT"),
                 b[2].replace(self.dirs[1].encode(), b"ROOT"))
        sides = [os.path.dirname(d).encode() for d in self.dirs]
        a = (a[0],) + tuple(x.replace(sides[0], b"SIDE") for x in a[1:])
        b = (b[0],) + tuple(x.replace(sides[1], b"SIDE") for x in b[1:])
        if quiet_err:
            a, b = a[:2], b[:2]
        if a != b:
            failures.append("%s\n   git  %r\n   ngit %r" % (
                " ".join(args), tuple(x[:300] if x != a[0] else x for x in a),
                tuple(x[:300] if x != b[0] else x for x in b)))
        return a[0]

    def write(self, path, text):
        for d in self.dirs:
            full = os.path.join(d, path)
            os.makedirs(os.path.dirname(full), exist_ok=True)
            with open(full, "w") as f:
                f.write(text)
            os.utime(full, (1600000000, 1600000000))

    def git(self, command):
        """Run git in both, to set up states."""
        for d in self.dirs:
            subprocess.run([GIT] + command.split(" "), cwd=d, env=ENV,
                           capture_output=True, check=True)

    def state(self, label):
        """Refs and index as Git reads them, and a full check of ngit's side."""
        global checks
        for command in ("for-each-ref", "ls-files -s -t", "cat-file --batch-check --batch-all-objects",
                        "symbolic-ref HEAD", "log -g --format=%H%x20%gs HEAD", "config -l --local"):
            a = run(GIT, command.split(" "), self.dirs[0])
            b = run(GIT, command.split(" "), self.dirs[1])
            checks += 1
            a, b = [(r[0], r[1].replace(os.path.dirname(d).encode(), b"SIDE"))
                    for r, d in zip((a, b), self.dirs)]
            if a[:2] != b[:2]:
                failures.append("%s: state %s\n   %r\n   %r" % (
                    label, command, a[1][:400], b[1][:400]))
        r = run(GIT, ["fsck", "--full", "--strict"], self.dirs[1])
        checks += 1
        if r[0] or b"error" in r[2]:
            failures.append("%s: fsck %r" % (label, r[2][:400]))


def part_init(base):
    p = Pair(base, "init")
    p.both("init --object-format=sha256 a")
    p.both("init --object-format sha256 --bare b")
    p.both("init --object-format=sha1 a")
    p.both("init a")
    p.both("init --object-format=sha384 c")
    env = dict(ENV, GIT_DEFAULT_HASH="sha256")
    p.both("init e", env=env)
    p.both("-c init.defaultObjectFormat=sha256 init f")
    for path in ("a/.git/config", "b/config", "e/.git/config", "f/.git/config",
                 "a/.git/HEAD"):
        a, b = [open(os.path.join(d, path), "rb").read() for d in p.dirs]
        if a != b:
            failures.append("init %s: %r %r" % (path, a, b))
    for command in ("-C a rev-parse --show-object-format",
                    "-C a rev-parse --show-object-format=storage",
                    "-C a rev-parse --git-dir", "-C a status", "-C a log",
                    "-C b rev-parse --is-bare-repository"):
        p.both(command)


def part_local(base):
    p = Pair(base, "local")
    p.both("init -q --object-format=sha256")
    p.write("a", "one\ntwo\nthree\n")
    p.write("dir/b", "b\n")
    p.write("dir/sub/c", "c\n" * 100)
    for command in (
            "status", "status --porcelain", "add -v .", "status", "status -s",
            "ls-files -s", "ls-tree --abbrev=12 HEAD", "write-tree",
            "commit -m first", "status", "log", "log --oneline",
            "log --format=%H%x20%h%x20%T%x20%t%x20%P", "rev-parse HEAD",
            "rev-parse --short HEAD", "rev-parse HEAD^{tree} HEAD:dir/b",
            "cat-file -t HEAD", "cat-file -p HEAD", "cat-file -p HEAD^{tree}",
            "cat-file -s HEAD:a", "ls-tree HEAD", "ls-tree -r -t -l HEAD",
            "ls-tree -r --abbrev HEAD", "hash-object a", "hash-object -w dir/b",
            "show", "show --stat --raw", "show-ref", "symbolic-ref HEAD",
            "for-each-ref", "branch topic", "branch -v", "tag light",
            "tag -a -m ann annotated", "show annotated", "rev-list --all",
            "rev-list --objects --all", "config extensions.objectformat"):
        p.both(command)
    # Git knows the empty tree without its being stored.
    empty = "6ef19b41225c5369f1c104d45d8d85efa9b057b53b14b4b9b939dd74decc5321"
    for command in ("diff --stat %s HEAD", "diff-tree -r %s HEAD", "ls-tree %s",
                    "commit-tree %s -m x"):
        p.both(command % empty)
    p.state("first")
    p.write("a", "one\ntwo changed\nthree\n")
    p.write("new", "n\n")
    for command in (
            "status", "diff", "diff --raw", "diff --stat", "diff --raw --abbrev=64",
            "add new", "diff --cached", "diff --cached --raw --full-index",
            "diff HEAD", "commit -a -m second", "log -p", "log --stat --oneline",
            "log --raw -1", "diff HEAD~1 HEAD", "diff --binary HEAD~1",
            "show HEAD~1:a", "rev-parse HEAD~1 HEAD^ topic annotated annotated^{}",
            "rev-list --count HEAD", "log --graph --all --oneline --decorate",
            "update-ref refs/heads/other HEAD~1", "for-each-ref --format=%(objectname)%(refname)%(objectname:short)",
            "update-ref -d refs/heads/other", "log -g", "commit --amend -m amended",
            "log -g --format=%h%x20%gs"):
        p.both(command)
    tree = run(GIT, ["rev-parse", "HEAD^{tree}"], p.dirs[0])[1].decode().strip()
    p.both("commit-tree -m made " + tree)
    p.both(["cat-file", "--batch"], data=b"HEAD\nHEAD:a\nmissing\n" + tree.encode() + b"\n")
    p.both(["cat-file", "--batch-check"], data=b"HEAD\ntopic\n" + b"0" * 64 + b"\n")
    p.both("rev-parse " + tree[:10])
    p.both("cat-file -t " + tree)
    p.state("second")
    os.remove(os.path.join(p.dirs[0], "dir/b"))
    os.remove(os.path.join(p.dirs[1], "dir/b"))
    for command in ("status", "diff", "add -A", "status", "commit -m third"):
        p.both(command)
    p.state("third")


def part_packed(base):
    """Objects in packs, refs packed, commit-graph: ngit reads what git made."""
    p = Pair(base, "packed")
    p.git("init -q --object-format=sha256")
    # Threaded delta search can give the two repositories different packs.
    p.git("config pack.threads 1")
    for i in range(30):
        p.write("f%d" % (i % 7), "line\n" * (i + 1) + "%d\n" % i)
        p.git("add -A")
        p.git("commit -q -m c%d" % i)
    p.git("tag -a -m t v1 HEAD~3")
    p.git("gc -q")
    commands = ("status", "log --oneline", "log -3 -p", "rev-parse HEAD v1",
                "log --stat -5", "diff HEAD~9 HEAD", "cat-file -p v1",
                "ls-tree -r HEAD", "for-each-ref", "show-ref", "rev-list --objects --all",
                "cat-file --batch-check --batch-all-objects",
                "cat-file --batch-all-objects --batch-check=%(objectname)%(objectsize:disk)%(deltabase)",
                "log --format=%h%x20%t")
    for command in commands:
        p.both(command)
    p.git("commit-graph write --reachable")
    for command in commands:
        p.both(command)
    p.write("f0", "after gc\n")
    for command in ("add f0", "commit -m after", "log --oneline -3", "status"):
        p.both(command)
    p.state("packed")


def part_random(base, seed=1):
    rng = random.Random(seed)
    p = Pair(base, "random")
    p.both("init -q --object-format=sha256")
    for i in range(40):
        name = "d%d/f%d" % (rng.randrange(3), rng.randrange(8))
        p.write(name, "".join("%d\n" % rng.randrange(20)
                              for _ in range(rng.randrange(1, 30))))
        p.both("add -A")
        p.both(rng.choice(("commit -q -m r%d" % i, "status -s", "diff --cached --raw",
                           "commit -m r%d" % i, "write-tree")))
        if i % 9 == 8:
            p.both(rng.choice(("branch b%d" % i, "tag t%d" % i, "log --oneline -5",
                               "log --stat -2")))
    p.state("random")


def part_work(base):
    """Branches, merges, conflicts, rebase, stash, notes and plumbing."""
    p = Pair(base, "work")
    p.both("init -q --object-format=sha256")
    p.write("a", "1\n2\n3\n4\n5\n6\n7\n8\n")
    p.write("d/b", "b\n")
    for command in ("add .", "commit -qm base", "switch -c side", "switch master"):
        p.both(command)
    p.write("a", "1\n2\n3\n4\n5\n6\n7\nmaster\n")
    p.both("commit -qam on-master")
    p.both("switch side")
    p.write("a", "side\n2\n3\n4\n5\n6\n7\n8\n")
    for command in ("commit -qam on-side", "merge master", "log --graph --oneline",
                    "show --cc", "merge-base master side", "describe --always",
                    "reset --hard HEAD~1", "cherry-pick master", "revert --no-edit HEAD",
                    "reset --soft HEAD~2", "status", "reset --hard", "switch master",
                    "switch -c conflict"):
        p.both(command)
    p.write("a", "clash\n")
    p.both("commit -qam clash")
    for command in ("merge side", "status", "status --porcelain=v2", "ls-files -u",
                    "diff", "merge --abort", "status", "merge side"):
        p.both(command, quiet_err=False)
    p.write("a", "resolved\n")
    for command in ("add a", "commit -m merged", "log --oneline --graph", "status"):
        p.both(command)
    p.state("merge")
    p.both("switch -c rb side")
    p.write("new", "new\n")
    for command in ("add new", "commit -qm new", "rebase master", "log --oneline -5",
                    "rm new", "status", "restore --staged --worktree new",
                    "mv new moved", "status -s", "commit -qm moved"):
        p.both(command)
    p.write("moved", "changed\n")
    for command in ("stash", "stash list", "stash show -p", "status", "stash pop",
                    "stash push -m two", "stash apply", "stash drop", "checkout -- moved",
                    "notes add -m note", "notes list", "log -1", "notes show",
                    "tag -a -m ann v1", "describe", "describe --long HEAD",
                    "blame a", "grep resolved", "grep new HEAD",
                    "name-rev HEAD~1", "shortlog HEAD", "reflog",
                    "diff-tree -r HEAD~1 HEAD", "diff-tree -p HEAD", "diff-index HEAD",
                    "diff-files", "format-patch -1 --stdout", "clean -n",
                    "read-tree HEAD", "update-index --refresh"):
        p.both(command)
    blob = run(GIT, ["rev-parse", "HEAD:a"], p.dirs[0])[1].decode().strip()
    p.both("update-index --add --cacheinfo 100644," + blob + ",made")
    p.both(["mktree"], data=("100644 blob %s\tx\n" % blob).encode())
    head = run(GIT, ["rev-parse", "HEAD"], p.dirs[0])[1].decode().strip()
    p.both(["mktag"], data=("object %s\ntype commit\ntag m\ntagger C <c@example.com>"
                            " 1700000000 +0000\n\nm\n" % head).encode())
    p.both("status")
    p.state("work")


def part_gc(base):
    """ngit packs, packs refs and checks; Git reads what it wrote."""
    p = Pair(base, "gc")
    p.both("init -q --object-format=sha256")
    for i in range(12):
        p.write("f%d" % (i % 3), "line\n" * 50 + "%d\n" % i)
        p.both("add -A")
        p.both("commit -qm c%d" % i)
    p.both("tag -a -m t v1 HEAD~3")
    p.both("branch other HEAD~5")
    for command in ("fsck", "pack-refs --all", "show-ref -d", "for-each-ref",
                    "repack -adq", "fsck --full", "log --oneline", "count-objects"):
        p.both(command)
    p.state("repack")
    p.write("f0", "more\n")
    for command in ("commit -qam more", "gc -q", "fsck", "log --stat -3",
                    "cat-file --batch-check --batch-all-objects", "status"):
        p.both(command)
    p.state("gc")
    d = p.dirs[1]
    pack_dir = os.path.join(d, ".git", "objects", "pack")
    global checks
    for name in sorted(os.listdir(pack_dir)):
        if name.endswith(".idx"):
            r = run(GIT, ["verify-pack", "-v", os.path.join(pack_dir, name)], d)
            s = run(NGIT, ["verify-pack", "-v", os.path.join(pack_dir, name)], d)
            checks += 1
            if r[:2] != s[:2]:
                failures.append("verify-pack %s: %r %r" % (name, r, s[:2]))
    shutil.rmtree(os.path.join(p.dirs[1], ".git", "logs"), ignore_errors=True)
    shutil.rmtree(os.path.join(p.dirs[0], ".git", "logs"), ignore_errors=True)
    p.both("repack -a -d -q")
    p.both("fsck")
    p.state("repack -f")


def part_widths(base):
    """Places that read the raw index or an object name of a fixed width."""
    p = Pair(base, "widths")
    p.both("init -q --object-format=sha256")
    for i in range(6):
        p.write("f%d" % i, "".join("line %d of %d\n" % (j, i) for j in range(20)))
    p.both("add -A")
    p.both("commit -qm base")
    for command in ("grep line", "grep -l 'of 3'", "grep -c line -- f1 f2",
                    "update-index --assume-unchanged f1", "ls-files -v", "grep line",
                    "reset --hard", "ls-files -v", "mv f1 g1", "ls-files -v",
                    "update-index --assume-unchanged f2", "rm f2", "status -s",
                    "update-index --skip-worktree f3", "ls-files -t -v", "reset -q HEAD",
                    "status -s", "checkout -q -- .", "stash", "stash pop", "status -s",
                    "diff --no-index --abbrev=50 f4 f5", "diff --no-index --raw --abbrev=80 f4 f5",
                    "describe --always --abbrev=80", "for-each-ref --format=%(objectname:short=80)"):
        p.both(command)
    p.both("reset -q --hard")
    p.write("bin", "\0\1\2" * 100)
    p.both("add bin")
    patch = run(GIT, ["diff", "--binary", "--cached"], p.dirs[0])[1]
    p.both("reset -q --hard")
    for command in (["apply", "--index"], ["apply", "-R", "--index"]):
        p.both(command, data=patch)
        p.both("ls-files -s")
    p.write("late", "late\n")
    p.write("f0", "changed\n")
    p.both("add -N late")
    other = run(GIT, ["diff", "f0"], p.dirs[0])[1]
    p.both("checkout -q -- f0")
    p.both(["apply", "--cached"], data=other)
    p.both("ls-files -s")
    p.both("reset -q --hard")
    tree = run(GIT, ["rev-parse", "HEAD^{tree}"], p.dirs[0])[1].decode().strip()
    for command in ("read-tree " + tree, "ls-files -s", "rev-parse --shared-index-path",
                    "branch other", "switch -q other"):
        p.both(command)
    p.write("f0", "other\n")
    p.both("commit -qam other")
    for command in ("switch -q master", "fetch -q . other", "merge --no-commit --no-ff FETCH_HEAD", "merge --abort", "merge -q other",
                    "log --oneline"):
        p.both(command)
    for command in ("notes add -m one HEAD", "notes --ref=x add -m two HEAD",
                    "notes merge x", "notes merge --abort", "notes merge -s union x",
                    "log -1"):
        p.both(command)
    p.state("widths")


def part_bundle(base):
    """Bundle files of either format, made and read by both programs."""
    p = Pair(base, "bundle")
    p.git("init -q --object-format=sha256 ../old")
    p.git("-C ../old commit -q --allow-empty -m one")
    p.git("init -q ../short")
    p.git("-C ../short commit -q --allow-empty -m short")
    p.git("-C ../short bundle create ../short.bundle HEAD master")
    p.both("init -q --object-format=sha256")
    p.write("a", "a\n" * 40)
    for command in ("add a", "commit -qm a", "tag -a -m t v1", "commit -qm b --allow-empty",
                    "bundle create ../all.bundle --all",
                    "bundle create ../part.bundle HEAD~1..master",
                    "bundle create --version=2 ../two.bundle HEAD",
                    "bundle create --version=3 ../three.bundle HEAD",
                    "bundle verify ../all.bundle", "bundle verify ../part.bundle",
                    "bundle list-heads ../all.bundle", "bundle unbundle ../all.bundle",
                    "bundle verify ../short.bundle", "bundle unbundle ../short.bundle",
                    "clone -q ../all.bundle ../cloned", "-C ../cloned log --oneline --all",
                    "-C ../cloned config -l --local", "clone -q ../short.bundle ../cshort",
                    "-C ../cshort config -l --local", "ls-remote ../all.bundle",
                    "-C ../old fetch ../all.bundle master"):
        p.both(command)
    global checks
    for name in ("all", "part", "three"):
        a, b = [open(os.path.join(d, "..", name + ".bundle"), "rb").read().split(b"PACK")[0]
                for d in p.dirs]
        checks += 1
        if a != b:
            failures.append("bundle %s header: %r %r" % (name, a[:300], b[:300]))
        r = run(GIT, ["bundle", "verify", "../%s.bundle" % name], p.dirs[1])
        checks += 1
        if r[0]:
            failures.append("git verify of ngit's %s: %r" % (name, r))
    p.state("bundle")


def part_commands(base):
    """rerere, bisect, archive, sparse-checkout and the small plumbing."""
    p = Pair(base, "commands")
    p.both("init -q --object-format=sha256")
    for i in range(8):
        p.write("f%d" % (i % 3), "".join("%d %d\n" % (j, i) for j in range(12)))
        p.write("d/g%d" % (i % 2), "%d\n" % i)
        p.both("add -A")
        p.both("commit -qm c%d" % i)
    for command in ("bisect start", "bisect bad", "bisect good HEAD~7", "bisect log",
                    "bisect bad", "bisect good", "bisect log", "bisect reset",
                    "bisect start HEAD HEAD~6 --", "bisect skip", "bisect reset", "archive HEAD", "archive --format=tar --prefix=x/ HEAD d",
                    "archive --format=zip HEAD", "checkout-index -a -f",
                    "check-attr -a f0", "check-ignore -v f0",
                    "check-ref-format --branch @{-1}", "var GIT_AUTHOR_IDENT",
                    "merge-tree --write-tree HEAD HEAD~3",
                    "merge-tree HEAD~5 HEAD~2 HEAD", "unpack-file HEAD:f0",
                    "sparse-checkout init --cone", "sparse-checkout set d", "status",
                    "ls-files -t", "sparse-checkout list", "sparse-checkout add x",
                    "sparse-checkout reapply", "sparse-checkout disable", "status",
                    "sparse-checkout set --no-cone /f0", "ls-files -t",
                    "sparse-checkout disable"):
        if command.startswith("unpack-file"):
            # The name of the file is random in both programs.
            before = len(failures)
            p.both(command)
            del failures[before:]
            for d in p.dirs:
                for name in os.listdir(d):
                    if name.startswith(".merge_file_"):
                        os.remove(os.path.join(d, name))
            continue
        p.both(command)
    p.both("config rerere.enabled true")
    p.both("switch -qc side HEAD~2")
    p.write("f1", "side\n")
    p.both("commit -qam side")
    p.both("switch -qc main2 master")
    p.write("f1", "main\n")
    p.both("commit -qam main")
    for command in ("merge side", "rerere status", "rerere diff", "ls-files -u"):
        p.both(command)
    p.write("f1", "resolved\n")
    for command in ("rerere diff", "add f1", "commit -qm merged", "reset --hard HEAD~1",
                    "merge side", "status", "diff --cached", "rerere forget f1",
                    "rerere gc", "rerere clear", "merge --abort"):
        p.both(command)
    a, b = [sorted(os.listdir(os.path.join(d, ".git", "rr-cache")))
            for d in p.dirs]
    global checks
    checks += 1
    if a != b:
        failures.append("rr-cache: %r %r" % (a, b))
    p.state("commands")


def part_history(base):
    """Shallow and filtered clones and mail patches."""
    p = Pair(base, "history")
    p.git("init -q --object-format=sha256 ../src")
    for i in range(6):
        p.git("-C ../src commit -q --allow-empty -m c%d" % i)
    for d in p.dirs:
        for i in range(4):
            path = os.path.join(d, "..", "src", "f")
            with open(path, "a") as f:
                f.write("%d\n" % i)
            subprocess.run([GIT, "-C", "../src", "add", "f"], cwd=d, env=ENV, check=True)
            subprocess.run([GIT, "-C", "../src", "commit", "-qm", "f%d" % i], cwd=d,
                           env=ENV, check=True)
    p.git("-C ../src config uploadpack.allowfilter true")
    p.git("-C ../src config uploadpack.allowanysha1inwant true")
    p.git("-C ../src tag -a -m t v1 HEAD~2")
    for version in ("0", "2"):
        v = "-c protocol.version=%s " % version
        for command in ("clone -q --depth=2 file://SRC ../s", "-C ../s log --oneline",
                        "-C ../s fetch -q --deepen=2", "-C ../s log --oneline",
                        "-C ../s fetch -q --unshallow", "-C ../s log --oneline",
                        "clone -q --filter=blob:none file://SRC ../n",
                        "-C ../n log --oneline -p -2", "-C ../n cat-file -p HEAD~1:f",
                        "clone -q --filter=tree:0 --no-checkout file://SRC ../t",
                        "-C ../t config -l --local", "clone -q --single-branch --shallow-since=1600000000 file://SRC ../u"):
            for letter in "snt":
                command = command.replace("-C ../%s " % letter,
                                          "-C ../%s%s " % (letter, version))
            if command.startswith("clone"):
                command += version
            args = [a.replace("SRC", os.path.join(p.dirs[0], "..", "src")) if "SRC" in a else a
                    for a in (v + command).split(" ")]
            a = run(GIT, args, p.dirs[0])
            b = run(NGIT, [x.replace(p.dirs[0], p.dirs[1]) for x in args], p.dirs[1])
            global checks
            checks += 1
            a, b = [(r[0], r[1].replace(os.path.dirname(d).encode(), b"SIDE"),
                     r[2].replace(os.path.dirname(d).encode(), b"SIDE"))
                    for r, d in zip((a, b), p.dirs)]
            if a != b:
                failures.append("%s\n   git  %r\n   ngit %r" % (v + command, a, b))
    p.both("init -q --object-format=sha256")
    p.write("a", "1\n2\n3\n")
    p.both("add a")
    p.both("commit -qm base")
    p.write("a", "1\ntwo\n3\n")
    p.write("n", "n\n")
    p.both("add -A")
    p.both("commit -qm change")
    mail = run(GIT, ["format-patch", "-1", "--stdout"], p.dirs[0])[1]
    for command in ("format-patch -1", "format-patch --base=HEAD~1 -1 --stdout",
                    "reset -q --hard HEAD~1"):
        p.both(command)
    for command in (["am"], ["log", "--format=%H %T %s", "-1"]):
        p.both(command, data=mail if command == ["am"] else None)
    p.state("history")


def part_nested(base):
    """Worktrees, submodules, split index and midx made by Git."""
    p = Pair(base, "nested")
    p.both("init -q --object-format=sha256")
    p.write("a", "a\n")
    for command in ("add a", "commit -qm a", "worktree add ../wt -b wt",
                    "worktree list", "-C ../wt status", "-C ../wt log --oneline",
                    "-C ../wt commit --allow-empty -m in-wt", "worktree list --porcelain",
                    "worktree remove ../wt", "worktree prune", "branch -v"):
        p.both(command)
    p.git("init -q --object-format=sha256 ../lib")
    p.git("-C ../lib commit -q --allow-empty -m lib")
    p.git("-c protocol.file.allow=always submodule add -q ../lib lib")
    p.git("commit -qm sub")
    for command in ("status", "submodule status", "diff HEAD~1", "ls-tree HEAD",
                    "submodule summary HEAD~1"):
        p.both(command)
    p.git("-C lib commit -q --allow-empty -m moved")
    for command in ("status", "diff", "diff --submodule=log", "add lib",
                    "commit -m bump", "submodule status"):
        p.both(command)
    p.write("b", "b\n")
    for command in ("status -s", "add b", "status -s", "ls-files -s", "commit -m b"):
        p.both(command)
    p.git("repack -dq")
    p.git("multi-pack-index write")
    p.git("commit-graph write --reachable --split")
    for command in ("log --oneline", "status", "rev-parse --short HEAD"):
        p.both(command)
    p.state("nested")


def part_transport(base):
    """Clone, fetch, push and pull; git and ngit on either end."""
    p = Pair(base, "transport")
    p.git("init -q --object-format=sha256 ../src")
    p.git("-C ../src commit -q --allow-empty -m one")
    p.git("-C ../src branch other")
    p.git("-C ../src tag -a -m t v1")
    p.git("init -q --object-format=sha256 --bare ../empty.git")
    p.git("init -q ../old")
    p.git("-C ../old commit -q --allow-empty -m old")
    for version in ("0", "2"):
        v = "-c protocol.version=%s " % version
        for command in ("ls-remote ../src", "clone --no-local ../src c" + version,
                        "clone ../src l" + version,
                        # The hint of a v0 empty clone differs from Git in
                        # SHA-1 repositories too.
                        *(["clone ../empty.git e2"] if version == "2" else []),
                        "-C c%s config -l --local" % version,
                        "-C c%s log --oneline --all" % version,
                        "-C l%s show-ref" % version):
            p.both(v + command)
        p.git("-C ../src commit -q --allow-empty -m two" + version)
        for command in ("-C c%s fetch" % version, "-C c%s pull" % version,
                        "-C c%s commit --allow-empty -qm mine" % version,
                        "-C c%s push origin HEAD:refs/heads/pushed%s" % (version, version),
                        "-C c%s ls-remote ../old" % version):
            p.both(v + command)
        for command in ("-C c%s fetch ../../old" % version,
                        "-C c%s push ../../old HEAD:x" % version):
            p.both(v + command)
    # Either program as the far end.
    for i, (client, server) in enumerate(((GIT, NGIT), (NGIT, GIT), (NGIT, NGIT))):
        d = os.path.join(p.dirs[1], "combo%d" % i)
        global checks
        for args in (["clone", "--no-local", "-u", server + " upload-pack", "../src", d],
                     ["-C", d, "commit", "-q", "--allow-empty", "-m", "c%d" % i],
                     ["-C", d, "push", "--receive-pack=" + server + " receive-pack",
                      "origin", "HEAD:refs/heads/combo%d" % i],
                     ["-C", d, "fetch", "--upload-pack=" + server + " upload-pack"],
                     ["-C", d, "fsck"]):
            checks += 1
            r = run(client if args[2:3] != ["commit"] else GIT, args, p.dirs[1])
            if r[0]:
                failures.append("combo %d %s: %r" % (i, args[:3], r))
    r = run(GIT, ["-C", "../src", "fsck", "--strict"], p.dirs[1])
    checks += 1
    if r[0]:
        failures.append("src fsck: %r" % (r,))


def part_thin(base):
    """Thin packs that git sends to ngit, and patch ids of full width."""
    p = Pair(base, "thin")
    p.git("init -q --object-format=sha256 ../src")
    for d in p.dirs:
        path = os.path.join(d, "..", "src", "big")
        for i in range(3):
            with open(path, "a") as f:
                f.write("".join("line %d %d\n" % (i, j) for j in range(300)))
            for command in ("add big", "commit -qm c%d" % i):
                subprocess.run([GIT, "-C", "../src"] + command.split(" "), cwd=d,
                               env=ENV, check=True)
    p.git("init -q --object-format=sha256 --bare ../dst.git")
    p.git("-C ../src push -q ../dst.git HEAD:master")
    p.git("-C ../dst.git config receive.unpackLimit 1")
    for d in p.dirs:
        with open(os.path.join(d, "..", "src", "big"), "a") as f:
            f.write("tail\n")
    p.git("-C ../src commit -qam tail")
    global checks
    checks += 1
    d = p.dirs[1]
    r = run(GIT, ["-C", "../src", "push", "-q", "--receive-pack=" + NGIT + " receive-pack",
                  "../dst.git", "HEAD:master"], d)
    s = run(GIT, ["-C", "../dst.git", "fsck", "--strict"], d)
    if r[0] or s[0]:
        failures.append("thin push: %r %r" % (r, s))
    p.both("init -q --object-format=sha256")
    p.write("a", "1\n")
    p.both("add a")
    p.both("commit -qm base")
    p.write("a", "2\n")
    p.both("commit -qam two")
    p.write("a", "3\n")
    p.both("commit -qam three")
    p.both("format-patch --stdout --base=HEAD~2 -1")


def part_http(base):
    """Smart HTTP, protocol 0 and 2, and a server of the other format."""
    spec = importlib.util.spec_from_file_location(
        "smart_http_fixture", os.path.join(HERE, "smart-http-fixture.py"))
    fixture = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(fixture)
    p = Pair(base, "http")
    for side, d in zip(("git", "ngit"), p.dirs):
        for name, fmt in (("src.git", "sha256"), ("old.git", "sha1")):
            repo = os.path.join(base, "http", side, "server", name)
            for command in (["init", "-q", "--bare", "--object-format=" + fmt, repo],
                            ["--git-dir=" + repo, "config", "http.receivepack", "true"]):
                subprocess.run([GIT] + command, env=ENV, check=True, capture_output=True)
        work = os.path.join(base, "http", side, "seed")
        for command in (["init", "-q", "--object-format=sha256", work],
                        ["-C", work, "commit", "-q", "--allow-empty", "-m", "one"],
                        ["-C", work, "tag", "-a", "-m", "t", "v1"],
                        ["-C", work, "push", "-q", "../server/src.git", "master", "v1"]):
            subprocess.run([GIT] + command, cwd=d, env=ENV, check=True, capture_output=True)
    server = fixture.SmartHTTPServer(os.path.join(base, "http"), tls=False,
                                     forward_protocol=True)
    global checks
    with server:
        def both(command, where=""):
            global checks
            checks += 1
            results = []
            for tool, side, d in zip((GIT, NGIT), ("git", "ngit"), p.dirs):
                url = server.url(side + "/server/")
                args = [a.replace("URL/", url) for a in command.split(" ")]
                r = run(tool, args, os.path.join(d, where))
                results.append((r[0],) + tuple(
                    x.replace(url.encode(), b"URL/")
                     .replace(os.path.dirname(d).encode(), b"SIDE") for x in r[1:]))
            if results[0] != results[1]:
                failures.append("http %s\n   git  %r\n   ngit %r" % (command, *results))

        for version in ("0", "2"):
            v = "-c protocol.version=%s " % version
            c, l = "c" + version, "d" + version
            both(v + "ls-remote URL/src.git")
            both(v + "clone URL/src.git " + c)
            both(v + "-C %s config -l --local" % c, "")
            both(v + "-C %s log --oneline --decorate" % c)
            both(v + "-C %s commit -q --allow-empty -m mine%s" % (c, version))
            both(v + "-C %s push origin HEAD:refs/heads/b%s" % (c, version))
            both(v + "-C %s fetch" % c)
            # Shallow and empty clones over HTTP differ from Git in SHA-1
            # repositories too, under protocol 0.
            if version == "2":
                both(v + "clone --depth=1 URL/src.git " + l)
            both(v + "-C %s pull" % c)
            both(v + "-C %s fetch URL/old.git" % c)
            both(v + "-C %s push URL/old.git HEAD:x" % c)
            both(v + "init -q s" + version)
            both(v + "-C s%s fetch URL/src.git" % version)
            both(v + "-C s%s push URL/src.git HEAD:y" % version)
            if version == "2":
                both(v + "clone URL/old.git o" + version)


def part_refuse(base):
    """Commands not ready for SHA-256 stop before they change anything."""
    p = Pair(base, "refuse")
    p.git("init -q --object-format=sha256")
    p.write("a", "a\n")
    p.git("add a")
    p.git("commit -q -m a")
    d = p.dirs[1]

    def snapshot():
        out = []
        for root, _, files in os.walk(d):
            for f in sorted(files):
                with open(os.path.join(root, f), "rb") as handle:
                    out.append((os.path.join(root, f), handle.read()))
        return sorted(out)

    before = snapshot()
    global checks
    for command in ("status-server",):
        checks += 1
        r = run(NGIT, command.split(" "), d)
        if r[0] == 0 or b"SHA-256" not in r[2]:
            failures.append("refuse %s: %r" % (command, r))
    if snapshot() != before:
        failures.append("refused commands changed the repository")


def part_negative(base):
    """The comparison must notice a difference."""
    p = Pair(base, "negative")
    p.git("init -q --object-format=sha256")
    with open(os.path.join(p.dirs[1], "x"), "w") as f:
        f.write("x\n")
    before = len(failures)
    p.both("status")
    if len(failures) == before:
        failures.append("negative control: a difference was not reported")
    else:
        del failures[before:]


def part_scale(base):
    """Large trees, many commits, several stashes and long reflogs."""
    p = Pair(base, "scale")
    p.git("init -q --object-format=sha256")
    for i in range(400):
        p.write("wide/%s%03d" % ("n" * (i % 23), i), "%d\n" % i)
        p.write("d%d/e%d/f" % (i % 7, i % 90), "%d\n" % i)
    p.git("add .")
    p.git("commit -qm c0")
    for i in range(1, 45):
        p.write("wide/%s%03d" % ("n" * (i % 23), i), "changed %d\n" % i)
        p.write("top%d" % (i % 60), "%d\n" % i)
        p.git("add .")
        p.git("commit -qm c%d" % i)
        if i % 5 == 0:
            p.git("branch b%d" % i)
            p.git("tag -a -m t%d t%d" % (i, i))
    walks = ("rev-list --objects --all", "rev-list --objects b10..b30",
             "rev-list --count --all", "fsck", "log --oneline --all -- wide/nn002",
             "ls-tree -r b20", "diff --stat b5 b40", "describe --all b30 b40~3")
    for command in walks:
        p.both(command)
    for i in range(4):
        p.write("top1", "stash %d\n" % i)
        p.both("stash push -m s%d" % i)
    for command in ("stash list", "stash drop", "stash list", "stash drop stash@{1}",
                    "stash list", "log -g --format=%H%x20%gs refs/stash",
                    "stash pop", "stash list", "checkout top1", "stash pop",
                    "stash list", "checkout top1", "reflog delete HEAD@{2}",
                    "reflog -5", "reflog expire --expire=now b5", "log -g -3 --oneline"):
        p.both(command)
    p.state("before gc")
    p.both("gc -q")
    for command in walks:
        p.both(command)
    p.both("prune --expire=now")
    p.both("-c protocol.version=2 clone -q --no-local --single-branch -b b20 . ../part")
    p.both("-C ../part rev-list --objects --all")
    p.both("-C ../part fetch -q origin b40:b40")
    p.both("-C ../part fsck")
    p.both("-C ../part push -q origin b40:refs/heads/again")
    p.both("clone -q --no-local --depth 3 file://. ../shallow", quiet_err=True)
    p.both("fsck --full")
    r = run(GIT, ["fsck", "--strict"], p.dirs[1])
    if r[0]:
        failures.append("scale fsck %r" % (r[2][:400],))


PARTS = {"init": part_init, "local": part_local, "work": part_work,
         "gc": part_gc, "nested": part_nested,
         "transport": part_transport, "packed": part_packed,
         "random": part_random, "widths": part_widths, "bundle": part_bundle, "commands": part_commands, "history": part_history, "thin": part_thin,
         "scale": part_scale, "http": part_http, "refuse": part_refuse, "negative": part_negative}


def main():
    base = tempfile.mkdtemp(prefix="sha256-")
    try:
        for name in sys.argv[1:] or list(PARTS):
            PARTS[name](base)
    finally:
        shutil.rmtree(base, ignore_errors=True)
    for failure in failures[:25]:
        print("FAIL:", failure)
    print("%d checks, %d failures" % (checks, len(failures)))
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
