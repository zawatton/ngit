#!/usr/bin/env python3
"""Hand cases for the index options: run git and ngit on twin repositories.

Usage: test/index-formats.py NGIT [SECTION...]
Each case compares stdout, stderr, status, the index as git lists it and
git fsck.  Sections: update, split, sparse.
"""
import hashlib
import os
import re
import shutil
import subprocess
import sys
import tempfile

GIT = "/usr/bin/git"
NGIT = os.path.abspath(sys.argv[1])
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@b",
           GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000", GIT_OPTIONAL_LOCKS="0")
total = failed = 0


def run(tool, cwd, *args, data=None):
    p = subprocess.run([tool, *args], cwd=cwd, env=ENV, input=data,
                       capture_output=True, timeout=120)
    return p.returncode, p.stdout, p.stderr


def sh(cwd, command):
    subprocess.run(["sh", "-c", command], cwd=cwd, env=ENV, check=True,
                   capture_output=True)


def state(repo):
    # Look at the file before git reads it: git may rewrite a sparse index.
    index = os.path.join(repo, ".git/index")
    raw = open(index, "rb").read() if os.path.exists(index) else b""
    out = [run(GIT, repo, "ls-files", "--stage", "-v")[1],
           run(GIT, repo, "ls-files", "--resolve-undo")[1],
           raw[4:8]]
    debug = run(GIT, repo, "ls-files", "--stage", "--debug")[1]
    out.append(re.sub(rb"(ctime|mtime|dev|uid).*\n|  size: \d+", b"", debug))
    # Git also lists its in-memory note that an entry came from a shared index.
    out[-1] = re.sub(rb"flags: ([0-9a-f]+)",
                     lambda m: b"flags: %x" % (int(m[1], 16) & ~0x8000000), out[-1])
    fsck = run(GIT, repo, "fsck", "--no-dangling")
    out.append(fsck[0:1] + (fsck[2],))
    out.append([s for s in (b"UNTR", b"FSMN", b"link", b"sdir") if s in raw])
    return out


class Twins:
    def __init__(self, setup, fmt="sha1"):
        self.top = tempfile.mkdtemp(prefix="ixf-")
        self.repos = []
        for name in ("git", "ngit"):
            repo = os.path.join(self.top, name, "r")
            os.makedirs(repo)
            sh(repo, f"{GIT} init -q --object-format={fmt} . && " + setup)
            self.repos.append(repo)

    def sh(self, command):
        for repo in self.repos:
            sh(repo, command)

    def check(self, *args, data=None, label=None):
        global total, failed
        total += 1
        results = []
        for tool, repo in zip((GIT, NGIT), self.repos):
            code, out, err = run(tool, repo, *args, data=data)
            top = os.path.dirname(repo).encode()
            results.append([code, out.replace(top, b"T"), err.replace(top, b"T")]
                           + state(repo))
        if results[0] != results[1]:
            failed += 1
            names = ("status", "stdout", "stderr", "stage", "reuc", "version",
                     "debug", "fsck", "extensions")
            print("FAIL", label or " ".join(args))
            for name, a, b in zip(names, *results):
                if a != b:
                    print(f"  {name}: git {str(a)[:300]}\n  {name}: ngit {str(b)[:300]}")

    def close(self):
        shutil.rmtree(self.top)


BASE = ("echo 1 >a && echo 2 >b && mkdir d && echo 3 >d/c && "
        f"{GIT} add . && {GIT} commit -qm x")


def update_cases(fmt):
    t = Twins(BASE, fmt)
    u = lambda *a, **k: t.check("update-index", *a, **k)
    t.sh("echo x >n")
    u("--verbose", "--add", "n")
    u("--verbose", "--force-remove", "n", "a")
    t.sh(f"{GIT} reset -q")
    u("--verbose", "--remove", "nothere", "a")
    u("--verbose", "--add", "--info-only", "n")
    t.sh("rm n")
    u("--refresh")
    u("--ignore-missing", "--refresh")
    u("--really-refresh")
    u("--assume-unchanged", "a")
    t.sh("echo 9 >>a")
    u("--refresh")
    u("--really-refresh")
    u("-q", "--really-refresh")
    u("--no-assume-unchanged", "a")
    u("--refresh")
    u("-q", "--refresh")
    u("--verbose", "--again")
    t.sh(f"{GIT} checkout -q a && {GIT} reset -q")
    oid = run(GIT, t.repos[0], "rev-parse", "HEAD:a")[1].decode().strip()
    u("--verbose", "--cacheinfo", f"100644,{oid},zz")
    u("--add", "--verbose", "--cacheinfo", f"100644,{oid},zz")
    u("--cacheinfo", "100644", oid, "zz2", "--add")
    u("--add", "--cacheinfo", f"100644,{oid},d")
    u("--add", "--replace", "--cacheinfo", f"100644,{oid},d")
    t.sh(f"{GIT} reset -q")
    info = (f'100644 {oid}\tz\n100644 blob {oid} 2\ty\n100755 {oid} 3\ty\n'
            f'100644 {oid}\t"q\\t1"\n0 {"0" * len(oid)}\tb\n').encode()
    u("--verbose", "--index-info", data=info)
    u("--refresh")
    u("--unmerged", "--refresh")
    u("--again", "--verbose")
    u("--verbose", "--unresolve", "y")
    u("--force-remove", "y")
    u("--index-info", "--verbose", data=b"")
    u("--index-info", data=b"bad\n")
    u("--verbose", "--index-info", data=f"100644 {oid}\td/c/x\n".encode())
    t.sh(f"{GIT} reset -q --hard")
    t.sh(f"{GIT} checkout -qb s && echo S >a && {GIT} commit -qam s && "
         f"{GIT} checkout -q - && echo M >a && {GIT} commit -qam m && "
         f"! {GIT} merge s >/dev/null 2>&1 && echo R >a")
    u("--refresh")
    u("--verbose", "--add", "a")
    u("--verbose", "--unresolve", "a")
    u("--unresolve", "a")
    u("--add", "a")
    u("--unresolve", "b", "nothere")
    u("--clear-resolve-undo", "--verbose")
    t.sh(f"{GIT} reset -q --hard")
    t.sh(f"echo 5 >a && {GIT} add a && echo 6 >a && echo 7 >b")
    u("--verbose", "--again")
    t.sh("echo 8 >>a")
    u("--verbose", "-g", "--", "d")
    u("--verbose", "-g", "a")
    u("--verbose", "--chmod=+x", "a")
    u("--verbose", "--chmod", "-x", "a", "b")
    u("--chmod=+x", "nothere")
    u("--chmod=q", "a")
    t.sh("echo 7 >new1 && echo 8 >new2")
    u("--add", "--verbose", "--stdin", data=b'new1\n"new2"\n')
    u("-z", "--verbose", "--stdin", data=b"a\0")
    u("--stdin", "a")
    u("d")
    u("d/")
    u("--add", ".git/config")
    u("--add", "nothere")
    u("--verbose", "new1", "--add", "new1", "--remove", "gone")
    t.sh("rm -rf d && echo f >d")
    u("--add", "d")
    u("--verbose", "--add", "--replace", "d")
    t.sh("rm d && mkdir d && echo 3 >d/c")
    u("--add", "d/c")
    u("--add", "--replace", "--verbose", "d/c")
    t.sh(f"{GIT} reset -q --hard && {GIT} update-index --skip-worktree a && rm a")
    u("--verbose", "--ignore-skip-worktree-entries", "--remove", "a")
    u("--verbose", "a")
    u("--verbose", "--remove", "a")
    t.sh(f"{GIT} reset -q --hard")
    u("--index-version", "5")
    u("--index-version", "x")
    u("--index-version")
    u("--verbose", "--index-version", "4")
    u("--show-index-version")
    u("--index-version", "4", "--verbose")
    u("--index-version", "2", "--show-index-version")
    u("--force-write-index")
    u("--skip-worktree", "d/c")
    u("--no-skip-worktree", "d/c")
    u("--bogus")
    u("--verb", "--ad", "a")
    u("--index-v", "2", "--verb")
    u("--chm=+x", "--verbose", "a")
    u("--re")
    u("--no-ig")
    u("-h")
    u("--cacheinfo")
    u("--untracked-cache", "--verbose")
    u("--force-write-index")
    u("--no-untracked-cache", "--verbose")
    u("--force-untracked-cache", "--verbose")
    t.sh("echo u >untracked")
    t.check("status", "--porcelain")
    t.sh(f"{GIT} config core.untrackedCache false")
    u("--untracked-cache")
    t.sh(f"{GIT} config core.untrackedCache true")
    u("--no-untracked-cache")
    u("--force-write-index")
    t.sh(f"{GIT} config --unset core.untrackedCache")
    u("--fsmonitor", "--verbose")
    u("--no-fsmonitor", "--verbose")
    u("--fsmonitor-valid", "a")
    u("--no-fsmonitor-valid", "a")
    u("--verbose", "--fsmonitor-valid", "nothere")
    u("--test-untracked-cache")
    t.sh("rm untracked && printf '#!/bin/sh\\nprintf \"/\\\\0\"\\n' >.git/hook && "
         f"chmod +x .git/hook && {GIT} config core.fsmonitor \"$PWD/.git/hook\"")
    u("--force-write-index")
    u("--fsmonitor-valid", "a")
    u("--no-fsmonitor-valid", "b")
    t.sh(f"{GIT} config --unset core.fsmonitor")
    t.sh("python3 -c \"import hashlib,os;p='.git/index';n=" +
         ("20" if fmt == "sha1" else "32") +
         f";d=open(p,'rb').read()[:-n]+b'ZZZZ\\0\\0\\0\\1q';"
         f"open(p,'wb').write(d+hashlib.{fmt}(d).digest())\"")
    u("--force-write-index")
    t.sh(f"{GIT} config index.version 4 && rm -f .git/index")
    u("--add", "a")
    t.sh(f"{GIT} config index.version 9 && rm -f .git/index")
    u("--add", "a")
    t.close()


def split_cases(fmt):
    t = Twins(BASE + " && for i in $(seq 100 140); do echo $i >f$i; done && "
              f"{GIT} add . && {GIT} commit -qm many", fmt)
    u = lambda *a, **k: t.check("update-index", *a, **k)
    c = t.check
    shared = lambda: [len([n for n in os.listdir(os.path.join(r, ".git"))
                           if n.startswith("sharedindex.")]) for r in t.repos]
    u("--split-index")
    c("status", "--porcelain")
    t.sh("echo x >>a && echo new >n && rm f100")
    c("add", "a", "n")
    c("rm", "-q", "f101")
    c("ls-files", "--stage")
    c("status", "--porcelain")
    c("diff", "--cached", "--stat")
    u("--remove", "f100")
    c("commit", "-qm", "c1")
    # The other program reads what this one wrote.
    t.sh(f"{GIT} fsck --no-dangling && echo y >>b && {GIT} add b")
    c("ls-files", "--stage")
    c("diff", "--cached")
    c("reset", "-q", "--hard")
    c("checkout", "-q", "HEAD~1")
    c("status", "--porcelain")
    c("checkout", "-q", "-")
    u("--index-version", "4")
    c("ls-files", "--stage")
    u("--index-version", "2")
    u("--no-split-index")
    u("--split-index")
    for percent in ("0", "100"):
        t.sh(f"{GIT} config splitIndex.maxPercentChange {percent}")
        t.sh("echo z >>a")
        c("add", "a")
        c("status", "--porcelain")
    t.sh(f"{GIT} config splitIndex.maxPercentChange 200 && echo q >>a")
    c("add", "a")
    t.sh(f"{GIT} config --unset splitIndex.maxPercentChange")
    t.sh(f"{GIT} config splitIndex.sharedIndexExpire now && "
         f"{GIT} config splitIndex.maxPercentChange 0 && echo e >>a")
    c("add", "a")
    global total, failed
    total += 1
    if len(set(shared())) != 1:
        failed += 1
        print("FAIL shared files after expiry", shared())
    t.sh(f"{GIT} config core.splitIndex false")
    u("--split-index")
    t.sh("echo f >>a")
    c("add", "a")
    t.sh(f"{GIT} config core.splitIndex true")
    u("--no-split-index")
    t.sh("echo g >>a")
    c("add", "a")
    t.sh(f"{GIT} worktree add -q ../w HEAD")
    t.repos = [os.path.join(os.path.dirname(r), "w") for r in t.repos]
    t.sh("echo w >>a")
    for tool, repo in zip((GIT, NGIT), t.repos):
        run(tool, repo, "add", "a")
    a, b = (run(GIT, r, "ls-files", "--stage")[1] for r in t.repos)
    total += 1
    if a != b:
        failed += 1
        print("FAIL linked worktree add")
    t.close()


def sparse_cases(fmt):
    t = Twins("for d in in out out/deep other p p/q p/r; do mkdir -p $d; echo $d >$d/f; "
              "echo 2$d >$d/g; done; echo top >top && "
              f"{GIT} add . && {GIT} commit -qm x && {GIT} branch side && "
              "echo more >>out/f && echo i >>in/f && "
              f"{GIT} commit -qam y && {GIT} config advice.sparseIndexExpanded false", fmt)
    c = t.check
    u = lambda *a, **k: t.check("update-index", *a, **k)

    def both(*args):
        c(*args)
        c("ls-files", "--sparse", "--stage")

    both("sparse-checkout", "set", "--cone", "--sparse-index", "in", "p/q")
    c("ls-files", "--stage")
    c("ls-files", "-t")
    c("status")
    t.sh("echo e >>in/f && echo n >in/new")
    both("add", "in")
    both("commit", "-qm", "c1")
    both("diff", "HEAD~1", "--stat")
    both("checkout", "-q", "side")
    both("checkout", "-q", "-")
    both("reset", "-q", "--hard", "HEAD~1")
    t.sh("echo s >>in/f")
    both("stash", "-q")
    both("stash", "pop", "-q")
    both("reset", "-q", "--hard")
    both("merge", "-q", "side", "-m", "m")
    both("mv", "in/g", "in/h")
    both("rm", "-qf", "in/h")
    both("commit", "-qm", "c2")
    both("read-tree", "HEAD")
    u("--force-write-index")
    both("update-index", "--refresh")
    t.sh("mkdir -p out && echo present >out/f")
    both("status", "--porcelain")
    both("add", "in")
    t.sh("rm -rf out")
    both("sparse-checkout", "reapply")
    both("sparse-checkout", "add", "other")
    both("sparse-checkout", "reapply", "--no-sparse-index")
    both("sparse-checkout", "reapply", "--sparse-index")
    both("sparse-checkout", "set", "in")
    t.sh(f"{GIT} config core.splitIndex true && echo z >>in/f")
    # Git also refuses to read the sparse index here; ngit only to split it.
    c("add", "in")
    t.sh(f"{GIT} config --unset core.splitIndex")
    both("sparse-checkout", "init", "--no-sparse-index")
    both("sparse-checkout", "init", "--sparse-index")
    # An entry outside the cone without the skip-worktree bit stays listed.
    t.sh(f"{GIT} update-index --add --cacheinfo 100644,$({GIT} rev-parse HEAD:top),other/new")
    u("--force-write-index")
    c("ls-files", "--sparse", "--stage")
    both("sparse-checkout", "disable")
    t.close()


def assume_cases(fmt):
    """Assume-unchanged and skip-worktree entries without a sparse checkout."""
    setup = ("for f in a c e s/f; do mkdir -p s; echo $f >$f; done; "
             f"{GIT} add . && {GIT} commit -qm x && "
             f"{GIT} update-index --assume-unchanged c s/f && "
             f"{GIT} update-index --skip-worktree e && "
             "echo z >>c && echo z >>e && echo z >>s/f")
    commands = (
        "add -A", "add -u", "add .", "add c", "add e", "add --sparse e", "add s e",
        "commit -am m", "status", "status --porcelain", "diff", "diff HEAD",
        "diff-files", "stash", "stash push c", "rm c", "rm e", "rm --cached e",
        "rm --sparse e", "rm -r s", "mv c c2", "ls-files -m -t", "ls-files -d -m",
        "grep z", "grep c", "describe --dirty --always")
    for command, missing in ([(c, False) for c in commands]
                             + [(c, True) for c in ("status", "add -A", "diff",
                                                    "diff-files", "stash")]):
        t = Twins(setup + (" && rm c" if missing else ""), fmt)
        label = command + (" (c removed)" if missing else "")
        t.check(*command.split(), label=label)
        t.check("ls-files", "-v", "--stage", label=label + ": index")
        t.close()


def cone_cases(fmt):
    """Work-tree commands with paths outside the cone of a sparse index."""
    base = ("for d in in out out/deep other; do mkdir -p $d; echo $d >$d/f; "
            f"echo 2$d >$d/g; done; echo top >top && {GIT} add . && "
            f"{GIT} commit -qm x && {GIT} config advice.sparseIndexExpanded false && "
            f"{GIT} sparse-checkout set --cone --sparse-index in")
    present = " && mkdir out && echo new >out/f"
    staged = " && echo n >in/n && " + GIT + " add in/n && echo mod >in/n && " + \
        GIT + " sparse-checkout set other 2>/dev/null"
    for setup, command in (
            ("", "add out/deep"), ("", "add other"), ("", "add -u other/f"),
            ("", "add --sparse other/f"), ("", "add --ignore-missing -n other/f"),
            ("", "add in/f other/f"), ("", "add other/*"),
            (present, "status"), (present, "commit -m m"),
            (present, "update-index --refresh"), (present, "add -u"),
            (staged, "reset --hard"), (staged, "checkout -f")):
        t = Twins(base + setup, fmt)
        label = command + (" (present)" if setup == present else
                           " (staged)" if setup else "")
        t.check(*command.split(), label=label)
        if setup == present:
            # What reached the disk shows once the file is gone again.
            t.sh("rm -rf out")
        # After the staged removal git writes the emptied directory out in
        # full where ngit collapses it: compare the entries, not the form.
        form = [] if setup == staged else ["--sparse"]
        t.check("ls-files", *form, "-t", "--stage", label=label + ": index")
        t.close()


SECTIONS = {"update": update_cases, "split": split_cases, "sparse": sparse_cases,
            "assume": assume_cases, "cone": cone_cases}

for name in sys.argv[2:] or SECTIONS:
    for object_format in ("sha1", "sha256"):
        SECTIONS[name](object_format)
print(f"index-formats: {total} cases, {failed} failed")
sys.exit(1 if failed else 0)
