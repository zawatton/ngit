#!/usr/bin/env python3
"""Random patch-mode test: ngit against git on copies of one repository.

Each case builds a random repository with staged and unstaged edits, runs a
patch-mode command with random answers (and a scripted editor for `e`, which
may also change files underneath) and compares the work tree, index, stash and
HEAD first, then the exit status and the output.

  python3 test/patch-mode-random.py --seeds 1,2 --seconds 60
  python3 test/patch-mode-random.py --seeds 1 --case 17 --keep DIR
"""
import argparse
import hashlib
import os
import random
import shutil
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
NGIT = os.environ.get("NGIT", os.path.join(HERE, "..", "bin", "ngit"))

EDITOR = r'''#!/usr/bin/env python3
import os, random, sys
path = sys.argv[1]
state = os.environ["PM_STATE"]
try:
    n = int(open(state).read())
except OSError:
    n = 0
open(state, "w").write(str(n + 1))
r = random.Random("%s:%d" % (os.environ["PM_SEED"], n))
data = open(path, "rb").read()
lines = data.split(b"\n")[:-1]
if r.random() < 0.08:
    names = [f for f in os.listdir(os.environ["PM_TOP"]) if f.startswith("f")]
    if names:
        name = os.path.join(os.environ["PM_TOP"], sorted(names)[r.randrange(len(names))])
        if os.path.isfile(name) and not os.path.islink(name):
            with open(name, "ab") as out:
                out.write(b"changed underneath %d\n" % n)
kind = r.random()
if kind < 0.08:
    sys.exit(1)
body = [i for i, l in enumerate(lines) if l[:1] in (b"+", b"-", b" ")]
if kind < 0.16:
    lines = [l for l in lines if l.startswith(b"#")]
elif kind < 0.24:
    pass
elif kind < 0.30 and body:
    lines[r.choice(body)] = b" bogus context"
elif kind < 0.34:
    lines = [l for l in lines if not l.startswith(b"@")]
else:
    for _ in range(r.randint(1, 3)):
        body = [i for i, l in enumerate(lines) if l[:1] in (b"+", b"-", b" ")]
        if not body:
            break
        i = r.choice(body)
        head = lines[i][:1]
        what = r.random()
        if head == b"+" and what < 0.45:
            del lines[i]
        elif head == b"-" and what < 0.45:
            lines[i] = b" " + lines[i][1:]
        elif head == b"+" and what < 0.7:
            lines[i] = lines[i] + b" edited"
        elif what < 0.85:
            lines.insert(i + 1, b"+inserted %d" % r.randrange(9))
        else:
            del lines[i]
open(path, "wb").write(b"".join(l + b"\n" for l in lines))
'''

WORDS = [b"alpha", b"beta", b"gamma", b"delta", b"", b"  indented", b"}", b"func () {", b"x", b"\xc3\xa9 text", b"tab\there",
         b"trail ", b"# hash", b"@@ not a header", b"diff --git fake"]


def text(r, n=None):
    n = r.choice([0, 1, 3, 8, 20, 40]) if n is None else n
    eol = b"\r\n" if r.random() < 0.07 else b"\n"
    out = b"".join(r.choice(WORDS) + (b"" if r.random() < 0.4 else b" %d" % r.randrange(30)) + eol for _ in range(n))
    if out and r.random() < 0.15:
        out = out[:-len(eol)]
    return out


def edit(r, data):
    lines = data.splitlines(True)
    for _ in range(r.randint(1, 6)):
        i = r.randrange(len(lines) + 1)
        what = r.random()
        if what < 0.3 or i == len(lines):
            lines.insert(i, r.choice(WORDS) + b" new %d\n" % r.randrange(30))
        elif what < 0.55:
            del lines[i]
        elif what < 0.9:
            lines[i] = b"changed %d" % r.randrange(30) + (b"\n" if lines[i].endswith(b"\n") else b"")
        else:
            lines[i] = lines[i].rstrip(b"\r\n") + (b"" if r.random() < 0.5 else b"\n")
    return b"".join(lines)


def write(path, data, mode=None):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    if os.path.islink(path) or os.path.isdir(path):
        return
    with open(path, "wb") as out:
        out.write(data)
    if mode:
        os.chmod(path, mode)


def environment(home):
    env = dict(os.environ)
    env.update(HOME=home, LC_ALL="C", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_AUTHOR_NAME="A U Thor", GIT_AUTHOR_EMAIL="a@example.com",
               GIT_COMMITTER_NAME="C O Mitter", GIT_COMMITTER_EMAIL="c@example.com",
               GIT_AUTHOR_DATE="1700000000 +0900", GIT_COMMITTER_DATE="1700000000 +0900",
               GIT_PAGER="cat")
    for name in ("GIT_EDITOR", "GIT_DIR", "GIT_INDEX_FILE", "VISUAL", "EDITOR"):
        env.pop(name, None)
    return env


def sh(cwd, env, *args, **kw):
    return subprocess.run(["git"] + list(args), cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, **kw)


def names_of(r):
    pool = ["f1", "f2", "f3", "d/f4", "d/f5", "sp ace", "f\u00e9"]
    r.shuffle(pool)
    return pool[:r.randint(2, 6)]


def build(r, repo, env, sha256):
    os.makedirs(repo)
    sh(repo, env, "init", "-q", "-b", "main", "--object-format=" + ("sha256" if sha256 else "sha1"))
    names = names_of(r)
    for name in names:
        data = text(r)
        if r.random() < 0.08:
            data = b"\0\1" + data
        write(os.path.join(repo, name), data, 0o755 if r.random() < 0.1 else None)
    if r.random() < 0.2:
        os.symlink("f1", os.path.join(repo, "link"))
    write(os.path.join(repo, ".gitignore"), b"ignored*\n")
    sh(repo, env, "add", "-A")
    sh(repo, env, "commit", "-qm", "one")

    def change(staged):
        for name in names + ["link"]:
            path = os.path.join(repo, name)
            what = r.random()
            if what < 0.45 or not os.path.lexists(path):
                continue
            if name == "link" or (os.path.islink(path)):
                os.remove(path)
                if what < 0.7:
                    os.symlink("f%d" % r.randrange(9), path)
                elif what < 0.85:
                    write(path, text(r, 3))
                continue
            with open(path, "rb") as src:
                data = src.read()
            if what < 0.83:
                write(path, edit(r, data))
            elif what < 0.88:
                os.remove(path)
            elif what < 0.93:
                os.chmod(path, os.stat(path).st_mode ^ 0o111)
                if r.random() < 0.5:
                    write(path, edit(r, data))
            elif what < 0.96:
                write(path, b"\0bin %d\n" % r.randrange(9))
            elif what < 0.98:
                os.remove(path)
                os.symlink("target", path)
            else:
                write(path, b"")
        if r.random() < 0.35:
            write(os.path.join(repo, "new%d" % staged), text(r))
        if staged:
            sh(repo, env, "add", "-A")

    if r.random() < 0.4:
        sh(repo, env, "branch", "old")
        change(0)
        sh(repo, env, "add", "-A")
        sh(repo, env, "commit", "-qm", "two")
    if r.random() < 0.06:
        sh(repo, env, "checkout", "-qb", "side")
        write(os.path.join(repo, names[0]), text(r, 5))
        sh(repo, env, "add", "-A")
        sh(repo, env, "commit", "-qm", "side")
        sh(repo, env, "checkout", "-q", "main")
        write(os.path.join(repo, names[0]), text(r, 5))
        sh(repo, env, "add", "-A")
        sh(repo, env, "commit", "-qm", "main")
        sh(repo, env, "merge", "side")
    if r.random() < 0.75:
        change(1)
    change(0)
    if r.random() < 0.25:
        write(os.path.join(repo, "added"), text(r, r.choice([0, 3])))
        sh(repo, env, "add", "-N", "added")
    write(os.path.join(repo, "untracked"), b"keep me\n")
    write(os.path.join(repo, "ignored.log"), b"keep me too\n")
    os.makedirs(os.path.join(repo, "d"), exist_ok=True)
    settings = [("color.ui", "always", 0.08), ("color.interactive", "always", 0.04),
                ("diff.algorithm", r.choice(["patience", "histogram", "minimal"]), 0.06),
                ("diff.context", "1", 0.04), ("interactive.singlekey", "true", 0.04),
                ("diff.noprefix", "true", 0.04), ("diff.mnemonicprefix", "true", 0.04),
                ("interactive.difffilter", r.choice(["cat", "sed s/^/X/", "head -n 3"]), 0.08),
                ("core.autocrlf", "input", 0.03), ("core.filemode", "false", 0.03),
                ("diff.suppressblankempty", "true", 0.04)]
    for key, value, chance in settings:
        if r.random() < chance:
            sh(repo, env, "config", key, value)
    return names


def answers(r):
    keys = ["y"] * 8 + ["n"] * 5 + ["s"] * 4 + ["e"] * 2 + ["q", "a", "d", "j", "J", "k", "K", "g", "p", "?", "", "Y", "N", "x",
            "zz", "g1", "g 2", "g9", "g0", "/", "/new", "/changed 1", "/[", "/nomatch$", "1", "2", "P", "S", "A"]
    n = r.choice([0, 1, 2, 3, 5, 8, 12, 20, 40])
    lines = [r.choice(keys) for _ in range(n)]
    data = "".join(l + ("\r\n" if r.random() < 0.03 else "\n") for l in lines)
    if data and r.random() < 0.1:
        data = data[:-1]
    return data.encode()


def command(r, repo, names, env, commands):
    name = r.choice(commands)
    has_old = sh(repo, env, "rev-parse", "-q", "--verify", "old").returncode == 0
    revs = ["HEAD"] + (["old", "HEAD~"] * 2 if has_old else [])
    paths = []
    if r.random() < 0.2:
        paths = r.sample(names + ["d", "added", "nomatch", "new0"], r.randint(1, 2))
    if name == "add":
        argv = ["add", r.choice(["-p", "--patch"])]
        tail = paths
    elif name == "reset":
        argv = ["reset", "-p"] + ([r.choice(revs)] if r.random() < 0.6 else [])
        tail = paths
    elif name == "checkout":
        argv = ["checkout", "-p"] + ([r.choice(revs)] if r.random() < 0.6 else [])
        tail = paths
    elif name == "restore":
        argv = ["restore", "-p"]
        if r.random() < 0.4:
            argv.append("--staged")
            if r.random() < 0.4:
                argv.append("--worktree")
        if r.random() < 0.5:
            argv.append("--source=" + r.choice(revs))
        tail = paths or (["."] if r.random() < 0.3 else [])
    elif name == "commit":
        argv = ["commit", "-p", "-mmsg"]
        tail = paths if r.random() < 0.4 else []
    elif name == "stash":
        argv = r.choice([["stash", "push", "-p"]] * 6 + [["stash", "-p"], ["stash", "save", "-p"]])
        argv = list(argv)
        if r.random() < 0.1:
            argv.append("--staged")
        if r.random() < 0.25:
            argv.append(r.choice(["--keep-index", "--no-keep-index"]))
        if r.random() < 0.3:
            argv += ["-m", "note"]
        tail = paths
    else:
        raise ValueError(name)
    if tail:
        argv += ["--"] + tail
    return argv


def snapshot(repo, env):
    out = []
    for base, dirs, files in os.walk(repo):
        dirs[:] = sorted(d for d in dirs if d != ".git")
        for f in sorted(files + [d for d in dirs if os.path.islink(os.path.join(base, d))]):
            path = os.path.join(base, f)
            rel = os.path.relpath(path, repo)
            if os.path.islink(path):
                out.append("W %s -> %s" % (rel, os.readlink(path)))
            else:
                with open(path, "rb") as src:
                    out.append("W %s %o %r" % (rel, os.stat(path).st_mode & 0o111, src.read()))
    for args in (["ls-files", "-s"], ["ls-files", "-u"], ["status", "--porcelain=v2"],
                 ["for-each-ref"], ["log", "-g", "--format=%H %T %P %gs", "HEAD"],
                 ["log", "-g", "--format=%H %T %P %gs", "refs/stash"]):
        p = sh(repo, env, "-c", "color.ui=never", *args)
        out.append("$ %s %d\n%s" % (args[0], p.returncode, p.stdout.decode("latin-1")))
    gitdir = os.path.join(repo, ".git")
    out.append("F " + " ".join(sorted(f for f in os.listdir(gitdir)
                                      if f not in ("objects", "hooks", "info", "logs", "branches", "description"))))
    return out


def run_case(seed, case, root, commands, keep=None):
    r = random.Random("%s:%d" % (seed, case))
    top = os.path.join(root, "c%d" % case)
    os.makedirs(top)
    env = environment(top)
    editor = os.path.join(os.path.dirname(root), "editor.py")
    base = os.path.join(top, "base")
    sha256 = r.random() < 0.3
    names = build(r, base, env, sha256)
    argv = command(r, base, names, env, commands)
    keys = answers(r)
    subdir = r.random() < 0.1
    work = os.path.join(top, "w")
    results = []
    for who, program in (("git", ["git"]), ("ngit", [NGIT])):
        shutil.copytree(base, work, symlinks=True)
        state = os.path.join(top, "editor-count")
        if os.path.exists(state):
            os.remove(state)
        run_env = dict(env, GIT_EDITOR=editor, PM_STATE=state, PM_SEED="%s:%d" % (seed, case), PM_TOP=work)
        cwd = os.path.join(work, "d") if subdir else work
        try:
            p = subprocess.run(program + argv, cwd=cwd, env=run_env, input=keys, stdout=subprocess.PIPE,
                               stderr=subprocess.PIPE, timeout=60)
            code, out, err = p.returncode, p.stdout, p.stderr
        except subprocess.TimeoutExpired:
            code, out, err = "timeout", b"", b""
        results.append((snapshot(work, env), code, out, err))
        os.rename(work, os.path.join(top, who))
    g, n = results
    # git 2.47.3 dies on some hunk edits (it lets a mode change be edited);
    # there is nothing to compare then.
    if b"you want to use way too much memory" in g[3]:
        n = g
    kind = None
    for label, i in (("STATE", 0), ("STATUS", 1), ("OUT", 2), ("ERR", 3)):
        if g[i] != n[i]:
            kind = label
            break
    if kind and keep:
        with open(os.path.join(top, "report"), "w") as out:
            out.write("argv %r\nkeys %r\nsubdir %r sha256 %r\n" % (argv, keys, subdir, sha256))
            for who, res in (("git", g), ("ngit", n)):
                for label, value in zip(("state", "status", "out", "err"), res):
                    with open(os.path.join(top, who + "." + label), "wb") as f:
                        if label == "state":
                            f.write("\n".join(value).encode("utf-8", "surrogateescape"))
                        else:
                            f.write(value if isinstance(value, bytes) else str(value).encode())
    elif not keep:
        shutil.rmtree(top)
    return kind, argv, keys, n


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=60)
    parser.add_argument("--cases", type=int, default=0)
    parser.add_argument("--case", type=int)
    parser.add_argument("--keep")
    parser.add_argument("--commands", default="add,reset,checkout,restore,commit,stash")
    args = parser.parse_args()
    commands = args.commands.split(",")
    root = args.keep or tempfile.mkdtemp(prefix="patch-mode-")
    os.makedirs(root, exist_ok=True)
    editor = os.path.join(root, "editor.py")
    with open(editor, "w") as out:
        out.write(EDITOR)
    os.chmod(editor, 0o755)
    seeds = args.seeds.split(",")
    deadline = time.time() + args.seconds
    total = failed = 0
    case = 0
    while True:
        for seed in seeds:
            number = case if args.case is None else args.case
            kind, argv, keys, _ = run_case(seed, number, os.path.join(root, seed), commands, args.keep) \
                if os.path.isdir(os.path.join(root, seed)) or not os.makedirs(os.path.join(root, seed)) else None
            total += 1
            if kind:
                failed += 1
                print("%s %s:%d %s %r" % (kind, seed, number, " ".join(argv), keys[:60]), flush=True)
        case += 1
        if args.case is not None or time.time() > deadline or (args.cases and total >= args.cases):
            break
    print("cases %d differences %d" % (total, failed))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
