#!/usr/bin/env python3
"""Compare `add -i', `commit --interactive' and `clean -i' of git and ngit.

Random repository states (those of patch-mode-random.py plus untracked files)
receive random answers, cut short at a random prompt.  In some cases the input
is paced prompt by prompt and files change while a prompt waits.  Index, work
tree and HEAD are compared first, then the exit status, then the output.
Everything, `clean' included, runs only in copies below a new temporary folder.

  interactive-menu-random.py [--seeds 1,2] [--seconds 60] [--cases N]
                             [--commands add,commit,clean] [--case N --keep DIR]
"""

import argparse
import importlib.util
import os
import re
import random
import select
import shutil
import subprocess
import sys
import tempfile
import time
import zlib

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location("patch_mode_random",
                                              os.path.join(HERE, "patch-mode-random.py"))
pm = importlib.util.module_from_spec(spec)
spec.loader.exec_module(pm)
NGIT = os.path.abspath(pm.NGIT)


def untracked(r, repo, env):
    pool = ["u1", "u2.c", "u3.o", "sp u", "q\"q", "\u00e9t", "-dash", "Cap", "d/u4",
            "nd/x", "nd/y.o", "nd/deep/z", "ig/w", "ignored2.log", "a*b", "tab\tx", "1", "2-3"]
    for name in r.sample(pool, r.randint(0, 9)):
        path = os.path.join(repo, name)
        if os.path.isdir(os.path.dirname(path)) or not os.path.lexists(os.path.dirname(path)):
            os.makedirs(os.path.dirname(path), exist_ok=True)
            pm.write(path, pm.text(r, r.randint(0, 3)))
    if r.random() < 0.15:
        pm.sh(repo, env, "init", "-q", "nest" if r.random() < 0.6 else "nd/nest")
    if r.random() < 0.1:
        os.makedirs(os.path.join(repo, "empty", "er"), exist_ok=True)
    if r.random() < 0.3:
        with open(os.path.join(repo, ".git", "info", "exclude"), "w") as out:
            out.write("*.o\nig/\n")


def line(r, words):
    out = []
    for _ in range(r.choice([1, 1, 1, 1, 2, 3])):
        out.append(r.choice(words))
    return r.choice([" ", " ", ","]).join(out)


def answers(r, command, names):
    numbers = ["1", "1", "2", "3", "4", "9", "0", "1-2", "2-", "-1", "-2-3", "3-1", "1-99", "*", "-*"]
    files = names + ["u1", "u", "f", "d/", "nd/", "sp", "added", "ne", "ig"]
    if command == "clean":
        main = ["1", "2", "3", "4", "5", "6", "c", "f", "s", "a", "q", "h", "?", "",
                "clean", "Filter", "ask each", "1 2", "7", "zz", " 3 "]
        inner = numbers + files + ["y", "n", "yes", "Y", "ye", "yess", "", "", "?",
                                   "*.o", "u*", "!u1", "d/", "nd", "/u1", "*", "[", "**/z"]
    else:
        main = ["1", "2", "3", "4", "5", "6", "7", "8", "s", "u", "u", "r", "r", "a", "a", "p", "p",
                "d", "q", "h", "?", "", "*", "up", "add untracked", "add", "st", "1-2", "9", "zz"]
        inner = numbers + files + ["", "", "", "?", "y", "y", "n", "q", "a", "d", "s", "e", "j",
                                   "k", "g1", "/a"]
    lines = []
    for _ in range(r.randint(0, 18)):
        roll = r.random()
        if roll < 0.35:
            lines.append(r.choice(main))
        else:
            lines.append(line(r, inner))
    # CR endings, drawn apart so that the other cases keep their seeds.
    cr = random.Random(zlib.crc32("\n".join(lines).encode()))
    lines = [x + "\r" if cr.random() < 0.03 else x for x in lines]
    data = "".join(x + "\n" for x in lines).encode()
    if data and r.random() < 0.15:
        data = data[:-1]
    return data


def command(r, names, commands):
    kind = r.choice(commands)
    tail = []
    if r.random() < 0.15:
        tail = [r.choice(names + ["d", ".", "nomatch", "f*", ":(exclude)f1", "u1", "nd"])]
    if kind == "add":
        argv = ["add", r.choice(["-i", "--interactive"])]
    elif kind == "commit":
        argv = ["commit", "--interactive", "-mmsg"]
    else:
        argv = ["clean", r.choice(["-i", "-i", "--interactive"])]
        for option, chance in (("-d", 0.6), ("-x", 0.2), ("-X", 0.12), ("-n", 0.1), ("-q", 0.1),
                               ("-f", 0.2), ("-ff", 0.08)):
            if r.random() < chance:
                argv.append(option)
        if r.random() < 0.1:
            argv += ["-e", r.choice(["u*", "*.c", "nd/", "!u1"])]
    if tail:
        argv += ["--"] + tail
    return kind, argv


def mutate(r, work):
    """Change files the way an editor might while a prompt waits."""
    found = sorted(os.path.relpath(os.path.join(base, f), work)
                   for base, dirs, files in os.walk(work) if ".git" not in base.split(os.sep)
                   for f in files)
    what = r.random()
    if not found or what < 0.3:
        pm.write(os.path.join(work, "late%d" % r.randrange(3)), b"late\n")
        return
    path = os.path.join(work, r.choice(found))
    if os.path.islink(path):
        return
    if what < 0.6:
        with open(path, "ab") as out:
            out.write(b"appended\n")
    elif what < 0.75:
        os.remove(path)
    else:
        pm.write(path, pm.text(r, 4))


def paced(argv, cwd, env, data, work, seed):
    """Send DATA one line per prompt, changing files between some of them."""
    r = random.Random(seed)
    p = subprocess.Popen(argv, cwd=cwd, env=env, stdin=subprocess.PIPE,
                         stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    out = b""
    lines = data.splitlines(True)

    def wait():
        nonlocal out
        fresh, end = False, time.time() + 30
        while time.time() < end:
            ready = select.select([p.stdout], [], [], 0.4 if fresh else 0.05)[0]
            if ready:
                chunk = os.read(p.stdout.fileno(), 65536)
                if not chunk:
                    return False
                out += chunk
                fresh = True
            elif fresh and out.replace(b"\x1b[m", b"").endswith((b"> ", b"? ")):
                return True
            elif p.poll() is not None:
                return False
        return False

    for one in lines:
        if not wait():
            break
        if r.random() < 0.3:
            mutate(r, work)
        try:
            p.stdin.write(one)
            p.stdin.flush()
        except BrokenPipeError:
            break
    code, rest, err = drain(p)
    return code, out + rest, err


def drain(p, data=None):
    """Feed DATA and collect the output, with bounds on time and size.

    git repeats a prompt for ever at end of input in some states, which
    fills memory long before a time limit ends it."""
    if data is not None:
        try:
            p.stdin.write(data)
        except BrokenPipeError:
            pass
    if not p.stdin.closed:
        try:
            p.stdin.close()
        except BrokenPipeError:
            pass
    got = {p.stdout: [], p.stderr: []}
    open_pipes, size, end = list(got), 0, time.time() + 30
    while open_pipes:
        if size > 1 << 22 or time.time() > end:
            p.kill()
            p.wait()
            return "timeout", b"", b""
        for pipe in select.select(open_pipes, [], [], 0.5)[0]:
            chunk = os.read(pipe.fileno(), 65536)
            size += len(chunk)
            got[pipe].append(chunk)
            if not chunk:
                open_pipes.remove(pipe)
    p.wait()
    return p.returncode, b"".join(got[p.stdout]), b"".join(got[p.stderr])


def deletes_less(g, n):
    """Whether state N keeps every file state G keeps and differs in nothing else."""
    files_g = {x for x in g if x.startswith("W ")}
    files_n = {x for x in n if x.startswith("W ")}
    rest_g = [x for x in g if not x.startswith("W ")]
    rest_n = [x for x in n if not x.startswith("W ")]
    if not files_g < files_n or len(rest_g) != len(rest_n):
        return False
    return all(a == b or (a.startswith("$ status") and set(a.split("\n")) <= set(b.split("\n")))
               for a, b in zip(rest_g, rest_n))


def without_late(state):
    """STATE without the untracked files the harness makes while ngit runs."""
    out = []
    for x in state:
        if re.match(r"W (d/)?late\d ", x):
            continue
        if x.startswith("$ status"):
            x = "\n".join(y for y in x.split("\n") if not re.match(r"\? (d/)?late\d$", y))
        out.append(x)
    return out


def known(argv, g, n):
    """Name the decided difference between results G and N, or None.

    docs/development.org lists them.  A rule never accepts a state in which
    ngit deleted or staged something that git did not."""
    # git answers the remaining "ask each" prompts with the last reply at end
    # of input; ngit stops asking and deletes nothing more.
    if (argv[0] == "clean" and deletes_less(g[0], n[0]) and g[1] == n[1]
            and re.search(rb"\[y/N\]\? \n(Removing [^\n]*\n|Skipping [^\n]*\n)*\Z", n[2])):
        return "ask-each-eof"
    # A chosen file vanishes while the prompt waits: git dies, ngit reports
    # it and returns to the menu.  The harness goes on writing its "late"
    # files under the program still running; nothing else may differ.
    if (g[1] == 128 and n[1] in (0, 1) and b"fatal: unable to stat" in g[3]
            and b"error: could not stage" in n[3]
            and without_late(g[0]) == without_late(n[0])):
        return "vanished-file"
    if g[0] != n[0]:
        return None
    # After an `add' which fails on a repository without a commit, git keeps
    # the paths it had taken in memory, and its lock.  Only the text may
    # differ; a later STATE difference from this stays a difference.
    if g[1] == n[1] and b"does not have a commit checked out" in g[3]:
        return "git-after-failed-add"
    # git repeats its prompt for ever at end of input.
    if g[1] == "timeout" and n[1] != "timeout":
        return "git-loops-at-eof"
    return None


def run_case(seed, case, root, commands, keep):
    r = random.Random("%s:%d" % (seed, case))
    top = os.path.join(root, "%s-c%d" % (seed, case))
    os.makedirs(top)
    env = pm.environment(top)
    env["GIT_CEILING_DIRECTORIES"] = root
    base = os.path.join(top, "base")
    sha256 = r.random() < 0.25
    names = pm.build(r, base, env, sha256)
    kind, argv = command(r, names, commands)
    untracked(r, base, env)
    if r.random() < 0.05 and kind != "clean":
        pm.sh(base, env, "update-ref", "-d", "HEAD")
    # commit prints no colored status in ngit; that is not the menu's doing.
    if kind == "commit":
        pm.sh(base, env, "config", "--unset", "color.ui")
    elif r.random() < 0.08:
        pm.sh(base, env, "config", "color.ui", "always")
    if kind == "clean":
        for key, value, chance in (("column.ui", r.choice(["row", "column dense", "never"]), 0.1),
                                   ("clean.requireforce", "false", 0.2)):
            if r.random() < chance:
                pm.sh(base, env, "config", key, value)
    elif r.random() < 0.05:
        sub = os.path.join(base, "sub")
        pm.sh(base, env, "init", "-q", "--object-format=" + ("sha256" if sha256 else "sha1"), "sub")
        pm.sh(sub, env, "commit", "-qm", "s", "--allow-empty")
        pm.sh(base, env, "add", "sub")
        pm.sh(sub, env, "commit", "-qm", "t", "--allow-empty")
    data = answers(r, kind, names)
    slow = r.random() < 0.08
    subdir = r.random() < 0.15
    if r.random() < 0.2:
        env["COLUMNS"] = str(r.choice([20, 40, 100]))
    work = os.path.join(top, "w")
    results = []
    for who, program in (("git", ["git"]), ("ngit", [NGIT])):
        shutil.copytree(base, work, symlinks=True)
        state = os.path.join(top, "editor-count")
        if os.path.exists(state):
            os.remove(state)
        run_env = dict(env, GIT_EDITOR=os.path.join(root, "editor.py"), PM_STATE=state,
                       PM_SEED="%s:%d" % (seed, case), PM_TOP=work)
        cwd = os.path.join(work, "d") if subdir else work
        # clean deletes files: never outside the throwaway root.
        assert os.path.realpath(cwd).startswith(os.path.realpath(root) + os.sep)
        if slow:
            code, out, err = paced(program + argv, cwd, run_env, data, work, "%s:%d" % (seed, case))
        else:
            p = subprocess.Popen(program + argv, cwd=cwd, env=run_env, stdin=subprocess.PIPE,
                                 stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            code, out, err = drain(p, data)
        results.append((pm.snapshot(work, env), code, out.replace(top.encode(), b"TOP"),
                        err.replace(top.encode(), b"TOP")))
        os.rename(work, os.path.join(top, who))
    g, n = results
    difference = None
    for label, i in (("STATE", 0), ("STATUS", 1), ("OUT", 2), ("ERR", 3)):
        if g[i] != n[i]:
            difference = label
            break
    reason = difference and known(argv, g, n)
    if reason:
        difference = "KNOWN " + reason
    if difference and keep:
        with open(os.path.join(top, "report"), "w") as out:
            out.write("argv %r\nkeys %r\nsubdir %r sha256 %r paced %r\n"
                      % (argv, data, subdir, sha256, slow))
        for who, res in (("git", g), ("ngit", n)):
            for label, value in zip(("state", "status", "out", "err"), res):
                with open(os.path.join(top, who + "." + label), "wb") as f:
                    if label == "state":
                        f.write("\n".join(value).encode("utf-8", "surrogateescape"))
                    else:
                        f.write(value if isinstance(value, bytes) else str(value).encode())
    else:
        shutil.rmtree(top, ignore_errors=True)
    return difference, argv, data


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=60)
    parser.add_argument("--cases", type=int, default=0)
    parser.add_argument("--case", type=int)
    parser.add_argument("--start", type=int, default=0)
    parser.add_argument("--keep")
    parser.add_argument("--commands", default="add,commit,clean")
    args = parser.parse_args()
    root = os.path.abspath(args.keep) if args.keep else tempfile.mkdtemp(prefix="menu-random-")
    os.makedirs(root, exist_ok=True)
    editor = os.path.join(root, "editor.py")
    with open(editor, "w") as out:
        out.write(pm.EDITOR)
    os.chmod(editor, 0o755)
    deadline = time.time() + args.seconds
    total = failed = decided = 0
    case = args.start
    while True:
        for seed in args.seeds.split(","):
            number = case if args.case is None else args.case
            difference, argv, data = run_case(seed, number, root, args.commands.split(","), args.keep)
            total += 1
            if difference:
                if difference.startswith("KNOWN"):
                    decided += 1
                else:
                    failed += 1
                print("%s %s:%d %s %r" % (difference, seed, number, " ".join(argv), data[:60]),
                      flush=True)
        case += 1
        if args.case is not None or time.time() > deadline or (args.cases and total >= args.cases):
            break
    print("cases %d differences %d known %d" % (total, failed, decided))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
