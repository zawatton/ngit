#!/usr/bin/env python3
"""Random superproject histories and dirty states; git and ngit at one path.

Usage: submodule-recurse-random.py BIN COUNT SCRATCH [FIRST-SEED]
"""
import os
from pathlib import Path
import random
import re
import shutil
import subprocess
import sys

ngit = os.path.abspath(sys.argv[1])
count = int(sys.argv[2])
scratch = Path(sys.argv[3]).resolve()
first = int(sys.argv[4]) if len(sys.argv) > 4 else 0
scratch.mkdir(parents=True, exist_ok=True)
config = scratch / "gitconfig"
config.write_text('[protocol "file"]\n\tallow = always\n[init]\n\tdefaultBranch = main\n')
env = {**os.environ, "LC_ALL": "C", "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": str(config),
       "GIT_AUTHOR_NAME": "a", "GIT_AUTHOR_EMAIL": "a@x", "GIT_COMMITTER_NAME": "a",
       "GIT_COMMITTER_EMAIL": "a@x", "GIT_AUTHOR_DATE": "1700000000 +0000",
       "GIT_COMMITTER_DATE": "1700000000 +0000"}


def run(cwd, *args, tool="git", check=False):
    proc = subprocess.run([tool, *args], cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    if check and proc.returncode:
        raise RuntimeError(f"{args}: {proc.stdout!r}")
    return proc.returncode, proc.stdout


def git(cwd, *args):
    return run(cwd, *args, check=True)


def commit(cwd, message):
    git(cwd, "commit", "-qam", message, "--allow-empty")


def history(rng, root):
    """Build sub and super; return the revisions of super."""
    git(root, "init", "-q", "sub")
    sub = root / "sub"
    (sub / "f").write_text("1\n")
    git(sub, "add", "f")
    commit(sub, "s0")
    git(root, "init", "-q", "super")
    top = root / "super"
    (top / "t").write_text("top\n")
    git(top, "add", "t")
    commit(top, "c0")
    revs, state = ["c0"], None
    git(top, "tag", "c0")
    for n in range(1, rng.randint(3, 5)):
        if state != "sm":
            if state:
                git(top, "rm", "-qr", "sm")
            git(top, "submodule", "add", "-q", "--force", "--name", "sm", "../sub", "sm")
            state = "sm"
        else:
            action = rng.choice(["update", "update", "remove", "file", "dir", "keep"])
            if action == "update":
                (top / "sm" / rng.choice("fgh")).write_text(f"{n}\n")
                git(top / "sm", "add", "-A")
                commit(top / "sm", f"s{n}")
                git(top, "add", "sm")
            elif action != "keep":
                git(top, "rm", "-qr", "sm")
                state = None
                if action != "remove":
                    path = top / "sm"
                    state = action
                    if action == "dir":
                        path.mkdir()
                        path = path / "f"
                    path.write_text("plain\n")
                    git(top, "add", "sm")
        commit(top, f"c{n}")
        git(top, "tag", f"c{n}")
        revs.append(f"c{n}")
    return revs


def dirty(rng, top):
    sm = top / "sm"
    if not (sm / ".git").exists():
        return
    for kind in rng.sample(["edit", "stage", "untracked", "head", "none", "none"],
                           rng.randint(1, 2)):
        if kind in ("edit", "stage"):
            (sm / rng.choice("fg")).write_text("dirty\n")
            if kind == "stage":
                git(sm, "add", "-A")
        elif kind == "untracked":
            (sm / rng.choice("fghu")).exists() or (sm / "u").write_text("u\n")
        elif kind == "head":
            git(sm, "commit", "-q", "--allow-empty", "-m", "local")


def command(rng, revs):
    r = "--recurse-submodules"
    rev = rng.choice(revs)
    return rng.choice([
        ["checkout", r, rev], ["checkout", "-f", r, rev], ["switch", r, "--detach", rev],
        ["switch", r, "--discard-changes", "--detach", rev], ["reset", r, "--hard", rev],
        ["reset", r, "--keep", rev], ["reset", r, "--merge", rev], ["reset", r, rev],
        ["restore", r, f"--source={rev}", "sm"], ["restore", r, "-S", "-W", f"--source={rev}", "."],
        ["checkout", r, rev, "--", "."], ["read-tree", "-m", "-u", r, "HEAD", rev],
        ["read-tree", "--reset", "-u", r, rev]])


def snapshot(top):
    out = []
    for cwd in (top, top / "sm"):
        if cwd == top or (cwd / ".git").exists():
            for args in (["ls-files", "-s"], ["rev-parse", "HEAD"],
                         ["status", "--porcelain", "--ignore-submodules=none"]):
                out.append(run(cwd, *args)[1])
    for path in sorted(top.rglob("*")):
        rel = path.relative_to(top).as_posix()
        if ".git" in path.relative_to(top).parts[:-1] and not rel.endswith(("modules/sm/config",
                                                                           "modules/sm/HEAD")):
            continue
        if path.is_file() and path.name != "index" and not rel.startswith(".git/logs"):
            if not rel.startswith(".git/") or rel.startswith(".git/modules/sm/"):
                out.append(f"{rel} {path.read_bytes()!r}".encode())
        elif path.is_dir() and not rel.startswith(".git"):
            out.append(f"{rel}/".encode())
    return b"\n".join(out)


def deliberate(args, base_state, git_result, ngit_result):
    """Whether ngit differs only because it keeps what git would destroy."""
    (s1, _, d1), (s2, o2, d2) = git_result, ngit_result
    # A file takes over a submodule that holds work: refused, nothing changed.
    if s2 and b"not replacing it with a file" in o2:
        return d2 == base_state
    # Without -f, git still forces the submodule once its dry run passed and
    # overwrites edits of files that are the same in both commits.  Only those
    # files, their status and the status of the submodule may differ.
    forced = {"-f", "--discard-changes", "--hard", "--reset"} & set(args)
    moving = (args[0] in ("checkout", "switch", "read-tree") and "--" not in args
              or args[0] == "reset" and {"--keep", "--merge"} & set(args))
    if forced or not moving or s1 != s2:
        return False
    git_lines, ngit_lines = set(d1.split(b"\n")), set(d2.split(b"\n"))
    kept = [n for n in (b"f", b"g", b"h")
            if b"sm/" + n + b" b'dirty\\n'" in ngit_lines - git_lines]

    def allowed(line):
        if re.fullmatch(rb"[ MADm?]{2} sm", line):
            return True
        return any(line.startswith(b"sm/" + n + b" b'") or line.endswith(b"\t" + n)
                   or re.fullmatch(rb"[ MAD]{2} " + n, line) for n in kept)

    return bool(kept) and all(allowed(line) for line in git_lines ^ ngit_lines)


bad_state = bad_output = accepted = 0
for seed in range(first, first + count):
    rng = random.Random(seed)
    base, work = scratch / "base", scratch / "work"
    for path in (base, work):
        shutil.rmtree(path, ignore_errors=True)
    base.mkdir()
    work.mkdir()
    # Build at the final path, so recorded URLs match.
    revs = history(rng, work)
    top = work / "super"
    git(top, "checkout", "-qf", "--recurse-submodules", rng.choice(revs))
    dirty(rng, top)
    args = command(rng, revs)
    shutil.copytree(work, base, symlinks=True, dirs_exist_ok=True)
    results = []
    for tool in ("git", ngit):
        shutil.rmtree(work)
        shutil.copytree(base, work, symlinks=True)
        for cwd in (top, top / "sm"):
            if cwd == top or (cwd / ".git").exists():
                run(cwd, "update-index", "-q", "--refresh")
        before = snapshot(top)
        status, output = run(top, *args, tool=tool)
        results.append((status, output, snapshot(top)))
    (s1, o1, d1), (s2, o2, d2) = results
    if (s1 != s2 or d1 != d2) and deliberate(args, before, *results):
        accepted += 1
    elif s1 != s2 or d1 != d2:
        bad_state += 1
        lines = set(d1.split(b"\n")) ^ set(d2.split(b"\n"))
        if os.environ.get("SHOW"):
            print("git only", set(d1.split(b"\n")) - set(d2.split(b"\n")))
        print(f"STATE seed {seed} {' '.join(args)} status {s1}/{s2}\n  git  {o1[-200:]!r}\n"
              f"  ngit {o2[-200:]!r}\n  {sorted(lines)[:4]}", flush=True)
    elif o1 != o2:
        bad_output += 1
        print(f"OUTPUT seed {seed} {' '.join(args)}", flush=True)
        if os.environ.get("SHOW"):
            print(" git", sorted(set(o1.split(b"\n")) - set(o2.split(b"\n")))[:3], "\n ngit", sorted(set(o2.split(b"\n")) - set(o1.split(b"\n")))[:3])
print(f"{count} cases: {bad_state} state/status differences, {accepted} deliberate, "
      f"{bad_output} output only")
sys.exit(1 if bad_state else 0)
