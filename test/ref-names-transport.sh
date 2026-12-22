#!/bin/sh
# Compare transport of byte-exact ref names with the reference Git implementation.
set -eu
ulimit -v 8388608
root=$(cd "$(dirname "$0")/.." && pwd)
python3 - "${NGIT_TOOL:-$root/bin/ngit}" "${GIT_TOOL:-git}" <<'PY'
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

ngit, git = sys.argv[1:]
env = dict(os.environ, LC_ALL="C.UTF-8", GIT_CONFIG_NOSYSTEM="1",
           GIT_CONFIG_GLOBAL=os.devnull, GIT_TEMPLATE_DIR="",
           GIT_AUTHOR_NAME="Author", GIT_AUTHOR_EMAIL="author@example.com",
           GIT_COMMITTER_NAME="Author", GIT_COMMITTER_EMAIL="author@example.com",
           GIT_AUTHOR_DATE="1700600000 +0000", GIT_COMMITTER_DATE="1700600000 +0000")

def run(tool, cwd, *args):
    return subprocess.run([tool, *args], cwd=cwd, env=env,
                          capture_output=True, stdin=subprocess.DEVNULL, timeout=90)

def setup(cwd, *args):
    result = run(git, cwd, *args)
    result.check_returncode()
    return result.stdout

def snapshot(root):
    observed = {}
    for name in ("client", "fetched", "remote.git", "cloned"):
        repo = root / name
        if not repo.is_dir():
            continue
        observed[name, "refs"] = setup(repo, "for-each-ref",
                                       "--format=%(refname) %(objectname) %(symref)")
        observed[name, "head"] = (repo / (".git/HEAD" if name != "remote.git" else "HEAD")).read_bytes()
        if name != "remote.git":
            observed[name, "status"] = setup(repo, "status", "--porcelain", "--branch")
            gitdir = repo / ".git"
            for path in (gitdir / "FETCH_HEAD", *(gitdir / "logs").rglob("*")):
                if path.is_file():
                    observed[name, str(path.relative_to(gitdir))] = path.read_bytes().replace(
                        os.fsencode(root), b"<repo>")
    return observed

with tempfile.TemporaryDirectory(prefix="ref-names-transport-") as temporary:
    base = Path(temporary) / "base"
    base.mkdir()
    setup(base, "init", "-q", "-b", "main", "seed")
    seed = base / "seed"
    setup(seed, "commit", "-qm", "initial", "--allow-empty")
    setup(base, "clone", "-q", "--bare", "seed", "remote.git")
    setup(base, "clone", "-q", "remote.git", "client")
    client = base / "client"
    setup(client, "remote", "set-url", "origin", "../remote.git")
    setup(seed, "commit", "-qm", "next", "--allow-empty")
    names = ("日本", "é", "a/日本", "ascii", "日本語の長い名前")
    for name in names:
        setup(seed, "branch", name)
        setup(seed, "tag", "tag/" + name)
        setup(client, "branch", "local/" + name)
        setup(client, "tag", "local/" + name)
        setup(client, "update-ref", "refs/remotes/origin/gone/" + name, "HEAD")
    setup(seed, "push", "-q", "../remote.git", "--all")
    setup(seed, "push", "-q", "../remote.git", "--tags")
    remote = base / "remote.git"
    setup(remote, "symbolic-ref", "HEAD", "refs/heads/" + names[0])
    shutil.copytree(client, base / "fetched")
    setup(base / "fetched", "fetch", "-q", "origin")
    cases = [
        ("client", "ls-remote", "--symref", "origin"),
        ("client", "ls-remote", "--exit-code", "origin", "a/日本"),
        ("client", "fetch", "origin"),
        ("fetched", "fetch", "origin"),
        ("fetched", "fetch", "--prune", "origin"),
        ("client", "fetch", "origin", "tag", "tag/é"),
        ("client", "fetch", "origin", "a/日本:other/é"),
        ("client", "push", "origin", "tag", "local/é"),
        ("client", "push", "origin", "refs/heads/local/a/日本:refs/heads/new/é"),
        ("client", "push", "origin", "--delete", "a/日本"),
        ("client", "push", "--all", "origin"),
        ("client", "push", "--force-with-lease=é:refs/heads/local/é", "origin", "refs/heads/local/é:é"),
        ("client", "pull", "--ff-only", "origin", "a/日本"),
        (".", "clone", "--no-local", "remote.git", "cloned"),
        (".", "clone", "--no-local", "--single-branch", "-b", "a/日本", "remote.git", "cloned"),
    ]
    failures = 0
    for cwd, *args in cases:
        observations = []
        for tool, directory in ((git, "git"), (ngit, "ngit")):
            root = base.parent / directory
            shutil.copytree(base, root)
            result = run(tool, root / cwd, *args)
            observations.append((result.returncode,
                                 result.stdout.replace(os.fsencode(root), b"<repo>"),
                                 result.stderr.replace(os.fsencode(root), b"<repo>"),
                                 snapshot(root)))
            shutil.rmtree(root)
        if observations[0] != observations[1]:
            failures += 1
            print("FAIL", *args)
            for label, expected, actual in zip(("status", "stdout", "stderr", "state"), *observations):
                if expected != actual:
                    if label == "state":
                        for key in sorted(expected.keys() | actual.keys()):
                            if expected.get(key) != actual.get(key):
                                print(" ", key, repr(expected.get(key)), repr(actual.get(key)))
                    else:
                        print(" ", label, repr(expected), repr(actual))
    print(f"{len(cases) - failures}/{len(cases)} Unicode transport comparisons passed")
    sys.exit(bool(failures))
PY
