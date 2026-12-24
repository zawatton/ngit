#!/usr/bin/env python3
"""Compare 200 reproducible plumbing diff option combinations with Git."""

import os
from pathlib import Path
import random
import resource
import subprocess
import tempfile


def run(command, repo, env, data=None):
    streams = {"input": data} if data is not None else {"stdin": subprocess.DEVNULL}
    return subprocess.run(
        command, cwd=repo, env=env, capture_output=True, check=False, **streams
    )


def fixture(repo, env):
    def git(*args):
        result = run(["git", *args], repo, env)
        result.check_returncode()
        return result.stdout

    git("init", "-q", "-b", "main")
    (repo / "dir").mkdir()
    (repo / "dir" / "one").write_text("one\ntwo\nthree\n")
    (repo / "old").write_text("".join(f"line {i}\n" for i in range(30)))
    (repo / "binary").write_bytes(b"old\0bytes")
    git("add", ".")
    git("commit", "-qm", "first")
    git("tag", "base")
    git("mv", "old", "dir/new")
    with (repo / "dir" / "new").open("a") as file:
        file.write("extra\n")
    (repo / "binary").write_bytes(b"new\0bytes")
    (repo / "dir" / "one").write_text("one\nthree\nthree\n")
    git("commit", "-qam", "second")
    (repo / "dir" / "one").write_text("one\nthree\nstaged\n")
    git("add", "dir/one")
    (repo / "dir" / "new").write_text("one\nthree\nworktree\n")
    (repo / "intent").write_text("one intent\n")
    git("add", "-N", "intent")
    return git("rev-list", "HEAD")


def cases():
    rng = random.Random(8627)
    formats = [
        [], ["-p"], ["--stat"], ["--numstat"], ["--shortstat"], ["--name-only"],
        ["--name-status"], ["--patch-with-raw"], ["--patch-with-stat"], ["--summary"],
        ["--quiet"], ["--check"], ["-s"], ["--dirstat=files,0"],
    ]
    switches = [
        ["-z"], ["-R"], ["-M"], ["-C", "--find-copies-harder"], ["--abbrev=10"],
        ["--full-index"], ["--no-prefix"], ["--relative=dir"], ["--exit-code"],
        ["--diff-filter=AM"], ["-Sone"], ["-Gthree"], ["--patience"], ["-w"],
    ]
    targets = [
        ("diff-tree", ["base", "HEAD"]), ("diff-tree", ["HEAD"]),
        ("diff-tree", ["--stdin"]), ("diff-tree", ["--root", "base"]),
        ("diff-index", ["HEAD"]), ("diff-index", ["--cached", "base"]),
        ("diff-files", []),
    ]
    seen = set()
    while len(seen) < 200:
        cmd, target = rng.choice(targets)
        options = rng.choice(formats) + [
            arg for group in rng.sample(switches, rng.randrange(4)) for arg in group
        ]
        if cmd == "diff-tree" and rng.randrange(2):
            options = ["-r", *options]
        path = rng.choice([[], ["--", "dir"], ["--", ":(glob)**/one"]])
        args = (cmd, *options, *target, *path)
        if args not in seen:
            seen.add(args)
            yield args


def index_state(index):
    info = index.stat()
    return index.read_bytes(), info.st_ino, info.st_mtime_ns


def main():
    soft, hard = resource.getrlimit(resource.RLIMIT_AS)
    limit = 8388608 * 1024
    resource.setrlimit(resource.RLIMIT_AS, (limit if soft < 0 else min(soft, limit), hard))
    ngit = str(Path(__file__).resolve().parents[1] / "bin" / "ngit")
    failures = 0
    with tempfile.TemporaryDirectory(prefix="ngit-plumbing-") as temp:
        repo = Path(temp) / "repo"
        repo.mkdir()
        home = Path(temp) / "home"
        home.mkdir()
        env = dict(
            os.environ, HOME=str(home), GIT_CONFIG_NOSYSTEM="1", LC_ALL="C",
            GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.org",
            GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.org",
            GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
        )
        revisions = fixture(repo, env)
        index = repo / ".git" / "index"
        before = index_state(index)
        for args in cases():
            data = revisions if "--stdin" in args else None
            expected = run(["git", *args], repo, env, data)
            actual = run([ngit, *args], repo, env, data)
            match = True
            for attr in ("returncode", "stdout", "stderr"):
                want, got = getattr(expected, attr), getattr(actual, attr)
                if want != got:
                    if match:
                        print("FAIL", *args)
                    match = False
                    print(f"  {attr}: git={want!r} ngit={got!r}")
            if index_state(index) != before:
                raise RuntimeError(f"Index changed while running {args!r}")
            failures += not match
    print(f"Random plumbing diff: {200 - failures} passed, {failures} failed")
    return bool(failures)


if __name__ == "__main__":
    raise SystemExit(main())
