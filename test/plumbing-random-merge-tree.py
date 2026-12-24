#!/usr/bin/env python3
"""Compare seeded three-way tree merges against installed Git."""

import argparse
import os
from pathlib import Path
import random
import shutil
import subprocess
import tempfile


def run(command, repo, env, *args, data=None):
    return subprocess.run(
        [str(command), *args], cwd=repo, env=env, input=data if data is not None else b"",
        capture_output=True,
    )


def git(repo, env, *args):
    result = run("git", repo, env, *args)
    if result.returncode:
        raise RuntimeError(f"git {args}: {result.stderr!r}")
    return result.stdout


def change(repo, path, action, serial):
    target = repo / path
    if action == "delete":
        target.unlink()
    elif action != "keep":
        target.write_text(f"{action} {serial}\ncommon\n", encoding="ascii")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--count", type=int, default=12)
    parser.add_argument("--seed", type=int, default=20261224)
    options = parser.parse_args()
    randomizer = random.Random(options.seed)
    ngit = Path(__file__).resolve().parents[1] / "bin" / "ngit"

    with tempfile.TemporaryDirectory(prefix="ngit-random-merge-", dir="/tmp") as directory:
        top = Path(directory)
        home = top / "home"
        home.mkdir()
        repo = top / "repo"
        repo.mkdir()
        env = dict(
            os.environ, HOME=str(home), GIT_CONFIG_NOSYSTEM="1", LC_ALL="C",
            GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.org",
            GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.org",
            GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
        )
        git(repo, env, "init", "-qb", "base")
        files = ["a", "b", "dir/c", "dir/with tab\t", "utf-é"]
        (repo / "dir").mkdir()
        for path in files:
            (repo / path).write_text(f"base {path}\ncommon\n", encoding="utf-8")
        git(repo, env, "add", ".")
        git(repo, env, "commit", "-qm", "base")

        comparisons = 0
        for serial in range(options.count):
            for side in ("left", "right"):
                git(repo, env, "checkout", "-qB", side, "base")
                for path in files:
                    action = randomizer.choice(("keep", "delete", "same", side))
                    change(repo, path, action, serial)
                for path in ("add", f"{side}-new"):
                    if randomizer.choice((False, True)):
                        change(repo, path, side, serial)
                git(repo, env, "add", "-A")
                git(repo, env, "commit", "--allow-empty", "-qm", f"{side} {serial}")
            git(repo, env, "checkout", "-q", "base")
            worktree = {path: (repo / path).read_bytes() for path in files}
            index = (repo / ".git" / "index").read_bytes()
            cases = [
                (("--write-tree", "left", "right"), None),
                (("-z", "--name-only", "right", "left"), None),
                (("--stdin",), b"left right\nbase -- right left\nbase base\n"),
                (("--trivial-merge", "base", "left", "right"), None),
            ]
            with tempfile.TemporaryDirectory(dir=top) as oracle_directory:
                oracle = Path(oracle_directory) / "repo"
                shutil.copytree(repo, oracle)
                for arguments, data in cases:
                    expected = run("git", oracle, env, "merge-tree", *arguments, data=data)
                    actual = run(ngit, repo, env, "merge-tree", *arguments, data=data)
                    if (actual.returncode, actual.stdout, actual.stderr) != (
                        expected.returncode, expected.stdout, expected.stderr
                    ):
                        raise SystemExit(
                            f"seed {options.seed}, round {serial}, {arguments!r}\n"
                            f"git:  {expected.returncode} {expected.stdout!r} {expected.stderr!r}\n"
                            f"ngit: {actual.returncode} {actual.stdout!r} {actual.stderr!r}"
                        )
                    comparisons += 1
                objects = ("cat-file", "--batch-all-objects", "--batch-check")
                assert git(repo, env, *objects) == git(oracle, env, *objects)
            assert (repo / ".git" / "index").read_bytes() == index
            assert git(repo, env, "status", "--porcelain") == b""
            assert {path: (repo / path).read_bytes() for path in files} == worktree
        print(f"merge-tree: {comparisons} comparisons passed (seed {options.seed})")


if __name__ == "__main__":
    main()
