#!/usr/bin/env python3
"""Compare seeded update-ref transactions and repository state with Git."""
import argparse
import os
from pathlib import Path
import random
import select
import shutil
import signal
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
ZERO = "0" * 40


def run(command, repo, env, data=None):
    result = subprocess.run(
        command, cwd=repo, env=env, input=data,
        stdin=subprocess.DEVNULL if data is None else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=False,
    )
    return result.returncode, result.stdout, result.stderr


def state(repo):
    gitdir = repo / ".git"
    files = [gitdir / "HEAD", gitdir / "packed-refs"]
    files.extend((gitdir / "refs").rglob("*"))
    files.extend((gitdir / "logs").rglob("*"))
    files.extend(gitdir.glob("*.lock"))
    return {str(path.relative_to(gitdir)): path.read_bytes()
            for path in files if path.is_file()}


def transaction(rng, oid):
    records = []
    nul = rng.choice([True, False])
    explicit = rng.choice([True, False])
    action = rng.choice(["commit", "abort", "eof"]) if explicit else "commit"
    words = [("start", [])] if explicit else []
    names = rng.sample(["refs/heads/a", "refs/heads/b", "refs/heads/c",
                        "refs/heads/one", "refs/heads/two", "refs/tags/t"],
                       rng.randint(1, 4))
    for ref in names:
        op = rng.choice(["create", "update", "delete", "verify"])
        old = rng.choice(["", oid[0], oid[1]])
        if op == "verify":
            old = old or ZERO
        tail = []
        if op in ("create", "update"):
            tail.append(rng.choice(oid))
        if op != "create" and (nul or old):
            tail.append(old)
        words.append((op + " " + ref, tail))
    if explicit and action != "eof":
        if action == "commit" and rng.choice([True, False]):
            words.append(("prepare", []))
        words.append((action, []))
    separator = "\0" if nul else "\n"
    for first, fields in words:
        if nul:
            records.extend([first, *fields])
        else:
            records.append(" ".join([first, *fields]))
    args = ["update-ref", "--stdin", "-m", "transaction"]
    if nul:
        args.append("-z")
    return args, (separator.join(records) + separator).encode()


def expect_line(pipe, expected):
    if not select.select([pipe], [], [], 5)[0] or pipe.readline() != expected:
        raise AssertionError(f"did not receive {expected!r}")


def interrupted(tool, repo, env, during_hook=False):
    gitdir = repo / ".git"
    lock = gitdir / "refs" / "heads" / "interrupted.lock"
    hook = gitdir / "hooks" / "reference-transaction"
    if during_hook:
        hook.write_text('#!/bin/sh\n[ "$1" = prepared ] || exit 0\n'
                        'echo waiting >&2\nexec sleep 30\n')
        hook.chmod(0o755)
    before = state(repo)
    with subprocess.Popen(
        [tool, "update-ref", "--stdin"], cwd=repo, env=env,
        stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE, bufsize=0,
    ) as proc:
        try:
            proc.stdin.write(b"start\ncreate refs/heads/interrupted HEAD\nprepare\n")
            proc.stdin.flush()
            expect_line(proc.stdout, b"start: ok\n")
            if during_hook:
                expect_line(proc.stderr, b"waiting\n")
            else:
                expect_line(proc.stdout, b"prepare: ok\n")
            assert lock.exists(), "prepare did not hold the ref lock"
            proc.send_signal(signal.SIGTERM)
            proc.wait(timeout=5)
            assert proc.returncode in (-signal.SIGTERM, 128 + signal.SIGTERM)
        finally:
            if proc.poll() is None:
                proc.kill()
    assert state(repo) == before, "an interrupted transaction changed refs or left a lock"


def check_hook_rejection(sides, env):
    results = []
    commands = b"start\ncreate refs/heads/rejected HEAD\nprepare\ncommit\n"
    for tool, repo in sides:
        hook = repo / ".git" / "hooks" / "reference-transaction"
        original = hook.read_bytes()
        before = state(repo)
        try:
            hook.write_bytes(original + b'\n[ "$1" != prepared ]\n')
            results.append(run([tool, "update-ref", "--stdin"], repo, env, commands))
            assert state(repo) == before, "a rejected hook left changes or locks"
        finally:
            hook.write_bytes(original)
    assert results[0][0] == 128 and results[0] == results[1], results


def check_preflight(tool, repo, env):
    blocked = repo / ".git" / "logs" / "refs" / "heads" / "blocked"
    blocked.mkdir()
    (blocked / "child").touch()
    before = state(repo)
    commands = (b"start\ncreate refs/heads/preflight HEAD\n"
                b"create refs/heads/blocked HEAD\nprepare\ncommit\n")
    code, output, error = run([tool, "update-ref", "--stdin"], repo, env, commands)
    assert code == 128 and output == b"start: ok\nprepare: ok\n"
    assert b"there are still logs under" in error
    assert state(repo) == before, "a failed batch published a ref or reflog"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--count", type=int, default=24)
    parser.add_argument("--ngit", default=str(ROOT / "bin" / "ngit"))
    args = parser.parse_args()
    rng = random.Random(args.seed)
    tool = str(Path(args.ngit).resolve())
    with tempfile.TemporaryDirectory(prefix="ngit-random-update-ref-") as directory:
        base = Path(directory)
        home = base / "home"
        home.mkdir()
        env = dict(os.environ, HOME=str(home), XDG_CONFIG_HOME=str(home),
                   LC_ALL="C", GIT_CONFIG_NOSYSTEM="1",
                   GIT_CONFIG_GLOBAL=os.devnull, GIT_AUTHOR_NAME="Test",
                   GIT_AUTHOR_EMAIL="test@example.org", GIT_COMMITTER_NAME="Test",
                   GIT_COMMITTER_EMAIL="test@example.org",
                   GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
        fixture = base / "fixture"
        fixture.mkdir()
        for command in (
            ["init", "-q", "-b", "main"],
            ["commit", "--allow-empty", "-qm", "one"],
            ["commit", "--allow-empty", "-qm", "two"],
            ["branch", "one", "HEAD~1"],
            ["branch", "two"],
            ["pack-refs", "--all"],
        ):
            assert run(["git", *command], fixture, env)[0] == 0
        oid = run(["git", "rev-parse", "HEAD~1", "HEAD"], fixture, env)[1].decode().split()
        hook = fixture / ".git" / "hooks" / "reference-transaction"
        hook.write_text('#!/bin/sh\nprintf "%s\\n" "$1" >&2\ncat >&2\n')
        hook.chmod(0o755)
        sides = [(command, base / name) for command, name in (("git", "git"), (tool, "ngit"))]
        for _, repo in sides:
            shutil.copytree(fixture, repo)
        for i in range(args.count):
            command, data = transaction(rng, oid)
            results = [run([binary, *command], repo, env, data) for binary, repo in sides]
            if results[0] != results[1]:
                raise AssertionError((i, command, data, results))
            left, right = [state(repo) for _, repo in sides]
            if left != right:
                differing = sorted(path for path in set(left) | set(right)
                                   if left.get(path) != right.get(path))
                raise AssertionError((i, command, data,
                                      [(path, left.get(path), right.get(path)) for path in differing]))
        repeated = (b"start\ncreate refs/heads/repeat HEAD\nprepare\ncommit\n"
                    b"start\ndelete refs/heads/repeat\nprepare\ncommit\n")
        results = [run([binary, "update-ref", "--stdin"], repo, env, repeated)
                   for binary, repo in sides]
        assert results[0][0] == 0 and results[0] == results[1]
        assert state(sides[0][1]) == state(sides[1][1])
        check_hook_rejection(sides, env)
        for binary, repo in sides:
            interrupted(binary, repo, env)
        check_preflight(tool, sides[1][1], env)
        interrupted(tool, sides[1][1], env, during_hook=True)
    print(f"update-ref: {args.count} seeded transactions, repeated transactions, "
          "signal cleanup, and reflog preflight passed")


if __name__ == "__main__":
    main()
