#!/usr/bin/env python3
"""Compare seeded read-tree cases against installed Git."""
import argparse
import os
from pathlib import Path
import random
import subprocess
import tempfile

NGIT = Path(__file__).resolve().parents[1] / "bin" / "ngit"


def command(tool, repo, args, *, index=None, data=None):
    env = {**os.environ, "LC_ALL": "C", "GIT_CONFIG_NOSYSTEM": "1",
           "GIT_CONFIG_GLOBAL": os.devnull, "GIT_INDEX_FILE": str(index or repo / ".git/index")}
    return subprocess.run([str(tool), *args], cwd=repo, env=env, input=data,
                          stdin=subprocess.DEVNULL if data is None else None,
                          capture_output=True, check=False)


def git(repo, *args, index=None, data=None):
    proc = command("git", repo, args, index=index, data=data)
    proc.check_returncode()
    return proc.stdout.strip()


def fixtures(repo):
    git(repo, "init", "-q")
    blobs = [git(repo, "hash-object", "-w", "--stdin", data=data)
             for data in (b"one\n", b"two\n", b"target")]
    subtrees = [git(repo, "mktree", data=b"100644 blob " + oid + b"\ty\n") for oid in blobs[:2]]
    trees = [git(repo, "mktree", data=b"")]
    trees += [git(repo, "mktree", data=b"100644 blob " + oid + b"\tx\n") for oid in blobs[:2]]
    trees += [git(repo, "mktree", data=b"040000 tree " + oid + b"\tx\n") for oid in subtrees]
    trees.append(git(repo, "mktree", data=b"120000 blob " + blobs[2] + b"\tx\n"))
    trees.append(git(repo, "mktree", "--missing",
                     data=b"160000 commit " + b"1" * 40 + b"\tx\n"))
    return [oid.decode("ascii") for oid in trees]


def merge_cases(repo, trees, seed, count):
    rng = random.Random(seed)
    left, right = repo / "git.index", repo / "ngit.index"
    for case in range(count):
        count_trees = rng.choice((1, 2, 3, 3))
        opts = rng.choice(("-m", "--reset"))
        args = ["read-tree", opts, "-i"]
        if opts == "-m" and count_trees == 3:
            args.extend(rng.choice(([], ["--aggressive"], ["--trivial"])))
        if rng.randrange(7) == 0:
            args.append("-n")
        ids = rng.choices(range(len(trees)), k=count_trees + 1)
        args.extend(trees[i] for i in ids[1:])
        git(repo, "read-tree", trees[ids[0]], index=left)
        before = left.read_bytes()
        right.write_bytes(before)
        expect = command("git", repo, args, index=left)
        actual = command(NGIT, repo, args, index=right)
        if (actual.returncode, actual.stdout, actual.stderr) != (
                expect.returncode, expect.stdout, expect.stderr):
            raise AssertionError((case, ids, args, expect, actual))
        if expect.returncode or "-n" in args:
            assert left.read_bytes() == right.read_bytes() == before, (case, ids, args)
        else:
            assert git(repo, "ls-files", "-sz", index=left) == git(
                repo, "ls-files", "-sz", index=right), (case, ids, args)


def worktree_cases(repo, trees):
    left, right = repo / "git.index", repo / "ngit.index"
    oid = git(repo, "hash-object", "-w", "--stdin", data=b"incoming\n")
    added = git(repo, "mktree", data=b"100644 blob " + oid + b"\ta\n100644 blob "
                + oid + b"\tz\n").decode("ascii")
    args = ["read-tree", "-m", "-u", trees[0], added]
    obstruction = repo / "z"
    obstruction.write_bytes(b"locally modified\n")
    git(repo, "read-tree", "--empty", index=left)
    right.write_bytes(left.read_bytes())
    before = right.read_bytes()
    expected = command("git", repo, args, index=left)
    actual = command(NGIT, repo, args, index=right)
    assert expected.returncode != 0
    assert (actual.returncode, actual.stderr) == (expected.returncode, expected.stderr)
    assert left.read_bytes() == right.read_bytes() == before
    assert obstruction.read_bytes() == b"locally modified\n"
    assert not (repo / "a").exists()

    for program, index in (("git", left), (NGIT, right)):
        for source, target in ((0, 1), (1, 3), (3, 5)):
            command(program, repo, ["read-tree", "--reset", "-u", trees[source], trees[target]],
                    index=index).check_returncode()
        target = repo / "x"
        assert target.is_symlink() and os.readlink(target) == "target"
        target.unlink()


def dirty_cases(repo, trees, seed, count):
    rng = random.Random(seed)
    indexes = [repo / "git.index", repo / "ngit.index"]
    work = repo / "x"
    states = ("modified", "staged", "removed", "untracked")
    for case in range(count):
        state = states[case % len(states)]
        source = 0 if state == "untracked" else rng.choice((1, 2))
        target = rng.choice((1, 2, 3, 5)) if source == 0 else rng.choice((0, 3 - source, 3, 5))
        flags = [rng.choice(("-m", "--reset")), "-u"]
        if rng.randrange(5) == 0:
            flags.append("-n")
        args = ["read-tree", *flags, trees[source], trees[target]]
        observations = []
        for program, index in zip(("git", NGIT), indexes):
            git(repo, "read-tree", "--reset", "-u", trees[source], index=index)
            if state == "removed":
                work.unlink()
            else:
                work.write_bytes(f"local {case}\n".encode("ascii"))
                if state == "staged":
                    git(repo, "add", "x", index=index)
            before_index = index.read_bytes()
            before_work = snapshot(work)
            result = command(program, repo, args, index=index)
            index_after = git(repo, "ls-files", "-sz", index=index)
            work_after = snapshot(work)
            if result.returncode or "-n" in flags:
                assert index.read_bytes() == before_index, (case, state, args)
                assert work_after == before_work, (case, state, args)
            observations.append((result.returncode, result.stdout, result.stderr, index_after, work_after))
            if work.is_symlink() or work.is_file():
                work.unlink()
            elif work.is_dir():
                for child in work.iterdir():
                    child.unlink()
                work.rmdir()
        assert observations[0] == observations[1], (case, state, args, observations)


def snapshot(path):
    if path.is_symlink():
        return ("symlink", os.readlink(path))
    if path.is_dir():
        return ("directory", [(child.name, snapshot(child)) for child in sorted(path.iterdir())])
    if path.is_file():
        return ("file", path.read_bytes())
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--seed", type=int, default=20261224)
    parser.add_argument("--count", type=int, default=100)
    parser.add_argument("--dirty-count", type=int, default=20)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="ngit-random-read-tree-") as temp:
        repo = Path(temp)
        trees = fixtures(repo)
        merge_cases(repo, trees, args.seed, args.count)
        worktree_cases(repo, trees)
        dirty_cases(repo, trees, args.seed, args.dirty_count)
    print(f"read-tree seed {args.seed}: {args.count} merge cases and {args.dirty_count} dirty-worktree cases passed")


if __name__ == "__main__":
    main()
