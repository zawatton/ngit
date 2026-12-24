"""Compare work-tree commands with Git on seeded, disposable repositories."""

import concurrent.futures
import os
from pathlib import Path
import random
import shutil
import subprocess
import sys

ENV = dict(
    os.environ,
    GIT_CONFIG_NOSYSTEM="1",
    GIT_CONFIG_GLOBAL=os.devnull,
    GIT_AUTHOR_NAME="T",
    GIT_AUTHOR_EMAIL="t@x",
    GIT_COMMITTER_NAME="T",
    GIT_COMMITTER_EMAIL="t@x",
    GIT_AUTHOR_DATE="1700000000 +0000",
    GIT_COMMITTER_DATE="1700000000 +0000",
    GIT_CONFIG_COUNT="1",
    GIT_CONFIG_KEY_0="init.defaultBranch",
    GIT_CONFIG_VALUE_0="main",
    GIT_EDITOR="true",
    GIT_SEQUENCE_EDITOR="true",
    LC_ALL="C.UTF-8",
)

TAGS = ("c0", "c1", "c2", "c3")
NAMES = ("a", "b", "d", "d/x", "d/y", "e/f/g", "e", "z.txt")
NESTED_NAMES = NAMES + ("d/x/leaf", "d/x/other", "e/f", "e/f/h", "e/f/h/leaf")
IGNORED_NAMES = ("scratch.ignored", "d/cache", "e/f/cache")


def run(args, directory):
    return subprocess.run(
        args, cwd=directory, env=ENV, stdin=subprocess.DEVNULL, capture_output=True,
    )


def setup(directory, *args):
    result = run(("git", *args), directory)
    if result.returncode:
        raise RuntimeError(f"{directory}: git {args}: {result.stderr!r}")
    return result.stdout


def put(directory, rng, count, names, nested):
    for _ in range(count):
        path = directory / rng.choice(names)
        action = rng.random()
        try:
            if action < 0.25:
                if path.is_dir() and not path.is_symlink():
                    shutil.rmtree(path)
                elif path.exists() or path.is_symlink():
                    path.unlink()
                continue
            parents = list(path.parents)
            if nested:
                parents = list(reversed(parents[:parents.index(directory)]))
            else:
                parents = [path.parent] if path.parent != directory else []
            for parent in parents:
                if (nested and parent.is_symlink()) or (parent.exists() and not parent.is_dir()):
                    parent.unlink()
            path.parent.mkdir(parents=True, exist_ok=True)
            if path.is_dir() and not path.is_symlink():
                shutil.rmtree(path)
            if path.is_symlink():
                path.unlink()
            if action < 0.32:
                if path.exists():
                    path.unlink()
                path.symlink_to("a")
            else:
                path.write_text(rng.choice(("1\n", "2\n", "3\n", "x\ny\nz\n")))
                path.chmod(rng.choice((0o644, 0o644, 0o755)))
        except OSError:
            continue


def snapshot(directory):
    results = []
    for args in (("ls-files", "-s"), ("for-each-ref",), ("rev-parse", "HEAD"), ("write-tree",)):
        result = run(("git", *args), directory)
        results.append((result.returncode, result.stdout, result.stderr))
    for path in sorted(directory.rglob("*")):
        relative = path.relative_to(directory)
        if relative.parts[0] == ".git":
            if path.suffix == ".lock":
                results.append(str(relative))
            continue
        if path.is_symlink():
            data = os.readlink(path)
        elif path.is_dir():
            data = "dir"
        else:
            data = (path.read_bytes(), path.stat().st_mode & 0o111)
        results.append((str(relative), data))
    return results


def commands(target):
    return [
        ["checkout", "-q", target],
        ["switch", "-q", "--detach", target],
        ["reset", "--keep", target],
        ["reset", "--merge", target],
        ["merge", "-q", "--no-edit", target],
        ["checkout", "-q", "-m", target],
        ["stash"],
        ["stash", "-u"],
        ["reset", "--hard", target],
        ["cherry-pick", target],
        ["checkout", target, "--", "."],
        ["restore", "."],
        ["clean", "-fd"],
        ["rm", "-r", "-q", "d"],
        ["mv", "a", "e"],
        ["stash", "push", "--", "d"],
    ]


def prepare_stash(repo, target, current, rng):
    setup(repo, "reset", "--hard", target)
    setup(repo, "reset", "--soft", "c0")
    if target == "c0" or rng.random() < 0.5:
        (repo / "stash-extra").write_text("untracked stash content\n")
    saved = run(("git", "stash", "push", "-u"), repo)
    if saved.returncode and b"is beyond a symbolic link" in saved.stderr:
        setup(repo, "stash", "push", "--staged")
    elif saved.returncode:
        raise RuntimeError(f"{repo}: git stash push: {saved.stderr!r}")
    setup(repo, "checkout", "-q", "-f", current)


def make_case(directory, seed):
    repo = directory / "r"
    repo.mkdir(parents=True)
    rng = random.Random(seed)
    legacy = 70000 <= seed < 70250
    setup(repo, "init", "-q")
    if not legacy:
        (repo / ".gitignore").write_text("*.ignored\nd/cache\ne/f/cache\n")
    names = NAMES if legacy else NESTED_NAMES
    for i, tag in enumerate(TAGS):
        if i > 1:
            setup(repo, "checkout", "-q", "-f", "c0")
        put(repo, rng, 5, names, not legacy)
        setup(repo, "add", "-A")
        setup(repo, "commit", "-q", "--allow-empty", "-m", str(i))
        setup(repo, "tag", tag)
    current = rng.choice(TAGS)
    setup(repo, "checkout", "-q", "-f", current)
    setup(repo, "clean", "-fdq")

    if not legacy:
        target = rng.choice(TAGS)
        extended = [
            ["stash", "apply"],
            ["stash", "pop", "--index"],
            ["rebase", target],
            ["revert", "--no-edit", target],
            ["apply", "--index", "../changes.patch"],
            ["pull", "--no-rebase", "-q", "../remote", "comparison"],
            ["stash", "-a"],
            ["restore", "--source", target, "--worktree", "."],
            ["clean", "-fdX"],
        ]
        args = rng.choice(commands(target) + extended)
        if args in extended[:2]:
            prepare_stash(repo, target, current, rng)
        if args[0] == "apply":
            patch = setup(repo, "diff", "--binary", "c0", target)
            (directory / "changes.patch").write_bytes(patch)
        if args[0] == "pull":
            setup(directory, "clone", "-q", "--bare", "r", "remote")
            setup(directory / "remote", "branch", "comparison", target)
        names += IGNORED_NAMES

    put(repo, rng, rng.randrange(4), names, not legacy)
    if rng.random() < 0.4:
        setup(repo, "add", "-A")
    if rng.random() < 0.4:
        put(repo, rng, 1, names, not legacy)
    if legacy:
        # Keep the original sequence of random draws for the baseline cases.
        for _ in range(3):
            rng.choice((*TAGS, "HEAD"))
        rng.randrange(1, 4)
        args = rng.choice(commands(rng.choice(TAGS)))
    return args


def compare(scratch, tool, seed):
    directory = scratch / str(seed)
    args = make_case(directory, seed)
    results = []
    for name, executable in (("git", "git"), ("ngit", tool)):
        work = directory / "run"
        shutil.copytree(directory / "r", work, symlinks=True)
        run(("git", "update-index", "-q", "--refresh"), work)
        result = run((executable, *args), work)
        if name == "git" and result.returncode < 0:
            shutil.rmtree(directory)
            return seed, args, None, None
        results.append((result.returncode, result.stdout, result.stderr, snapshot(work)))
        work.rename(directory / name)
    reference, actual = results
    if reference == actual:
        shutil.rmtree(directory)
    return seed, args, reference, actual


def main():
    if len(sys.argv) not in (4, 5):
        sys.exit("usage: worktree-random.py TOOL COUNT EMPTY_SCRATCH_DIR [FIRST_SEED]")
    tool, count, scratch = sys.argv[1:4]
    if "/" in tool:
        tool = str(Path(tool).resolve(strict=True))
    count = int(count)
    first = int(sys.argv[4]) if len(sys.argv) == 5 else 70000
    if count < 1:
        sys.exit("COUNT must be positive")
    scratch = Path(scratch).resolve()
    scratch.mkdir(parents=True, exist_ok=True)
    if any(scratch.iterdir()):
        sys.exit(f"scratch directory is not empty: {scratch}")

    show = int(os.environ.get("SHOW", "6"))
    differences = state_differences = status_differences = successes = 0
    skipped = 0
    workers = min(6, len(os.sched_getaffinity(0))) if hasattr(os, "sched_getaffinity") else 1
    with concurrent.futures.ThreadPoolExecutor(workers) as pool:
        seeds = range(first, first + count)
        for seed, args, reference, actual in pool.map(lambda s: compare(scratch, tool, s), seeds):
            if reference is None:
                skipped += 1
                continue
            successes += reference[0] == 0
            if reference == actual:
                continue
            differences += 1
            different_state = reference[3] != actual[3]
            state_differences += different_state
            status_differences += reference[0] != actual[0]
            if differences <= show:
                print(f"DIFF {seed} {args} rc {reference[0]} {actual[0]} "
                      f"{'STATE' if different_state else 'same state'}", flush=True)
                for channel, expected, got in zip(("stdout", "stderr"), reference[1:3], actual[1:3]):
                    if expected != got:
                        print(f"  {channel} git {expected!r}\n  {channel} ngit {got!r}", flush=True)
    skipped_text = f", {skipped} skipped (Git died by signal)" if skipped else ""
    print(f"{count} cases, {successes} succeed in git, {differences} differ, "
          f"{state_differences} in resulting state, {status_differences} in exit status"
          f"{skipped_text}")
    if not differences:
        scratch.rmdir()
    return differences > 0


if __name__ == "__main__":
    sys.exit(main())
