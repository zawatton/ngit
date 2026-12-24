"""Compare Git's read-tree with another implementation on random worktrees."""

import argparse
from concurrent.futures import ThreadPoolExecutor
from functools import partial
import os
import pathlib
import random
import shutil
import subprocess


env = dict(
    os.environ,
    GIT_CONFIG_NOSYSTEM="1",
    GIT_AUTHOR_NAME="T",
    GIT_AUTHOR_EMAIL="t@x",
    GIT_COMMITTER_NAME="T",
    GIT_COMMITTER_EMAIL="t@x",
    GIT_AUTHOR_DATE="1700000000 +0000",
    GIT_COMMITTER_DATE="1700000000 +0000",
    LC_ALL="C.UTF-8",
    GIT_CONFIG_COUNT="1",
    GIT_CONFIG_KEY_0="init.defaultBranch",
    GIT_CONFIG_VALUE_0="main",
)


def run(args, cwd):
    return subprocess.run(args, cwd=cwd, env=env, stdin=subprocess.DEVNULL, capture_output=True)


names = ["a", "b", "d", "d/x", "d/y", "e/f/g", "e", "z.txt"]


def put(root, rng, count):
    for _ in range(count):
        path = root / rng.choice(names)
        try:
            action = rng.random()
            if action < 0.25:
                if path.is_dir() and not path.is_symlink():
                    shutil.rmtree(path)
                elif path.exists() or path.is_symlink():
                    path.unlink()
                continue
            parent = path.parent
            if parent != root and parent.exists() and not parent.is_dir():
                parent.unlink()
            path.parent.mkdir(parents=True, exist_ok=True)
            if path.is_dir() and not path.is_symlink():
                shutil.rmtree(path)
            if action < 0.32:
                if path.is_symlink() or path.exists():
                    path.unlink()
                path.symlink_to("a")
            else:
                if path.is_symlink():
                    path.unlink()
                path.write_text(rng.choice(["1\n", "2\n", "3\n", "x\ny\nz\n"]))
                path.chmod(rng.choice([0o644, 0o644, 0o755]))
        except OSError:
            pass


def snapshot(directory):
    result = []
    for args in (("ls-files", "-s"), ("for-each-ref",), ("rev-parse", "HEAD"), ("write-tree",)):
        completed = run(["git", *args], directory)
        result.append((completed.returncode, completed.stdout, completed.stderr))
    for path in sorted(directory.rglob("*")):
        relative = str(path.relative_to(directory))
        if relative.startswith(".git"):
            if relative.endswith(".lock"):
                result.append(relative)
            continue
        if path.is_symlink():
            value = os.readlink(path)
        elif path.is_dir():
            value = "dir"
        else:
            value = (path.read_bytes(), path.stat().st_mode & 0o111)
        result.append((relative, value))
    return result


def one(tool, base, seed):
    rng = random.Random(seed)
    case_dir = base / str(seed)
    (case_dir / "r").mkdir(parents=True)
    root = case_dir / "r"
    run(["git", "init", "-q"], root)
    for index in range(4):
        if index > 1:
            run(["git", "checkout", "-q", "-f", "c0"], root)
        put(root, rng, 5)
        run(["git", "add", "-A"], root)
        run(["git", "commit", "-q", "--allow-empty", "-m", str(index)], root)
        run(["git", "tag", "c%d" % index], root)
    run(["git", "checkout", "-q", "-f", "c%d" % rng.randrange(4)], root)
    run(["git", "clean", "-fdq"], root)
    put(root, rng, rng.randrange(4))
    if rng.random() < 0.4:
        run(["git", "add", "-A"], root)
    if rng.random() < 0.4:
        put(root, rng, 1)
    targets = [rng.choice(["c0", "c1", "c2", "c3", "HEAD"]) for _ in range(3)]
    target_count = rng.randrange(1, 4)
    options = [
        ["-m"], ["-m", "-u"], ["--reset", "-u"], ["-m", "-u", "--aggressive"],
        ["-m", "-n"], ["-m", "-u", "-v"], ["-i", "-m"], ["--reset"],
    ]
    args = ["read-tree", *rng.choice(options), *targets[:target_count]]
    if rng.random() < 0.12:
        args = ["read-tree", "--prefix=" + rng.choice(["p/", "d/", "e/f/"]), *rng.choice([[], ["-u"]]), targets[0]]
    results = []
    for command in ("git", tool):
        worktree = case_dir / "run"
        if worktree.exists():
            shutil.rmtree(worktree)
        shutil.copytree(root, worktree, symlinks=True)
        run(["git", "update-index", "-q", "--refresh"], worktree)
        index_path = worktree / ".git" / "index"
        before_index = index_path.read_bytes()
        completed = run([command, *args], worktree)
        unchanged_index = index_path.exists() and index_path.read_bytes() == before_index
        state = snapshot(worktree)
        if completed.returncode or "-n" in args:
            state.append(("unchanged index", unchanged_index))
        results.append((completed.returncode, completed.stdout, completed.stderr, state))
    matches = results[0] == results[1]
    if matches:
        shutil.rmtree(case_dir)
    return seed, matches, args, results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("tool", help="Executable to compare with Git")
    parser.add_argument("count", type=int)
    parser.add_argument("scratch", type=pathlib.Path)
    parser.add_argument("first_seed", type=int, nargs="?", default=70000)
    args = parser.parse_args()
    if args.count < 1:
        parser.error("count must be positive")
    if not args.scratch.is_dir() or args.scratch.is_symlink() or any(args.scratch.iterdir()):
        parser.error("scratch must be an empty directory")
    tool = shutil.which(args.tool)
    if tool is None:
        parser.error(f"executable not found: {args.tool}")
    run_case = partial(one, str(pathlib.Path(tool).resolve()), args.scratch)
    seeds = range(args.first_seed, args.first_seed + args.count)
    show = int(os.environ.get("SHOW", "6"))
    differences = 0
    successful_git = 0
    state_differences = 0
    with ThreadPoolExecutor(6) as executor:
        for seed, matches, command, results in executor.map(run_case, seeds):
            successful_git += results[0][0] == 0
            if matches:
                continue
            differences += 1
            state_differences += results[0][3] != results[1][3]
            if differences <= show:
                state = "same state" if results[0][3] == results[1][3] else "STATE"
                print("DIFF", seed, command, "rc", results[0][0], results[1][0],
                      state, results[0][2][-160:], "|", results[1][2][-160:])
    print(args.count, "cases", successful_git, "succeed in git;",
          differences, "differ,", state_differences, "in resulting state")
    if not differences:
        args.scratch.rmdir()
    return int(differences > 0)


if __name__ == "__main__":
    raise SystemExit(main())
