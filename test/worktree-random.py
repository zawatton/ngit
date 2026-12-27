"""Compare work-tree commands with Git on seeded, disposable repositories.

Positional arguments (TOOL COUNT SCRATCH [FIRST]) run the plumbing cases;
--seeds and --seconds run random options of the porcelain commands.
"""

import argparse
import concurrent.futures
import os
from pathlib import Path
import random
import re
import shutil
import subprocess
import sys
import tempfile
import time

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


# Random option mode: `--seeds 1,2 --seconds 60'.  Each case is a repository
# built from a seed and a case number, then one to three of checkout, switch,
# restore, reset, add, commit and rm with their options, run by git and ngit
# in equal copies.

FILES = ("a", "b", "c d", "d/x", "d/y", "e/f/g", "x.ig")


def build_case(repo, rng, env):
    def g(*args, ok=True):
        result = subprocess.run(("git", *args), cwd=repo, env=env,
                                stdin=subprocess.DEVNULL, capture_output=True)
        if ok and result.returncode:
            raise RuntimeError(f"git {args}: {result.stderr!r}")

    def change(count, names=FILES):
        for _ in range(count):
            path = repo / rng.choice(names)
            for parent in reversed(path.relative_to(repo).parents[:-1]):
                directory = repo / parent
                if directory.is_symlink() or directory.is_file():
                    directory.unlink()
            path.parent.mkdir(parents=True, exist_ok=True)
            action = rng.random()
            if path.is_dir() and not path.is_symlink():
                shutil.rmtree(path)
            path.unlink(missing_ok=True)
            if action < 0.2:
                continue
            if action > 0.96:
                path.mkdir()
                (path / "z").write_text("z\n")
                continue
            if action > 0.91:
                path.symlink_to("a")
            else:
                path.write_text(rng.choice(("1\n", "2\n", "3\n", "x\ny\nz\n")))
                path.chmod(0o755 if action > 0.82 else 0o644)

    repo.mkdir()
    g("init", "-q", "-b", "main", *(("--object-format=sha256",) if rng.random() < 0.35 else ()))
    (repo / ".gitignore").write_text("*.ig\n")
    change(7, FILES[:-1])
    os.path.lexists(repo / "a") or (repo / "a").write_text("1\n")
    g("add", "-A")
    g("commit", "-qm", "base")
    g("branch", "base")
    g("checkout", "-qb", "side")
    change(3)
    g("add", "-A", "-f")
    g("commit", "-qm", "side", "--allow-empty")
    g("checkout", "-q", "-f", "main")
    g("clean", "-qfdx")
    change(3)
    g("add", "-A")
    g("commit", "-qm", "main", "--allow-empty", "--author=Q <q@q>",
      "--date=1600000000 +0100")
    if rng.random() < 0.5:
        g("config", "branch.main.remote", ".")
        g("config", "branch.main.merge", "refs/heads/base")
    if rng.random() < 0.15:
        g("config", "commit.status", "false")
    state = rng.random()
    if state < 0.2:
        g("merge", "-q", "--no-edit", "side", ok=False)
    elif state < 0.27:
        g("cherry-pick", "side", ok=False)
    elif state < 0.37:
        g("checkout", "-q", "--detach")
    elif state < 0.4:
        g("worktree", "add", "-q", "../linked", "side")
    change(rng.randrange(4))
    if rng.random() < 0.45:
        g("add", "-A", ok=False)
        change(rng.randrange(3))
    if rng.random() < 0.15:
        change(1)
        g("add", "-N", "-A", ok=False)
    if rng.random() < 0.1:
        change(2)


def option_command(rng):
    """Return (ARGV, LIST) where LIST is the content of ../list or None."""
    def some(pool, most=2):
        return [rng.choice(pool) for _ in range(rng.randrange(most + 1))]

    paths = lambda: [rng.choice(("a", "b", "d", "d/x", "e", "c d", "x.ig", ".",
                                 "nothing", "*.ig", "a"))
                     for _ in range(rng.choice((1, 1, 2)))]
    rev = lambda: rng.choice(("HEAD", "HEAD~1", "side", "main", "base"))
    content = None

    def operands(before=()):
        nonlocal content
        roll = rng.random()
        if roll < 0.2:
            nul = rng.random() < 0.3
            end = "\0" if nul else rng.choice(("\n", "\n", "\r\n"))
            names = paths() if rng.random() < 0.9 else []
            content = "".join(name + end for name in names)
            return ["--pathspec-from-file=../list"] + (
                ["--pathspec-file-nul"] if nul else [])
        if roll < 0.65:
            return (["--"] if rng.random() < 0.3 else []) + paths()
        return []

    kind = rng.choice(("checkout", "switch", "restore", "reset", "add", "commit", "rm"))
    if kind == "checkout":
        args = some(("-q", "--no-quiet", "-f", "--no-force", "-m", "--ours", "--theirs",
                     "--overlay", "--no-overlay", "--progress", "--no-progress",
                     "--overwrite-ignore", "--no-overwrite-ignore",
                     "--ignore-other-worktrees", "--ignore-skip-worktree-bits",
                     "--detach"))
        if rng.random() < 0.08:
            args += [rng.choice(("-b", "-B")), rng.choice(("new", "side"))]
        if rng.random() < 0.5:
            args.append(rev())
        args += operands()
    elif kind == "switch":
        args = some(("-q", "--no-quiet", "-f", "-m", "--progress", "--overwrite-ignore",
                     "--no-overwrite-ignore", "--ignore-other-worktrees",
                     "--no-ignore-other-worktrees", "--discard-changes",
                     "--no-discard-changes", "--detach", "--no-create",
                     "--no-force-create"))
        if rng.random() < 0.15:
            args += [rng.choice(("-c", "-C")), rng.choice(("new", "side"))]
        args.append(rng.choice((rev(), "side", "main")))
    elif kind == "restore":
        args = some(("-q", "--no-quiet", "-S", "-W", "--staged", "--worktree",
                     "--no-staged", "--no-worktree", "--overlay", "--no-overlay",
                     "--ignore-unmerged", "--no-ignore-unmerged", "--ours", "--theirs",
                     "-m", "--progress", "--ignore-skip-worktree-bits", "--no-source"), 3)
        if rng.random() < 0.3:
            args.append("--source=" + rev())
        args += operands() or (paths() if rng.random() < 0.8 else [])
    elif kind == "reset":
        args = some(("-q", "--no-quiet", "--refresh", "--no-refresh", "-N",
                     "--intent-to-add", "--no-intent-to-add", "--soft", "--mixed",
                     "--hard", "--merge", "--keep"))
        if rng.random() < 0.6:
            args.append(rev())
        args += operands()
    elif kind == "add":
        args = some(("-A", "-u", "-N", "-n", "-v", "-f", "--refresh", "--no-refresh",
                     "--ignore-missing", "--ignore-removal", "--no-ignore-removal",
                     "--all", "--no-all", "--renormalize", "--ignore-errors",
                     "--no-dry-run", "--no-verbose", "--no-interactive", "--no-patch"), 3)
        args += operands()
    elif kind == "rm":
        args = some(("-r", "-f", "-n", "-q", "--cached", "--ignore-unmatch", "--no-force",
                     "--no-dry-run", "--no-quiet", "--no-cached", "--no-ignore-unmatch"), 3)
        args += operands() or (paths() if rng.random() < 0.9 else [])
    else:
        args = some(("--reset-author", "--short", "--porcelain", "--long", "--no-short",
                     "--no-porcelain", "--dry-run", "--branch", "--no-branch", "--status",
                     "--no-status", "--ahead-behind", "--no-ahead-behind", "--amend",
                     "-a", "--allow-empty", "-q", "--no-edit"), 3)
        if rng.random() < 0.6:
            args += ["-m", "msg"]
        if rng.random() < 0.08:
            args += ["-C", "HEAD"]
        if rng.random() < 0.25:
            args += operands()
    return [kind, *args], content


def option_case(tool, top, seed, number, keep=None):
    """Run case NUMBER of SEED; return a line describing a difference, or None."""
    import gitpair

    rng = random.Random(f"{seed}:{number}")
    env = dict(gitpair.ENV, HOME=str(top))
    base = Path(tempfile.mkdtemp(dir=top))
    build_case(base / "b", rng, env)
    steps = [option_command(rng) for _ in range(rng.choice((1, 1, 2, 3)))]
    results = []
    for name, program in (("g", "git"), ("n", tool)):
        work = base / "w"
        shutil.copytree(base / "b", work, symlinks=True)
        if (base / "linked").exists() and name == "n":
            pass
        run(("git", "update-index", "-q", "--refresh"), work)
        seen = []
        for argv, content in steps:
            if content is not None:
                (base / "list").write_bytes(content.encode())
            result = subprocess.run((program, *argv), cwd=work, env=env,
                                    stdin=subprocess.DEVNULL, capture_output=True,
                                    timeout=60)
            state = gitpair.snapshot(str(work))
            state["flags"] = re.findall(rb"flags: \w+", run(
                ("git", "ls-files", "--debug"), work).stdout)
            state["stdout"] = gitpair.normalize(result.stdout, str(work))
            state["stderr"] = gitpair.normalize(result.stderr, str(work))
            state["status-code"] = result.returncode
            seen.append(state)
        if keep:
            shutil.copytree(work, os.path.join(keep, name), symlinks=True)
        shutil.rmtree(work, True)
        results.append(seen)
    shutil.rmtree(base, True)
    for index, (want, got) in enumerate(zip(*results)):
        keys = [k for k in sorted(set(want) | set(got)) if want.get(k) != got.get(k)]
        if keys:
            shown = "; ".join(" ".join(argv) + (f" <{content!r}" if content is not None
                                                else "")
                              for argv, content in steps[:index + 1])
            key = next((k for k in ("stderr", "stdout", "status-code") if k in keys), keys[0])
            return (f"seed {seed} case {number}: {shown} | {','.join(keys)} | "
                    f"{str(want.get(key))[:150]} / {str(got.get(key))[:150]}")
    return None


def option_main():
    parser = argparse.ArgumentParser(description="Random options of work-tree commands.")
    parser.add_argument("ngit", nargs="?",
                        default=os.path.join(os.path.dirname(os.path.dirname(
                            os.path.abspath(__file__))), "bin", "ngit"))
    cpus = len(os.sched_getaffinity(0))
    parser.add_argument("--seeds", default=",".join(map(str, range(1, cpus + 1))))
    parser.add_argument("--seconds", type=float, default=60)
    parser.add_argument("--keep", nargs=2, metavar=("CASE", "FOLDER"))
    args = parser.parse_args()
    tool = os.path.abspath(args.ngit)
    seeds = [int(s) for s in args.seeds.split(",")]
    with tempfile.TemporaryDirectory(prefix="worktree-random-") as top:
        if args.keep:
            line = option_case(tool, top, seeds[0], int(args.keep[0]),
                               os.path.abspath(args.keep[1]))
            print(line or "no difference")
            return bool(line)
        start = time.time()
        workers = min(cpus, len(seeds))

        def lane(index):
            mine = seeds[index::workers]
            runs = bad = 0
            for k, seed in enumerate(mine):
                stop = start + args.seconds * (k + 1) / len(mine)
                number = 0
                while time.time() < stop:
                    number += 1
                    runs += 1
                    line = option_case(tool, top, seed, number)
                    if line:
                        bad += 1
                        print(line, flush=True)
            return runs, bad

        with concurrent.futures.ThreadPoolExecutor(workers) as pool:
            totals = list(pool.map(lane, range(workers)))
    runs, bad = map(sum, zip(*totals))
    print(f"worktree-random: {runs} runs, {bad} differ")
    return bool(bad)


if __name__ == "__main__":
    option_mode = any(a.startswith(("--seeds", "--seconds", "--keep")) for a in sys.argv[1:])
    sys.exit(option_main() if option_mode else main())
