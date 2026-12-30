#!/usr/bin/env python3
"""Run hand-picked merge CLI cases against Git and compare checkout state."""
import argparse
from dataclasses import dataclass
from itertools import product
import os
from pathlib import Path
import shlex
import shutil
import stat
import subprocess
import tempfile

ENV = dict(os.environ, LC_ALL="C", GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1",
           GIT_CONFIG_COUNT="0", GIT_PAGER="cat", GIT_EDITOR="true", GIT_MERGE_AUTOEDIT="no",
           GIT_AUTHOR_NAME="Merge Test", GIT_AUTHOR_EMAIL="merge@example.test",
           GIT_COMMITTER_NAME="Merge Test", GIT_COMMITTER_EMAIL="merge@example.test",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")


@dataclass(frozen=True)
class Case:
    name: str
    fixture: str
    args: tuple
    setup: tuple = ()
    subdirectory: str = ""
    stdin: bytes = b""


def run(argv, repo, stdin=b""):
    result = subprocess.run(argv, cwd=repo, env=ENV, input=stdin, capture_output=True, timeout=60)
    return result.returncode, result.stdout, result.stderr


def git(repo, *args, allow=(0,)):
    status, stdout, stderr = run(["git", "-c", "maintenance.auto=false", *args], repo)
    if status not in allow:
        raise RuntimeError(f"fixture command {args} exited {status}: {stderr[:250]!r}")
    return stdout


def write(repo, path, contents):
    path = repo / path
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(contents)


def fixture(root, name):
    repo = root / name
    repo.mkdir()
    if name == "bare":
        git(repo, "init", "-q", "--bare", "-b", "main")
        return repo
    object_format = "sha256" if name == "sha256" else "sha1"
    git(repo, "init", "-q", "-b", "main", f"--object-format={object_format}")
    if name == "empty":
        return repo

    paths = ("a file", "sub/café", "sub/tab\tname", "-option")
    for path in paths:
        write(repo, path, b"base\n")
    git(repo, "add", "--all")
    git(repo, "commit", "-qm", "ancestor")
    git(repo, "branch", "base")
    for branch, paths_to_change in (
        ("side", paths), ("clean", ("extra",)), ("main", paths)
    ):
        git(repo, "switch", "-q", "-C", branch, "base")
        for path in paths_to_change:
            write(repo, path, branch.encode() + b"\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", branch)

    if name.startswith("merge-file"):
        write(repo, "current file", b"begin\nours\nend\n")
        write(repo, "base file", b"begin\nbase\nend\n")
        write(repo, "other file", b"begin\ntheirs\nend\n")
        write(repo, "sub/base", b"before\none\nmiddle\ntwo\nafter\n")
        write(repo, "sub/current", b"before\nupdated one\nmiddle\ntwo\nafter\n")
        write(repo, "sub/other", b"before\none\nmiddle\nupdated two\nafter\n")
        write(repo, "binary", b"base\0data")
        write(repo, "empty", b"")
        if name == "merge-file-driver":
            write(repo, ".gitattributes", b"* merge=custom\n")
            git(repo, "config", "merge.default", "custom")
            git(repo, "config", "merge.custom.driver", "exit 79")
            git(repo, "config", "merge.custom.name", "Hand driver")
    if name in ("conflict", "resolved"):
        git(repo, "config", "rerere.enabled", "true")
        git(repo, "merge", "--no-edit", "side", allow=(1,))
    if name == "resolved":
        for path in paths:
            write(repo, path, b"resolved\n")
        git(repo, "rerere")
    return repo


def snapshot(repo):
    """Use logical index entries and flags, ignoring the index stat cache."""
    result = {
        "<index-stages>": git(repo, "ls-files", "--stage", "-z"),
        "<index-flags>": git(repo, "ls-files", "-v", "-z"),
    }
    for path in sorted(repo.rglob("*")):
        relative = path.relative_to(repo).as_posix()
        if relative in (".git/index", "index"):
            continue
        mode = stat.S_IMODE(path.lstat().st_mode)
        if path.is_symlink():
            result[relative] = ("link", os.readlink(path))
        elif path.is_dir():
            result[relative] = ("dir", mode)
        elif path.is_file():
            result[relative] = ("file", mode, path.read_bytes())
    return result


# Controls from the rerere synopsis and option list, crossed with its documented
# enabled settings. Explicit conflict fixtures cover pathspecs and file changes.
RERERE_CONTROLS = (
    (), ("-h",), ("--help-all",), ("--",), ("--", "status"), ("--unknown",),
    ("--rerere",), ("--no-r",), ("--rerere-autoupdate=1",), ("status", "x"),
    ("remaining", "x"), ("clear", "x"), ("gc", "x"), ("diff", "x"), ("forget",),
    ("forget", "--"), ("forget", "x"), ("forget", "["), ("forget", "x", "y"),
    ("unknown",), ("status", "--unknown"), ("status", "--rerere-autoupdate"),
    ("status", "--", "--rerere-autoupdate"), ("--rerere-autoupdate", "status"),
)
RERERE_STATES = (
    ("conflict", (), ""), ("conflict", ("diff",), ""), ("conflict", ("status",), ""),
    ("conflict", ("remaining",), ""), ("conflict", ("clear",), ""),
    ("conflict", ("gc",), ""), ("conflict", ("forget", "a file", "sub"), ""),
    ("conflict", ("forget", "--", "-option"), ""),
    ("conflict", ("forget", "café"), "sub"), ("conflict", ("status",), "sub"),
    ("resolved", ("forget", ":(glob)sub/*"), ""), ("resolved", ("clear",), ""),
    ("resolved", ("--no-rerere-autoupdate",), ""), ("resolved", ("diff",), ""),
    ("sha256", ("remaining",), ""), ("bare", ("status",), ""),
)


MERGE_FILE_OPTIONS = (
    (), ("-p",), ("--stdout",), ("--no-stdout",), ("--std",), ("--no-st",),
    ("--diff3",), ("--no-diff3",), ("--zdiff3",), ("--no-zdiff3",),
    ("--ours",), ("--no-ours",), ("--theirs",), ("--no-theirs",), ("--union",),
    ("--no-union",), ("--union", "--ours"), ("--ours", "--theirs"),
    ("--diff3", "--zdiff3"), ("--zdiff3", "--no-zdiff3"),
    ("--diff-algorithm=myers",), ("--diff-algorithm", "minimal"),
    ("--diff-algorithm", "patience"), ("--diff-algorithm", "histogram"),
    ("--diff-algorithm", "unknown"), ("--no-diff-algorithm",), ("--diff",),
    ("--marker-size=10",), ("--marker-size", "1"), ("--marker-size=0",),
    ("--marker-size=-2",), ("--marker-size=foo",), ("--no-marker-size",),
    ("--marker-size",), ("-q",), ("--quiet",), ("--no-quiet",),
    ("-L", "left name"), ("-Lleft", "-Lbase", "-Lright"),
    ("-L", "", "-L", "ancêtre", "-L", "two\twords"),
    ("-Lone", "-Ltwo", "-Lthree", "-Lfour"), ("-L", "--"),
    ("--no-object-id",), ("--object-id",), ("--obj",),
    ("--bogus",), ("-z",), ("-h",), ("--help-all",), ("--",),
)
MERGE_FILE_PATHS = (
    (), ("current file",), ("current file", "base file"),
    ("current file", "base file", "other file", "extra"),
    ("missing/current", "base file", "other file"), ("current file", "missing", "other file"),
    ("current file", "base file", "missing"), ("current file", "base file", "binary"),
    ("binary", "base file", "other file"), ("current file", "binary", "other file"),
    ("empty", "base file", "other file"), ("current file", "empty", "other file"),
    ("current file", "base file", "empty"), ("current file", "sub", "other file"),
    ("current file", "base file", "current file"), ("-", "base file", "other file"),
)


def cases():
    for index, (setting, args) in enumerate(product((None, "true", "false"), RERERE_CONTROLS), 1):
        setup = (("config", "rerere.enabled", setting),) if setting is not None else ()
        yield Case(f"rerere-control-{index:02d}", "empty", ("rerere", *args), setup)
    for index, (state, args, subdirectory) in enumerate(RERERE_STATES, 1):
        yield Case(f"rerere-state-{index:02d}", state, ("rerere", *args),
                   subdirectory=subdirectory)


    files = ("current file", "base file", "other file")
    for index, args in enumerate(MERGE_FILE_OPTIONS, 1):
        yield Case(f"merge-file-option-{index:02d}", "merge-file-driver", ("merge-file", *args, *files))
    for index, paths in enumerate(MERGE_FILE_PATHS, 1):
        yield Case(f"merge-file-path-{index:02d}", "merge-file", ("merge-file", *paths))
    yield Case("merge-file-subdirectory", "merge-file", ("merge-file", "current", "base", "other"),
               subdirectory="sub")
    yield Case("merge-file-object-stdout", "merge-file", ("merge-file", "--object-id", "-p",
               "@blob:current file", "@blob:base file", "@blob:other file"))
    yield Case("merge-file-object-result", "merge-file", ("merge-file", "--object-id", "--ours",
               "@blob:current file", "@blob:base file", "@blob:other file"))


def compare(case, template, base, ngit):
    sides = []
    for name, executable in (("git", "git"), ("ngit", ngit)):
        repo = base / name
        shutil.copytree(template, repo, symlinks=True)
        for setup in case.setup:
            git(repo, *setup)
        args = [git(repo, "hash-object", "-w", word[6:]).strip().decode("ascii")
                if word.startswith("@blob:") else word for word in case.args]
        result = run([executable, *args], repo / case.subdirectory, case.stdin)
        sides.append((result, snapshot(repo)))

    (expected, before), (actual, after) = sides
    differences = []
    for kind, git_value, ngit_value in zip(("status", "stdout", "stderr"), expected, actual):
        if git_value != ngit_value:
            differences.append(f"{kind}: {str(git_value)[:180]} / {str(ngit_value)[:180]}")
    for path in sorted(set(before) | set(after)):
        if before.get(path) != after.get(path):
            differences.append(f"file: {path!r}")
    return differences


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ngit", type=lambda value: str(Path(value).resolve()))
    parser.add_argument("--select", default="", help="only case names containing this text")
    parser.add_argument("--list", action="store_true", help="print the case table without running it")
    options = parser.parse_args()
    selected = [case for case in cases() if options.select in case.name]
    if options.list:
        print("case\tfixture\tsetup\tsubdirectory\tcommand")
        for case in selected:
            print(case.name, case.fixture, "; ".join(map(shlex.join, case.setup)),
                  case.subdirectory, shlex.join(case.args), sep="\t")
        return 0
    if not selected:
        parser.error("selection matches no cases")

    with tempfile.TemporaryDirectory(prefix="ngit-merge-hand-") as directory:
        root = Path(directory)
        start = Path.cwd()
        os.chdir(root)
        try:
            (root / "home").mkdir()
            ENV["HOME"] = str(root / "home")
            templates = {name: fixture(root, name) for name in sorted({x.fixture for x in selected})}
            failed = 0
            for case in selected:
                differences = compare(case, templates[case.fixture], root / case.name, options.ngit)
                if differences:
                    failed += 1
                    print(f"{case.name} {shlex.join(case.args)}: {'; '.join(differences[:5])}")
            print(f"merge-hand: {len(selected)} cases, {failed} differences")
            return int(failed != 0)
        finally:
            os.chdir(start)


if __name__ == "__main__":
    raise SystemExit(main())
