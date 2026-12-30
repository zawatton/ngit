#!/usr/bin/env python3
"""Compare fetch-pack and send-pack against the Git executables' manual options."""
import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys


# Each row is (case name, command arguments[, bytes on stdin]).
# @ is the local repository, % is a file:// URL, and + is the alternate target.
FETCH = [
    ("help", ["-h"]),
    ("missing-remote", []),
    ("missing-directory", ["../missing.git", "HEAD"]),
    ("empty-remote", ["", "HEAD"]),
    ("recognized-remote", ["@", "HEAD"]),
    ("no-refs", ["@"]),
    ("all", ["--all", "@"]),
    ("two-refs", ["@", "refs/heads/main", "refs/heads/topic"]),
    ("duplicate-ref", ["@", "HEAD", "HEAD"]),
    ("missing-ref", ["@", "refs/heads/no-such"]),
    ("existing-and-missing", ["@", "refs/heads/main", "refs/heads/no-such"]),
    ("empty-ref", ["@", ""]),
    ("short-ref", ["@", "main"]),
    ("head-tag", ["@", "HEAD", "refs/tags/v1"]),
    ("deref-tag", ["@", "refs/tags/v1^{}"]),
    ("utf8", ["@", "refs/heads/café"]),
    ("quoted-ref", ["@", '"refs/heads/topic"']),
    ("zero-oid", ["@", "0" * 40]),
    ("mixed-oid", ["@", "0" * 40, "HEAD"]),
    ("stdin-empty", ["--stdin", "@"], b""),
    ("stdin-all", ["--stdin", "--all", "@"], b""),
    ("stdin-one", ["--stdin", "@"], b"refs/heads/main"),
    ("stdin-two", ["--stdin", "@"], b"refs/heads/main\nrefs/heads/topic\n"),
    ("stdin-blank", ["--stdin", "@"], b"\n"),
    ("stdin-crlf", ["--stdin", "@"], b"refs/heads/topic\r\n"),
    ("stdin-utf8", ["--stdin", "@"], "refs/heads/café\n".encode()),
    ("stdin-nul", ["--stdin", "@"], b"HEAD\0ignored\n"),
    ("stdin-plus-argument", ["--stdin", "@", "HEAD"], b"refs/heads/main\n"),
    ("quiet", ["--quiet", "@", "HEAD"]),
    ("quiet-short", ["-q", "@", "HEAD"]),
    ("keep", ["--keep", "--no-progress", "@", "HEAD"]),
    ("keep-short", ["-k", "--no-progress", "@", "HEAD"]),
    ("thin", ["--thin", "@", "HEAD"]),
    ("include-tag", ["--include-tag", "@", "HEAD"]),
    ("upload-pack", ["--upload-pack=git-upload-pack", "@", "HEAD"]),
    ("upload-pack-alternate", ["--upload-pack=git upload-pack", "@", "HEAD"]),
    ("upload-pack-empty", ["--upload-pack=", "@", "HEAD"]),
    ("upload-pack-space", ["--upload-pack", "git-upload-pack", "@", "HEAD"]),
    ("depth", ["--depth=1", "%", "HEAD"]),
    ("depth-two", ["--depth=2", "%", "HEAD"]),
    ("depth-separated", ["--depth", "1", "%", "HEAD"]),
    ("depth-zero", ["--depth=0", "%", "HEAD"]),
    ("depth-suffix", ["--depth=1a", "%", "HEAD"]),
    ("no-progress", ["--no-progress", "@", "HEAD"]),
    ("diagnostic-local", ["--diag-url", "@"]),
    ("diagnostic-file", ["--diag-url", "%"]),
    ("diagnostic-ssh", ["--diag-url", "ssh://user@[::1]:22/path"]),
    ("diagnostic-classic", ["--diag-url", "user@host:/path"]),
    ("diagnostic-empty", ["--diag-url", ""]),
    ("verbose", ["-v", "@", "HEAD", "refs/heads/main"]),
    ("verbose-long", ["--verbose", "@", "HEAD"]),
    ("unknown-short", ["-Z", "@"]),
    ("unknown-long", ["--unknown", "@"]),
    ("short-cluster", ["-qk", "@", "HEAD"]),
    ("prefix", ["--qui", "@", "HEAD"]),
    ("prefix-depth", ["--dep=1", "@", "HEAD"]),
    ("end-options", ["--", "@", "HEAD"]),
    ("trailing-options", ["@", "--all"]),
    ("keep-check-connected", ["--keep", "--check-self-contained-and-connected", "--no-progress", "@", "HEAD"]),
    ("no-filter", ["--filter=blob:none", "--no-filter", "@", "HEAD"]),
    ("shallow-since", ["--shallow-since=2000-01-01", "%", "HEAD"]),
    ("shallow-exclude", ["--shallow-exclude=topic", "%", "HEAD"]),
    ("update-shallow", ["--update-shallow", "@", "HEAD"]),
    ("rpc-empty", ["--stateless-rpc", "@"], b""),
    ("rpc-malformed", ["--stateless-rpc", "@"], b"oops"),
]

SEND = [
    ("help", ["-h"]),
    ("missing-remote", []),
    ("missing-directory", ["../missing.git", "HEAD"]),
    ("empty-remote", ["", "HEAD"]),
    ("matching-default", ["@"]),
    ("all", ["--all", "@"]),
    ("mirror", ["--mirror", "@"]),
    ("all-and-mirror", ["--all", "--mirror", "@"]),
    ("all-and-argument", ["--all", "@", "HEAD"]),
    ("mirror-and-argument", ["--mirror", "@", "HEAD"]),
    ("force", ["--force", "@", "HEAD:main"]),
    ("force-short", ["-f", "@", "HEAD:main"]),
    ("negated-force", ["--force", "--no-force", "@", "HEAD:main"]),
    ("dry-run", ["--dry-run", "@", "HEAD:refs/heads/new"]),
    ("dry-short", ["-n", "@", "HEAD:refs/heads/new"]),
    ("last-dry-run", ["--dry-run", "--no-dry-run", "@", "HEAD:refs/heads/new"]),
    ("tag", ["@", "refs/tags/v1"]),
    ("refspec", ["@", "HEAD:refs/heads/new"]),
    ("two-refspecs", ["@", "HEAD:refs/heads/new", "refs/heads/topic:refs/heads/other"]),
    ("matching-refspec", ["@", ":"]),
    ("deletion", ["@", ":refs/heads/topic"]),
    ("missing-source", ["@", "missing:refs/heads/topic"]),
    ("invalid-destination", ["@", "HEAD:refs/heads/bad..name"]),
    ("unqualified-destination", ["@", "HEAD:other"]),
    ("multiple-colons", ["@", "HEAD:bad:also-bad"]),
    ("empty-refspec", ["@", ""]),
    ("utf8-refspec", ["@", "refs/heads/café:refs/heads/café"]),
    ("receive-pack", ["--receive-pack=git-receive-pack", "@", "HEAD:main"]),
    ("receive-pack-separated", ["--receive-pack", "git-receive-pack", "@", "HEAD:main"]),
    ("receive-pack-exec", ["--exec=git receive-pack", "@", "HEAD:main"]),
    ("receive-pack-empty", ["--receive-pack=", "@", "HEAD:main"]),
    ("remote", ["--remote=origin", "@", "HEAD:main"]),
    ("remote-separated", ["--remote", "origin", "@", "HEAD:main"]),
    ("remote-mismatch", ["--remote=origin", "+", "HEAD:main"]),
    ("remote-unknown", ["--remote=unknown", "@", "HEAD:main"]),
    ("verbose", ["--verbose", "@", "HEAD:main"]),
    ("verbose-short", ["-v", "@", "HEAD:main"]),
    ("quiet", ["--quiet", "@", "HEAD:main"]),
    ("quiet-short", ["-q", "@", "HEAD:main"]),
    ("thin", ["--thin", "@", "HEAD:main"]),
    ("no-thin", ["--no-thin", "@", "HEAD:main"]),
    ("progress", ["--progress", "@", "HEAD:main"]),
    ("no-progress", ["--no-progress", "@", "HEAD:main"]),
    ("atomic", ["--atomic", "@", "HEAD:main", ":refs/heads/topic"]),
    ("no-atomic", ["--no-atomic", "@", "HEAD:main"]),
    ("option", ["--push-option=one", "@", "HEAD:main"]),
    ("two-options", ["--push-option", "one", "--push-option=two", "@", "HEAD:main"]),
    ("empty-option", ["--push-option=", "@", "HEAD:main"]),
    ("signed", ["--signed", "@", "HEAD:main"]),
    ("signed-if-asked", ["--signed=if-asked", "@", "HEAD:main"]),
    ("signed-false", ["--signed=false", "@", "HEAD:main"]),
    ("no-signed", ["--no-signed", "@", "HEAD:main"]),
    ("signed-invalid", ["--signed=maybe", "@", "HEAD:main"]),
    ("stdin-none", ["--stdin", "@"], b""),
    ("stdin-refs", ["--stdin", "@"], b"HEAD:main\nrefs/heads/topic:refs/heads/other\n"),
    ("stdin-crlf", ["--stdin", "@"], b"HEAD:main\r\n"),
    ("stdin-nul", ["--stdin", "@"], b"HEAD:main\0ignored\n"),
    ("helper-status", ["--helper-status", "@", "HEAD:main"]),
    ("rpc-empty", ["--stateless-rpc", "@", "HEAD:main"], b""),
    ("rpc-malformed", ["--stateless-rpc", "@", "HEAD:main"], b"oops"),
    ("lease-implicit", ["--force-with-lease", "@", "HEAD:main"]),
    ("lease-ref", ["--force-with-lease=refs/heads/main", "@", "HEAD:main"]),
    ("lease-new", ["--force-with-lease=refs/heads/new:", "@", "HEAD:refs/heads/new"]),
    ("lease-invalid-oid", ["--force-with-lease=refs/heads/main:garbage", "@", "HEAD:main"]),
    ("force-if-includes", ["--force-if-includes", "@", "HEAD:main"]),
    ("unknown", ["--unknown", "@"]),
    ("unknown-short", ["-Z", "@"]),
    ("ambiguous-prefix", ["--for", "@"]),
    ("unambiguous-prefix", ["--mir", "@"]),
    ("end-options", ["--", "@", "HEAD:main"]),
    ("option-after-remote", ["@", "--dry-run", "HEAD:main"]),
]


def run(args, cwd, env, data=None):
    result = subprocess.run(args, cwd=cwd, env=env, input=data, capture_output=True, timeout=20)
    return result.returncode, result.stdout, result.stderr


def git_ok(git, args, cwd, env):
    status, stdout, stderr = run([git, *args], cwd, env, b"")
    if status:
        raise RuntimeError((args, status, stdout, stderr))
    return stdout


def fixture(git, root, env, object_format):
    root.mkdir()
    for name in ("upstream.git", "alternate.git"):
        git_ok(git, ["init", "--quiet", "--bare", "--initial-branch=main",
                     "--object-format=" + object_format, name], root, env)
        git_ok(git, ["-C", name, "config", "receive.advertisePushOptions", "true"], root, env)
        git_ok(git, ["-C", name, "config", "uploadpack.allowFilter", "true"], root, env)
    git_ok(git, ["init", "--quiet", "--initial-branch=main",
                 "--object-format=" + object_format, "work"], root, env)
    work = root / "work"
    (work / "dir").mkdir()
    for index in (1, 2, 3):
        (work / ("first" if index % 2 else "dir/second")).write_text(str(index) + "\n")
        git_ok(git, ["add", "."], work, env)
        git_ok(git, ["commit", "--quiet", "-m", f"commit {index}"], work, env)
        if index == 1:
            git_ok(git, ["branch", "topic"], work, env)
            git_ok(git, ["tag", "-a", "v1", "-m", "release"], work, env)
        if index == 2:
            git_ok(git, ["branch", "café"], work, env)
            git_ok(git, ["push", "--quiet", "../upstream.git", "--all"], work, env)
            git_ok(git, ["push", "--quiet", "../upstream.git", "--tags"], work, env)
    git_ok(git, ["remote", "add", "origin", "../upstream.git"], work, env)
    git_ok(git, ["clone", "--quiet", "--bare", "work", "bare.git"], root, env)
    for name in ("empty", "blank"):
        git_ok(git, ["init", "--quiet", "--initial-branch=main",
                     "--object-format=" + object_format, name], root, env)


def files(root):
    result = {}
    for path in root.rglob("*"):
        mode = path.lstat().st_mode
        name = str(path.relative_to(root))
        if stat.S_ISLNK(mode):
            result[name] = (mode, os.readlink(path))
        elif stat.S_ISREG(mode):
            result[name] = (mode, path.read_bytes())
        elif stat.S_ISDIR(mode):
            result[name] = (mode, None)
    return result


def case(git, ngit, root, template, command, row, env, layout):
    label, args, *inputs = row
    states = []
    for program in (git, ngit):
        folder = root / "case"
        shutil.copytree(template, folder)
        address = "../../upstream.git" if layout == "work/dir" else "../upstream.git"
        replace = {"@": address, "%": (folder / "upstream.git").as_uri(), "+": "../alternate.git"}
        cwd = folder / layout
        if layout == "linked":
            git_ok(git, ["-C", "work", "worktree", "add", "--quiet", "../linked", "topic"], folder, env)
        before = files(folder)
        result = run([program, command, *(replace.get(arg, arg) for arg in args)],
                     cwd, env, inputs[0] if inputs else b"")
        after = files(folder)
        changes = {path: after.get(path) for path in before.keys() | after.keys()
                   if before.get(path) != after.get(path)}
        states.append((result, changes))
        shutil.rmtree(folder)
    expected, actual = states
    if expected == actual:
        return True
    a, b = expected[1], actual[1]
    paths = sorted(path for path in a.keys() | b.keys() if a.get(path) != b.get(path))
    print(f"{command} {label} ({layout}) Git={expected[0]!r} ngit={actual[0]!r} files={paths!r}")
    return False


def main():
    ngit = os.path.abspath(sys.argv[1])
    commands = sys.argv[2:]
    if any(command not in ("fetch-pack", "send-pack") for command in commands):
        raise SystemExit("usage: wire-plumbing-options.py NGIT [fetch-pack|send-pack]")
    git = shutil.which("git")
    if not git:
        raise SystemExit("git is required on PATH")
    workdir = subprocess.check_output(
        ["sh", "-c", 'cd "$(mktemp -d)" || exit 1\npwd'], text=True).rstrip("\n")
    root = Path(workdir)
    try:
        home = root / "home"
        home.mkdir()
        templates = root / "templates"
        templates.mkdir()
        env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
        env.update(HOME=str(home), LC_ALL="C", TZ="UTC", GIT_CONFIG_NOSYSTEM="1",
                   GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_SYSTEM="/dev/null",
                   GIT_TEMPLATE_DIR=str(templates),
                   GIT_AUTHOR_NAME="Wire Test", GIT_AUTHOR_EMAIL="wire@example.invalid",
                   GIT_COMMITTER_NAME="Wire Test", GIT_COMMITTER_EMAIL="wire@example.invalid",
                   GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
        template = root / "fixture"
        sha256 = root / "sha256"
        fixture(git, template, env, "sha1")
        fixture(git, sha256, env, "sha256")
        failed = 0
        for command, rows, default in (("fetch-pack", FETCH, "empty"),
                                        ("send-pack", SEND, "work")):
            if commands and command not in commands:
                continue
            cases = [(template, row, default) for row in rows]
            if command == "fetch-pack":
                smoke = ("layout", ["--no-progress", "@", "HEAD"])
            else:
                smoke = ("layout", ["--dry-run", "@", "HEAD:refs/heads/new"])
            cases.extend((template, smoke, layout) for layout in ("bare.git", "work/dir", "linked"))
            cases.append((sha256, smoke, default))
            differences = sum(not case(git, ngit, root, selected, command, row, env, layout)
                              for selected, row, layout in cases)
            print(f"{command}: {len(cases)} hand cases, {differences} differences")
            failed += differences
        return bool(failed)
    finally:
        shutil.rmtree(root)


if __name__ == "__main__":
    raise SystemExit(main())
