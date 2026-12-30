#!/usr/bin/env python3
"""Compare daemon options with Git on loopback. Usage: wire-daemon-options.py NGIT [SEED [COUNT]]."""

import argparse
import atexit
import os
from pathlib import Path
import random
import shutil
import socket
import subprocess
import time


def run(argv, env, data=None):
    return subprocess.run(argv, env=env, input=data, capture_output=True, timeout=10)


def result(command, env, data):
    value = run(command, env, data)
    return value.returncode, value.stdout, value.stderr


def query(exe, git, env, port, options, directory):
    command = [exe, "daemon", "--listen=127.0.0.1", f"--port={port}",
               "--reuseaddr", *options]
    with subprocess.Popen(command, env=env, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE) as server:
        try:
            for _ in range(250):
                if server.poll() is not None:
                    stdout, stderr = server.communicate()
                    return server.returncode, stdout, stderr
                try:
                    with socket.create_connection(("127.0.0.1", port), timeout=0.2):
                        break
                except OSError:
                    time.sleep(0.02)
            else:
                raise TimeoutError("daemon did not listen")
            response = result([git, "ls-remote", f"git://127.0.0.1:{port}/{directory}"], env, b"")
            return tuple(part.replace(str(port).encode(), b"PORT") if isinstance(part, bytes)
                         else part for part in response)
        finally:
            if server.poll() is None:
                server.terminate()
                try:
                    server.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    server.kill()
                    server.wait()


def fixture(git, env):
    commands = [
        ["init", "-q", "-b", "main", "source"],
        ["-C", "source", "add", "first"],
        ["-C", "source", "commit", "-qm", "first"],
        ["-C", "source", "add", "second"],
        ["-C", "source", "commit", "-qm", "second"],
        ["clone", "-q", "--bare", "source", "base/repo.git"],
        ["-C", "base/repo.git", "tag", "release"],
    ]
    Path("source").mkdir()
    Path("source/first").write_text("one\n", encoding="utf-8")
    Path("source/second").write_text("two\n", encoding="utf-8")
    for command in commands:
        run([git, *command], env, b"").check_returncode()
    shutil.copytree("base/repo.git", "base/café.git")
    shutil.copytree("base/repo.git", "base/directory name.git")
    shutil.copytree("source", "base/worktree-root-marker")
    Path("base/worktree-root-marker/git-daemon-export-ok").touch()
    shutil.copytree("source", "base/worktree-git-marker")
    Path("base/worktree-git-marker/.git/git-daemon-export-ok").touch()
    shutil.copytree("base/repo.git", "base/marked.git")
    Path("base/marked.git/git-daemon-export-ok").touch()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ngit")
    parser.add_argument("seed", type=int, nargs="?", default=1000)
    parser.add_argument("count", type=int, nargs="?", default=16)
    args = parser.parse_args()
    git = shutil.which("git")
    ngit = os.path.abspath(args.ngit)
    scratch = run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1\npwd'], os.environ, b"")
    scratch.check_returncode()
    root = os.fsdecode(scratch.stdout.rstrip(b"\n"))
    atexit.register(shutil.rmtree, root, ignore_errors=True)
    os.chdir(root)
    env = dict(os.environ, HOME=str(Path("home").resolve()), LC_ALL="C",
               GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_AUTHOR_NAME="Wire", GIT_AUTHOR_EMAIL="wire@example.invalid",
               GIT_COMMITTER_NAME="Wire", GIT_COMMITTER_EMAIL="wire@example.invalid")
    env.setdefault("NGIT_NO_IMAGE", "1")
    Path("home").mkdir()
    fixture(git, env)
    base = str(Path("base").resolve())
    fallback = base.lstrip("/") + "/repo.git"
    (Path("base") / fallback).mkdir(parents=True)
    syntax = [
        ("base-missing", ["--base-path=missing"]),
        ("base-empty", ["--base-path="]),
        ("base-argument-omitted", ["--base-path"]),
        ("base-split", ["--base-path", "base"]),
        ("base-prefix", ["--base-p=base"]),
    ]
    hand = [
        ("base-relative", ["--base-path=base"], "repo.git"),
        ("base-absolute", ["--base-path=" + base], "repo.git"),
        ("base-overridden", ["--base-path=missing", "--base-path=base"], "repo.git"),
        ("base-suffix", ["--base-path=base"], "repo"),
        ("base-missing-repository", ["--base-path=base"], "missing.git"),
        ("base-utf8", ["--base-path=base"], "caf%C3%A9.git"),
        ("base-space", ["--base-path=base"], "directory%20name.git"),
        ("base-terminated", ["--base-path=" + base, "--", base], "repo.git"),
        ("base-no-fallback", ["--base-path=base"], fallback),
        ("base-relaxed-shadowed", ["--base-path=base", "--base-path-relaxed"], fallback),
        ("base-relaxed-missing-mapping", ["--base-path=base", "--base-path-relaxed"],
         base.lstrip("/") + "/directory%20name.git"),
    ]

    strict_paths = [
        ("repo.git", base + "/repo.git"),
        ("repo.git", base),
        ("repo.git", "base/repo.git"),
        ("repo", base + "/repo"),
        ("worktree-git-marker", base + "/worktree-git-marker"),
        ("worktree-git-marker/.git", base + "/worktree-git-marker/.git"),
        ("worktree-git-marker/.git/", base + "/worktree-git-marker/.git/"),
    ]

    failures = 0

    def compare(name, values):
        nonlocal failures
        expected, actual = values
        if expected != actual:
            failures += 1
            print(f"{name} Git={expected!r} ngit={actual!r}")

    for name, options in syntax:
        compare(name, [result([exe, "daemon", "--inetd", *options], env, b"")
                       for exe in (git, ngit)])

    def compare_query(name, options, directory, export_all=True):
        with socket.socket() as reservation:
            reservation.bind(("127.0.0.1", 0))
            port = reservation.getsockname()[1]
        # Keep -- before the directory list when exercising the end of options.
        options = (["--export-all"] if export_all else []) + options
        compare(name, [query(exe, git, env, port, options, directory)
                       for exe in (git, ngit)])

    for name, options, directory in hand:
        compare_query(name, options, directory)
    for directory, folder in strict_paths:
        compare_query(f"strict {directory} with {folder}", ["--base-path=" + base,
                      "--strict-paths", folder], directory)
    exports = ("repo.git", "marked.git", "worktree-root-marker", "worktree-git-marker")
    for directory in exports:
        for export_all in (False, True):
            compare_query(f"export-all={export_all} {directory}", ["--base-path=base"],
                          directory, export_all)

    for seed in range(args.seed, args.seed + args.count):
        rng = random.Random(seed)
        options = ["--base-path=" + rng.choice(["base", "./base", base, base + "/"])]
        if rng.choice([False, True]):
            options.insert(0, "--base-path=unused")
        scenario = rng.randrange(4)
        if scenario == 3:
            directory, folder = rng.choice(strict_paths)
            compare_query(f"seed={seed} case=strict-paths",
                          ["--base-path=" + base, "--strict-paths", folder], directory)
            continue
        if scenario == 0:
            compare_query(f"seed={seed} case=export-all", options, rng.choice(exports),
                          rng.choice([False, True]))
        elif scenario == 1:
            options.append("--base-path-relaxed")
            compare_query(f"seed={seed} case=base-path-relaxed", options,
                          rng.choice([fallback, "repo.git", "missing.git"]))
        else:
            compare_query(f"seed={seed} case=base-path", options,
                          rng.choice(["repo.git", "repo", "caf%C3%A9.git",
                                      "directory%20name.git", "missing.git"]))
    print(f"wire-daemon-options: {len(syntax) + len(hand) + len(strict_paths) + 2 * len(exports)} hand cases, "
          f"{args.count} random cases, {failures} differences")
    return bool(failures)


if __name__ == "__main__":
    # The invoking shell creates the root; tests never use the checkout as a fixture.
    raise SystemExit(main())
