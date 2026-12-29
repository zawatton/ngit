#!/usr/bin/env python3
"""Compare credential command dispatch cases with the Git on PATH."""
import os
import shutil
import subprocess
import sys


def run(command, arguments):
    env = os.environ.copy()
    env["GIT_CONFIG_GLOBAL"] = "/dev/null"
    env["NGIT_NO_IMAGE"] = "1"
    return subprocess.run([command, *arguments], input=b"", stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, env=env, check=False)


def main():
    if len(sys.argv) != 2:
        raise SystemExit("usage: credential-command.py NGIT")
    git = shutil.which("git")
    if not git:
        raise SystemExit("git not found in PATH")
    ngit = os.path.abspath(sys.argv[1])
    cases = (["credential", "capability"], ["credential", "-h"],
             ["credential", "capability", "extra"])
    failures = 0
    for number, arguments in enumerate(cases, 1):
        expected = run(git, arguments)
        actual = run(ngit, arguments)
        if (expected.returncode, expected.stdout, expected.stderr) == (
                actual.returncode, actual.stdout, actual.stderr):
            print(f"PASS case {number}: {' '.join(arguments)}")
        else:
            failures += 1
            print(f"FAIL case {number}: {' '.join(arguments)}")
            print(f"  expected status {expected.returncode}, got {actual.returncode}")
    print(f"cases={len(cases)} differences={failures}")
    return bool(failures)


if __name__ == "__main__":
    raise SystemExit(main())
