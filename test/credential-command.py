#!/usr/bin/env python3
"""Compare credential command dispatch cases with the Git on PATH."""
import os
import shutil
import subprocess
import sys


def run(command, arguments, input_bytes=b""):
    env = os.environ.copy()
    env["GIT_CONFIG_GLOBAL"] = "/dev/null"
    env["NGIT_NO_IMAGE"] = "1"
    return subprocess.run([command, *arguments], input=input_bytes, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, env=env, check=False)


def main():
    if len(sys.argv) != 2:
        raise SystemExit("usage: credential-command.py NGIT")
    git = shutil.which("git")
    if not git:
        raise SystemExit("git not found in PATH")
    ngit = os.path.abspath(sys.argv[1])
    request = b"protocol=https\nhost=example.invalid\n\n"
    supplied = request.replace(b"\n\n", b"\nusername=fixture-user\npassword=made-up-secret\n\n")
    cases = ((["credential", "capability"], b""), (["credential", "-h"], b""),
             (["credential", "capability", "extra"], b""), (["credential", "fill"], b""),
             (["credential", "fill"], supplied), (["credential", "approve"], request),
             (["credential", "reject"], request))
    failures = 0
    for number, (arguments, input_bytes) in enumerate(cases, 1):
        expected = run(git, arguments, input_bytes)
        actual = run(ngit, arguments, input_bytes)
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
