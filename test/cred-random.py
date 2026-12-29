#!/usr/bin/env python3
"""Compare the implemented credential CLI slice with Git.

Usage: cred-random.py NGIT [--seeds S[,S2|A-B]] [--seconds N] [--keep]
"""
import argparse
import os
import random
import shutil
import subprocess
import sys
import time


def command(argv, cwd, env, data=b""):
    return subprocess.run([sys.executable, "/tmp/reap.py", *argv], cwd=cwd,
                          env=env, input=data, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=20, check=False)


def fresh_cwd():
    p = subprocess.run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'],
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=True)
    return p.stdout.decode().strip()


def one_seed(seed, ngit, keep, count):
    rng = random.Random(seed)
    top = fresh_cwd()
    os.chmod(top, 0o700)
    home = os.path.join(top, "home")
    os.mkdir(home, 0o700)
    env = dict(os.environ, HOME=home, GIT_CONFIG_GLOBAL="/dev/null",
               GIT_CONFIG_NOSYSTEM="1", LC_ALL="C", GIT_PAGER="cat",
               GIT_TERMINAL_PROMPT="0", NGIT_NO_IMAGE="1")
    cases = [(["credential", "capability"], b""),
             (["credential", "-h"], b""),
             (["credential", "capability", rng.choice(["x", "--wat", "fill"])], b""),
             (["credential", rng.choice(["bad", "", "--unknown"])], b"")]
    for _ in range(max(0, count - len(cases))):
        operation = rng.choice(["fill", "approve", "reject"])
        host = rng.choice(["example.invalid", "localhost", "a.b.invalid"])
        request = ("protocol=https\nhost=" + host + "\n").encode()
        if rng.randrange(2):
            request += b"username=fixture-user\npassword=made-up-password\n"
        cases.append((["credential", operation], request + b"\n"))
    failures = 0
    git = shutil.which("git")
    if not git:
        raise RuntimeError("git not found in PATH")
    for number, (args, data) in enumerate(cases, 1):
        expected = command([git, *args], top, env, data)
        actual = command([ngit, *args], top, env, data)
        if (expected.returncode, expected.stdout, expected.stderr) != (
                actual.returncode, actual.stdout, actual.stderr):
            failures += 1
            expected_keys = [line.split(b"=", 1)[0].decode("ascii", "replace")
                             for line in expected.stdout.splitlines() if b"=" in line]
            actual_keys = [line.split(b"=", 1)[0].decode("ascii", "replace")
                           for line in actual.stdout.splitlines() if b"=" in line]
            safe_expected_error = expected.stderr.decode("utf-8", "replace")
            safe_actual_error = actual.stderr.decode("utf-8", "replace")
            for line in data.decode("utf-8", "replace").splitlines():
                if "=" in line:
                    value = line.split("=", 1)[1]
                    if value:
                        safe_expected_error = safe_expected_error.replace(value, "<field>")
                        safe_actual_error = safe_actual_error.replace(value, "<field>")
            print("FAIL seed=%d case=%d command=%s status=%d/%d keys=%s/%s stderr-bytes=%d/%d"
                  % (seed, number, args[1], expected.returncode, actual.returncode,
                     expected_keys, actual_keys, len(expected.stderr), len(actual.stderr)))
            if safe_expected_error != safe_actual_error:
                print("  stderr git=%r ngit=%r" % (safe_expected_error, safe_actual_error))
    if failures and keep:
        print("kept seed=%d folder=%s" % (seed, top))
    else:
        shutil.rmtree(top)
    return len(cases), failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--cases", type=int, default=12)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    seeds = []
    for part in args.seeds.split(","):
        lo, _, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi or lo) + 1))
    if not seeds or args.cases < 1:
        print("0 cases; provide at least one seed and a positive --cases")
        return 1
    ngit = os.path.abspath(args.ngit)
    start = time.monotonic()
    total = failed = n = 0
    while n < len(seeds) or args.seconds:
        if args.seconds and time.monotonic() - start >= args.seconds:
            break
        seed = seeds[n] if n < len(seeds) else seeds[-1] + n - len(seeds) + 1
        cases, bad = one_seed(seed, ngit, args.keep, args.cases)
        n += 1
        total += cases
        failed += bad
        if n >= len(seeds) and not args.seconds:
            break
    print("%d seeds, %d cases, %d differences" % (n, total, failed))
    return int(not total or bool(failed))


if __name__ == "__main__":
    raise SystemExit(main())
