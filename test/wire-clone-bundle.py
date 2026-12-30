#!/usr/bin/env python3
"""Compare clone --bundle-uri with HTTP and local bundle resources."""

import argparse
import os
from pathlib import Path
import random
import select
import shutil
import subprocess
import sys


CASES = [
    ("single", "sha1", False, []),
    ("single", "sha256", False, []),
    ("single", "sha1", True, ["--no-checkout"]),
    ("single", "sha1", False, ["--bare"]),
    ("missing", "sha1", False, []),
    ("all", "sha1", False, []),
    ("all", "sha256", True, []),
    ("any", "sha1", False, []),
    ("token", "sha1", False, []),
    ("token", "sha256", False, []),
    ("refresh", "sha1", False, []),
    ("refresh-dry", "sha256", False, []),
    ("refresh-missing", "sha1", True, []),
]


def run(argv, env, cwd=None):
    return subprocess.run(argv, env=env, cwd=cwd, stdin=subprocess.DEVNULL,
                          capture_output=True, timeout=20)


def compare(git, ngit, case):
    flavor, fmt, local, options = case
    made = run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1\npwd'], os.environ)
    made.check_returncode()
    root = Path(os.fsdecode(made.stdout.rstrip(b"\n")))
    home = root / "home"
    home.mkdir()
    env = dict(os.environ, HOME=str(home), GIT_CONFIG_GLOBAL="/dev/null",
               GIT_CONFIG_NOSYSTEM="1", GIT_ALLOW_PROTOCOL="file:http:https",
               GIT_AUTHOR_NAME="Wire", GIT_AUTHOR_EMAIL="wire@example.invalid",
               GIT_COMMITTER_NAME="Wire", GIT_COMMITTER_EMAIL="wire@example.invalid",
               GIT_AUTHOR_DATE="2024-01-01T00:00:00+00:00",
               GIT_COMMITTER_DATE="2024-01-01T00:00:00+00:00", LC_ALL="C")
    env.setdefault("NGIT_NO_IMAGE", "1")

    def gitrun(*args):
        result = run([git, *args], env, root)
        result.check_returncode()
        return result.stdout

    try:
        gitrun("init", "-q", "-b", "main", "--object-format=" + fmt, "source")
        (root / "source" / "file").write_bytes(b"first commit\n")
        gitrun("-C", "source", "add", "file")
        gitrun("-C", "source", "commit", "-qm", "first")
        gitrun("-C", "source", "bundle", "create", root / "first.bundle", "--all")
        (root / "source" / "second").write_bytes(b"second commit\n")
        gitrun("-C", "source", "add", "second")
        gitrun("-C", "source", "commit", "-qm", "second")
        gitrun("-C", "source", "bundle", "create", root / "incremental.bundle",
               "HEAD^..refs/heads/main")
        path = "first.bundle"
        if flavor == "missing":
            path = "missing.bundle"
        refresh = flavor.startswith("refresh")
        if flavor in ("all", "any", "token") or refresh:
            path = "bundle-list"
            if flavor == "any":
                body = ('[bundle]\nversion = 1\nmode = any\n'
                        '[bundle "unavailable"]\nuri = missing.bundle\n'
                        '[bundle "first"]\nuri = first.bundle\n')
            elif refresh:
                body = ('[bundle]\nversion = 1\nmode = all\nheuristic = creationToken\n'
                        '[bundle "first"]\nuri = first.bundle\ncreationToken = 1\n')
            elif flavor == "token":
                body = ('[bundle]\nversion = 1\nmode = all\nheuristic = creationToken\n'
                        '[bundle "incremental"]\nuri = incremental.bundle\ncreationToken = 2\n'
                        '[bundle "first"]\nuri = first.bundle\ncreationToken = 1\n')
            else:
                body = ('[bundle]\nversion = 1\nmode = all\n'
                        '[bundle "incremental"]\nuri = incremental.bundle\n'
                        '[bundle "first"]\nuri = first.bundle\n')
            (root / path).write_text(body, encoding="utf-8")
        server_script = Path(__file__).with_name("wire-pack-uris.py")
        with subprocess.Popen([sys.executable, str(server_script), "--http"], cwd=root, env=env,
                              stdout=subprocess.PIPE, stderr=subprocess.DEVNULL) as server:
            try:
                if not select.select([server.stdout], [], [], 5)[0]:
                    raise TimeoutError("HTTP bundle fixture did not listen")
                port = int(server.stdout.readline().strip())
                bundle = (root / path).as_uri() if local else f"http://127.0.0.1:{port}/{path}"
                results = []
                for exe in (git, ngit):
                    if refresh:
                        (root / path).write_text(body, encoding="utf-8")
                    result = run([exe, "clone", *options, "--bundle-uri=" + bundle,
                                  (root / "source").as_uri(), "target"], env, root)
                    target = root / "target"
                    refreshed = None
                    if refresh and result.returncode == 0:
                        with (root / path).open("a", encoding="utf-8") as stream:
                            stream.write('[bundle "incremental"]\nuri = incremental.bundle\ncreationToken = 2\n')
                        if flavor == "refresh-missing":
                            gitrun("-C", target, "remote", "set-url", "origin", root / "absent")
                        fetched = run([exe, "fetch", *(["--dry-run"] if flavor == "refresh-dry" else [])],
                                      env, target)
                        refreshed = (fetched.returncode, fetched.stdout, fetched.stderr)
                    files = {str(p.relative_to(target)): p.read_bytes()
                             for p in target.rglob("*") if p.is_file() and
                             (p.name in ("HEAD", "config", "file", "second", "FETCH_HEAD")
                              or "refs" in p.relative_to(target).parts)}
                    inventory = run([git, "-C", target, "cat-file", "--batch-all-objects",
                                     "--batch-check"], env).stdout if target.is_dir() else b""
                    results.append((result.returncode, result.stdout, result.stderr,
                                    inventory, files, refreshed))
                    if target.is_dir():
                        shutil.rmtree(target)
            finally:
                if server.poll() is None:
                    server.terminate()
                    server.wait(timeout=5)
        expected, actual = results
        return (expected == actual and expected[0] == 0,
                f"case={flavor} format={fmt} local={local} flags={options!r} "
                f"Git={expected[:3]!r} ngit={actual[:3]!r} "
                f"objects_equal={expected[3] == actual[3]} files_equal={expected[4] == actual[4]} "
                f"refresh={expected[5]!r}/{actual[5]!r}")
    finally:
        shutil.rmtree(root, ignore_errors=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ngit")
    parser.add_argument("--seed", type=int, default=1000)
    parser.add_argument("--count", type=int, default=12)
    args = parser.parse_args()
    git = shutil.which("git")
    if not git:
        parser.error("git was not found in PATH")
    ngit = os.path.abspath(args.ngit)
    differences = 0
    for case in CASES:
        ok, detail = compare(git, ngit, case)
        if not ok:
            differences += 1
            print(detail)
    for seed in range(args.seed, args.seed + args.count):
        rng = random.Random(seed)
        case = (rng.choice(["single", "all", "any", "token", "missing"]),
                rng.choice(["sha1", "sha256"]), rng.choice([True, False]),
                rng.choice([[], ["--bare"], ["--no-checkout"]]))
        ok, detail = compare(git, ngit, case)
        if not ok:
            differences += 1
            print(f"seed={seed} {detail}")
    print(f"wire-clone-bundle: {len(CASES)} hand cases, {args.count} seeded cases, {differences} differences")
    return int(differences != 0)


if __name__ == "__main__":
    raise SystemExit(main())
