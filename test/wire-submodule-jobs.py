#!/usr/bin/env python3
"""Compare recursive fetch scheduling against Git with local upload barriers."""

import argparse
import os
from pathlib import Path
import random
import shutil
import subprocess


SETUP = r'''cd "$(mktemp -d)" || exit 1
mkdir home gates || exit 1
pwd
'''

GATE = """#!/usr/bin/env python3
import os
from pathlib import Path
import sys
import time

gate = Path(os.environ["WIRE_GATE"])
name = Path(sys.argv[0]).name
(gate / name).touch()
partners = os.environ["WIRE_PARTNERS"].split(",")
if name in partners:
    end = time.monotonic() + 5
    while not all((gate / partner).is_file() for partner in partners):
        if time.monotonic() >= end:
            sys.exit("submodule fetches did not overlap")
        time.sleep(0.01)
uploader = os.environ["WIRE_UPLOAD_PACK"]
os.execv(uploader, [uploader, *sys.argv[1:]])
"""

OPTIONS = [
    ("jobs-attached", [], ["--jobs=2"], ("worker-1", "worker-3")),
    ("jobs-separate", [], ["--jobs", "2"], ("worker-1", "worker-3")),
    ("jobs-short", [], ["-j2"], ("worker-1", "worker-3")),
    ("jobs-short-separate", [], ["-j", "2"], ("worker-1", "worker-3")),
    ("jobs-auto", [], ["--jobs=0"], ("worker-1", "worker-2")),
    ("fetch-parallel", ["-c", "fetch.parallel=2"], [], ("worker-1", "worker-3")),
    ("submodule-fetchjobs", ["-c", "submodule.fetchJobs=2"], [], ("worker-1", "worker-3")),
    ("submodule-config-precedence", ["-c", "fetch.parallel=1", "-c", "submodule.fetchJobs=2"],
     [], ("worker-1", "worker-3")),
    ("command-line-precedence", ["-c", "fetch.parallel=1", "-c", "submodule.fetchJobs=1"],
     ["--jobs=3"], ("worker-1", "worker-2", "worker-3")),
    ("serial", [], ["--jobs=1"], ()),
]


def run(argv, env, cwd=None):
    return subprocess.run(argv, env=env, cwd=cwd, capture_output=True, stdin=subprocess.DEVNULL,
                          timeout=20)


def setup(git, root, env, names):
    def gitrun(*args):
        run([git, *args], env, root).check_returncode()

    gitrun("init", "-q", "-b", "main", "project")
    for i, name in enumerate(names, 1):
        source = root / f"source-{i}"
        gitrun("init", "-q", "-b", "main", source)
        gitrun("-C", source, "commit", "--allow-empty", "-qm", f"initial-{i}")
        gitrun("-C", "project", "submodule", "add", "-q", source, name)
        gate = root / f"worker-{i}"
        gate.write_text(GATE, encoding="utf-8")
        gate.chmod(0o700)
    gitrun("-C", "project", "commit", "-qm", "add submodules")
    for client in ("expected", "actual"):
        gitrun("clone", "-q", "--recurse-submodules", "project", client)
        (root / "gates" / client).mkdir()
        for i, name in enumerate(names, 1):
            gitrun("-C", root / client / name, "config", "remote.origin.uploadpack",
                   root / f"worker-{i}")
    for i in range(1, len(names) + 1):
        gitrun("-C", f"source-{i}", "commit", "--allow-empty", "-qm", f"update-{i}")


def snapshot(git, root, env, names):
    state = []
    for name in ("", *names):
        path = root / name
        refs = run([git, "for-each-ref", "--format=%(refname) %(objectname)"], env, path)
        objects = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, path)
        fetch_head = run([git, "rev-parse", "--git-path", "FETCH_HEAD"], env, path)
        for result in (refs, objects, fetch_head):
            result.check_returncode()
        filename = path / os.fsdecode(fetch_head.stdout.strip())
        state.append((refs.stdout, objects.stdout, filename.read_bytes() if filename.exists() else None))
    return state


def compare(git, ngit, case, names, verbose):
    created = run(["sh", "-c", SETUP], os.environ)
    created.check_returncode()
    root = Path(os.fsdecode(created.stdout.rstrip(b"\n")))
    options_name, configs, options, partners = case
    env = dict(os.environ, HOME=str(root / "home"), GIT_CONFIG_NOSYSTEM="1",
               GIT_CONFIG_GLOBAL="/dev/null", GIT_ALLOW_PROTOCOL="file", LC_ALL="C",
               GIT_AUTHOR_NAME="Wire", GIT_AUTHOR_EMAIL="wire@example.invalid",
               GIT_COMMITTER_NAME="Wire", GIT_COMMITTER_EMAIL="wire@example.invalid")
    env.setdefault("NGIT_NO_IMAGE", "1")
    uploader = run([git, "--exec-path"], env)
    uploader.check_returncode()
    env["WIRE_UPLOAD_PACK"] = str(Path(os.fsdecode(uploader.stdout.strip())) / "git-upload-pack")
    env["WIRE_PARTNERS"] = ",".join(partners)
    try:
        setup(git, root, env, names)
        outcomes = []
        for binary, label in ((git, "expected"), (ngit, "actual")):
            marker_dir = root / "gates" / label
            cmd = [binary, *configs, "fetch", "--recurse-submodules=yes", *options]
            if not verbose:
                cmd.append("--quiet")
            result = run(cmd, dict(env, WIRE_GATE=str(marker_dir)), root / label)
            outcomes.append((result.returncode, result.stdout, result.stderr,
                             sorted(path.name for path in marker_dir.iterdir()),
                             snapshot(git, root / label, env, names)))
        expected, actual = outcomes
        ok = expected == actual and expected[0] == 0
        return (ok, f"{options_name} names={names!r} quiet={not verbose} "
                f"Git={expected[:4]!r} ngit={actual[:4]!r} files_equal={expected[4] == actual[4]}")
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
    failures = 0
    for case in OPTIONS:
        ok, detail = compare(git, ngit, case, ("a", "b", "c"), True)
        if not ok:
            failures += 1
            print(detail)
    for seed in range(args.seed, args.seed + args.count):
        rng = random.Random(seed)
        case = rng.choice(OPTIONS)
        names = rng.choice([("a", "b", "c"), ("a", "b folder", "c"),
                            ("a", "b", "café"), ("a", "b", "c/nested")])
        ok, detail = compare(git, ngit, case, names, rng.choice([True, False]))
        if not ok:
            failures += 1
            print(f"seed={seed} {detail}")
    print(f"wire-submodule-jobs: {len(OPTIONS)} hand cases, {args.count} seeded cases, {failures} differences")
    return int(failures != 0)


if __name__ == "__main__":
    raise SystemExit(main())
