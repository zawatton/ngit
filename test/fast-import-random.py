#!/usr/bin/env python3
"""Random empty-commit fast-import comparisons against Git."""
import argparse
import difflib
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
import time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@example.com",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@example.com",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
           NGIT_NO_IMAGE="1")

def run(argv, cwd, stdin=None):
    return subprocess.run(argv, cwd=cwd, env=ENV, input=stdin,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=30)

def one_case(ngit, seed, keep):
    root = tempfile.mkdtemp(prefix="ngit-fast-import-")
    rng = random.Random(seed)
    try:
        source = os.path.join(root, "source")
        os.mkdir(source)
        os.mkdir(os.path.join(source, "dir"))
        object_format = rng.choice(["sha1", "sha256"])
        init = ["git", "init", "-q"]
        if object_format == "sha256": init += ["--object-format=sha256"]
        p = run(init + [source], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        for i in range(rng.randrange(1, 8)):
            if os.path.exists(os.path.join(source, "dir", "file")) and rng.randrange(5) == 0:
                os.unlink(os.path.join(source, "dir", "file"))
                p = run(["git", "-C", source, "add", "-A"], root)
                if p.returncode: raise RuntimeError(p.stderr.decode())
            elif rng.randrange(3):
                with open(os.path.join(source, "dir", "file"), "wb") as f:
                    f.write(bytes(rng.randrange(256) for _ in range(rng.randrange(1, 40))))
                p = run(["git", "-C", source, "add", "dir/file"], root)
                if p.returncode: raise RuntimeError(p.stderr.decode())
            if rng.randrange(4) == 0:
                with open(os.path.join(source, "dir", "with space"), "wb") as f:
                    f.write(bytes(rng.randrange(256) for _ in range(rng.randrange(1, 20))))
                p = run(["git", "-C", source, "add", "-A"], root)
                if p.returncode: raise RuntimeError(p.stderr.decode())
            if rng.randrange(5) == 0:
                with open(os.path.join(source, "dir", "café"), "wb") as f:
                    f.write(bytes(rng.randrange(256) for _ in range(rng.randrange(1, 20))))
                p = run(["git", "-C", source, "add", "-A"], root)
                if p.returncode: raise RuntimeError(p.stderr.decode())
            p = run(["git", "-C", source, "-c", "user.name=A", "-c",
                     "user.email=a@example.com", "commit", "--allow-empty", "-qm",
                     "subject-%d-%d" % (seed, i)], root)
            if p.returncode: raise RuntimeError(p.stderr.decode())
        base_branch = run(["git", "-C", source, "branch", "--show-current"], root).stdout.decode().strip()
        p = run(["git", "-C", source, "branch", "side"], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        p = run(["git", "-C", source, "checkout", "-q", "side"], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        with open(os.path.join(source, "side-file"), "wb") as f: f.write(bytes([seed % 256]))
        run(["git", "-C", source, "add", "side-file"], root)
        p = run(["git", "-C", source, "-c", "user.name=A", "-c", "user.email=a@example.com",
                 "commit", "-qm", "side"], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        p = run(["git", "-C", source, "checkout", "-q", base_branch], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        with open(os.path.join(source, "main-file"), "wb") as f: f.write(bytes([seed % 251]))
        run(["git", "-C", source, "add", "main-file"], root)
        p = run(["git", "-C", source, "-c", "user.name=A", "-c", "user.email=a@example.com",
                 "commit", "-qm", "main"], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        p = run(["git", "-C", source, "-c", "user.name=A", "-c", "user.email=a@example.com",
                 "merge", "--no-ff", "-qm", "merge", "side"], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        p = run(["git", "-C", source, "-c", "user.name=A", "-c",
                 "user.email=a@example.com", "tag", "-a", "v%d" % seed, "-m", "tag"], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        p = run(["git", "-C", source, "tag", "light-%d" % seed], root)
        if p.returncode: raise RuntimeError(p.stderr.decode())
        exported = run(["git", "-C", source, "fast-export", "--all"], root)
        if exported.returncode: raise RuntimeError(exported.stderr.decode())
        ngit_exported = run([ngit, "-C", source, "fast-export", "--all"], root)
        if ngit_exported.returncode: raise RuntimeError("ngit export: " + ngit_exported.stderr.decode())
        if (exported.stdout, exported.stderr) != (ngit_exported.stdout, ngit_exported.stderr):
            diff = "".join(difflib.unified_diff(
                exported.stdout.decode("utf-8", "replace").splitlines(True),
                ngit_exported.stdout.decode("utf-8", "replace").splitlines(True),
                fromfile="git", tofile="ngit"))
            raise RuntimeError("fast-export streams differ: " + diff[:700])
        mark_ids = re.findall(rb"^mark (:[0-9]+)$", exported.stdout, re.M)
        blob_ids = re.findall(rb"^blob\nmark (:[0-9]+)$", exported.stdout, re.M)
        stream = exported.stdout
        if mark_ids: stream += b"get-mark " + mark_ids[-1] + b"\n"
        if blob_ids: stream += b"cat-blob " + blob_ids[0] + b"\n"
        if mark_ids and os.path.exists(os.path.join(source, "dir", "file")):
            stream += b"ls " + mark_ids[-1] + b" dir/file\n"
        results = []
        marks = []
        for name, command in (("git", ["git", "fast-import", "--quiet"]),
                              ("ngit", [ngit, "fast-import", "--quiet"])):
            target = os.path.join(root, name)
            init = ["git", "init", "-q"]
            if object_format == "sha256": init += ["--object-format=sha256"]
            p = run(init + [target], root)
            marks_file = os.path.join(root, name + "-marks")
            command = command + ["--export-marks=" + marks_file]
            p = run(command, target, stream)
            results.append((p.returncode, p.stdout, p.stderr))
            with open(marks_file, "rb") as f: marks.append(f.read())
            if p.returncode: raise RuntimeError(name + ": " + p.stderr.decode())
        if marks[0] != marks[1]: raise RuntimeError("marks differ")
        if results[0] != results[1]: raise RuntimeError("import command result differs")
        refs = []
        for name in ("git", "ngit"):
            p = run(["git", "-C", os.path.join(root, name), "show-ref"], root)
            refs.append(p.stdout)
        if refs[0] != refs[1]: raise RuntimeError("refs differ")
        objects = []
        for name in ("git", "ngit"):
            p = run(["git", "-C", os.path.join(root, name), "rev-list", "--objects", "--all"], root)
            objects.append(p.stdout)
        if objects[0] != objects[1]: raise RuntimeError("objects differ")
        return None
    except Exception as e:
        if keep: print("kept " + root, file=sys.stderr)
        else: shutil.rmtree(root, ignore_errors=True)
        return str(e)
    finally:
        if not keep: shutil.rmtree(root, ignore_errors=True)

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("ngit")
    ap.add_argument("--seeds", default="")
    ap.add_argument("--seconds", type=float, default=1)
    ap.add_argument("--keep", action="store_true")
    a = ap.parse_args()
    seeds = [int(x) for x in a.seeds.split(",") if x] or [random.SystemRandom().randrange(1, 2**31)]
    start = time.monotonic(); case = 0
    while True:
        seed = seeds[case % len(seeds)] + case
        error = one_case(a.ngit, seed, a.keep)
        if error:
            print("fast-import-random: seed %d case %d: %s" % (seed, case + 1, error), file=sys.stderr)
            return 1
        case += 1
        if a.seconds <= 0 or time.monotonic() - start >= a.seconds: break
    print("fast-import-random: %d cases" % case)
    return 0 if case else 1

if __name__ == "__main__": sys.exit(main())
