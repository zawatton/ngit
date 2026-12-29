#!/usr/bin/env python3
"""Compare pack commands from bare, linked-worktree, and nested directories."""
import importlib.util
import os
from pathlib import Path
import shutil
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("manual", ROOT / "test/packs-manual-cases.py")
manual = importlib.util.module_from_spec(spec)
spec.loader.exec_module(manual)


def context(root, base, mode, side):
    path = os.path.join(root, mode + "-" + side)
    if mode == "bare":
        made = manual.run(manual.GIT, root, ["clone", "-q", "--bare", base, path])
        if made.returncode:
            raise RuntimeError(made.stderr.decode(errors="replace"))
        return path, path
    shutil.copytree(base, path)
    if mode == "linked":
        linked = path + "-worktree"
        made = manual.run(manual.GIT, path, ["worktree", "add", "-q", "--detach", linked, "HEAD"])
        if made.returncode:
            raise RuntimeError(made.stderr.decode(errors="replace"))
        return linked, path
    nested = os.path.join(path, "nested", "inside")
    os.makedirs(nested)
    return nested, path


def make_sha256_fixture(base):
    os.mkdir(base)
    manual.run(manual.GIT, base, ["init", "-q", "--object-format=sha256", "-b", "main"])
    manual.run(manual.GIT, base, ["config", "gc.auto", "0"])
    for i, name in enumerate(("one file", "é_日本", "line\nname")):
        with open(os.path.join(base, name), "wb") as stream:
            stream.write(("sha256 file %d\n" % i).encode())
        manual.run(manual.GIT, base, ["add", "-A"])
        result = manual.run(manual.GIT, base, ["commit", "-qm", "sha256 context %d" % i])
        if result.returncode:
            raise RuntimeError(result.stderr.decode(errors="replace"))
    manual.run(manual.GIT, base, ["repack", "-ad"])
    packdir = os.path.join(base, ".git", "objects", "pack")
    packname = next(n for n in sorted(os.listdir(packdir)) if n.endswith(".pack"))
    oid = manual.run(manual.GIT, base, ["hash-object", "-w", "--stdin"], b"sha256 loose object\n").stdout.strip()
    result = manual.run(manual.GIT, base, ["pack-objects", ".git/objects/pack/pack"], oid + b"\n")
    if result.returncode:
        raise RuntimeError(result.stderr.decode(errors="replace"))
    return packname


def normalized_state(path, linked=None):
    files, objects = manual.state(path)
    replacements = [path]
    if linked:
        replacements.append(linked)
    normalized = []
    for rel, kind, content in files:
        if "/worktrees/" in rel.replace(os.sep, "/"):
            continue
        normalized_rel = rel.replace(os.sep, "/")
        if ("/objects/pack/" in "/" + normalized_rel and
                normalized_rel.endswith((".pack", ".idx", ".rev", ".bitmap", ".mtimes", ".promisor"))):
            continue
        if kind == "file":
            for value in replacements:
                content = content.replace(value.encode(), b"<repo>")
        normalized.append((normalized_rel, kind, content))
    return normalized, objects


def normalized_result(result, repo, cwd):
    stdout, stderr = result.stdout, result.stderr
    for value in (repo, cwd):
        stdout = stdout.replace(value.encode(), b"<repo>")
        stderr = stderr.replace(value.encode(), b"<repo>")
    return result.returncode, stdout, stderr


def main():
    root = os.getcwd()
    bases = []
    for object_format in ("sha1", "sha256"):
        base = os.path.join(root, "source-" + object_format)
        packname = manual.make_fixture(base) if object_format == "sha1" else make_sha256_fixture(base)
        bases.append((object_format, base, packname))
    commands = [
        ("show-index", ["show-index"], b"", False),
        ("unpack-objects", ["unpack-objects", "-n", "-q"], b"", False),
        ("prune-packed", ["prune-packed", "-n"], b"", True),
        ("pack-redundant", ["pack-redundant", "--i-still-use-this", "--all"], b"", True),
        ("update-server-info", ["update-server-info", "-f"], b"", True),
        ("commit-graph", ["commit-graph", "write", "--reachable"], b"", True),
        ("multi-pack-index", ["multi-pack-index", "write"], b"", True),
        ("maintenance", ["maintenance", "run", "--task=commit-graph"], b"", True),
        ("gc-cruft", ["gc", "--cruft", "--no-prune", "-q"], b"", True),
        ("repack", ["repack", "-q", "-d"], b"", True),
        ("index-pack", ["index-pack", "--stdin", "--fix-thin"], b"", True),
    ]
    modes = ("bare", "linked", "subdir")
    failures = 0
    checked = 0
    for object_format, base, packname in bases:
        scope = os.path.join(root, object_format)
        os.mkdir(scope)
        packdir = os.path.join(base, ".git", "objects", "pack")
        idxname = packname[:-5] + ".idx"
        pack = open(os.path.join(packdir, packname), "rb").read()
        index = open(os.path.join(packdir, idxname), "rb").read()
        format_commands = [(name, args, index if name == "show-index" else
                            pack if name in ("unpack-objects", "index-pack") else data,
                            compare_files)
                           for name, args, data, compare_files in commands]
        for mode in modes:
            for name, args, data, compare_files in format_commands:
                ref_cwd, ref_repo = context(scope, base, mode, "git-" + name)
                ngit_cwd, ngit_repo = context(scope, base, mode, "ngit-" + name)
                a = manual.run(manual.GIT, ref_cwd, args, data)
                b = manual.run(manual.NGIT, ngit_cwd, args, data)
                checked += 1
                same = normalized_result(a, ref_repo, ref_cwd) == normalized_result(b, ngit_repo, ngit_cwd)
                state_a = state_b = None
                if same and compare_files:
                    state_a = normalized_state(ref_repo, ref_cwd if mode == "linked" else None)
                    state_b = normalized_state(ngit_repo, ngit_cwd if mode == "linked" else None)
                    same = state_a == state_b
                if not same:
                    failures += 1
                    print("FAIL %s %s %s" % (object_format, mode, name), file=sys.stderr)
                    print("git:  %d %r %r" % (a.returncode, a.stdout[:240], a.stderr[:240]), file=sys.stderr)
                    print("ngit: %d %r %r" % (b.returncode, b.stdout[:240], b.stderr[:240]), file=sys.stderr)
                    if state_a != state_b and state_a is not None:
                        left = dict((item[0], item[2]) for item in state_a[0])
                        right = dict((item[0], item[2]) for item in state_b[0])
                        print("files differ: " + repr(sorted(k for k in left.keys() | right.keys()
                                                             if left.get(k) != right.get(k))[:10]), file=sys.stderr)
    print("packs-context-cases: %d format/mode/command comparisons, %d differences" % (checked, failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
