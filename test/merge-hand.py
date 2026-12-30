#!/usr/bin/env python3
"""Run hand-picked merge CLI cases against Git and compare checkout state."""
import argparse
from dataclasses import dataclass
from itertools import combinations, product
import os
import re
from pathlib import Path
import shlex
import shutil
import stat
import subprocess
import tempfile
import time

ENV = dict(os.environ, LC_ALL="C", GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1", GIT_TEMPLATE_DIR="",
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
    linked: bool = False


def run(argv, repo, stdin=b"", env=None):
    result = subprocess.run(argv, cwd=repo, env=ENV if env is None else env,
                            input=stdin, capture_output=True, timeout=60)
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

    if name.startswith("checkout-attr-transition-"):
        transition = name.removeprefix("checkout-attr-transition-")
        if transition != "add":
            write(repo, ".gitattributes", b"* text eol=crlf\n")
        write(repo, "changed", b"base\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "base")
        git(repo, "branch", "base")
        git(repo, "switch", "-qc", "side")
        if transition == "delete":
            git(repo, "rm", ".gitattributes")
        else:
            ending = b"crlf" if transition == "add" else b"lf"
            write(repo, ".gitattributes", b"* text eol=" + ending + b"\n")
        write(repo, "added", b"from side\n")
        write(repo, "changed", b"from side\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "side")
        git(repo, "switch", "-q", "main")
        write(repo, "changed", b"from main\n")
        git(repo, "commit", "-qam", "main")
        return repo

    if name == "am-empty-patch":
        git(repo, "commit", "-qm", "base", "--allow-empty")
        git(repo, "commit", "-qm", "empty change", "--allow-empty")
        mail = git(repo, "format-patch", "-1", "--always", "--stdout")
        git(repo, "reset", "--hard", "HEAD^")
        packet = repo / ".git" / "empty.mail"
        packet.write_bytes(mail)
        git(repo, "am", str(packet), allow=(128,))
        packet.unlink()
        return repo

    if name == "split-rename-shares-destination":
        for path in ("left-source", "right-source"):
            write(repo, path, "".join(f"{path} {line}\n" for line in range(12)).encode())
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "sources")
        git(repo, "switch", "-qc", "side")
        git(repo, "mv", "left-source", "shared")
        source = repo / "right-source"
        source.write_bytes(source.read_bytes().replace(b"right-source 6", b"edited on side"))
        git(repo, "commit", "-qam", "rename one and edit the other")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "left-source", "left")
        git(repo, "mv", "right-source", "shared")
        git(repo, "commit", "-qm", "split rename and overlapping rename")
        for first, second in (("main", "side"), ("side", "main")):
            oid = git(repo, "commit-tree", f"{first}^{{tree}}", "-p", first, "-p", second,
                      "-m", f"retain {first} tree").strip().decode()
            git(repo, "branch", f"cross-{first}", oid)
        return repo

    if name == "subtree-marker-paths":
        write(repo, "a", b"only base and side\n")
        write(repo, "café", b"shared root file\n")
        write(repo, "dir/b", b"second file\n")
        lines = b"zero\none\ntwo\nthree\nfour\nfive\nsix\n"
        write(repo, "dir/c", lines)
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "base")
        git(repo, "branch", "base")
        for branch, replacement in (("side", b"theirs"), ("main", b"ours")):
            if branch == "side":
                git(repo, "switch", "-qc", branch, "base")
            else:
                git(repo, "switch", "-q", branch)
                git(repo, "rm", "a")
            if branch == "side":
                write(repo, "a", b"changed on side\n")
            write(repo, "café", replacement + b"\n")
            git(repo, "mv", "dir", "moved")
            write(repo, "moved/c", lines.replace(b"three", replacement))
            git(repo, "commit", "-qam", branch)
        return repo

    if name == "subtree-empty-revert":
        write(repo, "keep", b"a file outside the subtree\n")
        write(repo, "dir/a", b"first subtree file\n")
        write(repo, "dir/b", b"second subtree file\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "initial tree")
        git(repo, "branch", "base")
        return repo

    if name in ("directory-renamed-two-ways", "directory-renames-tied-votes"):
        phrases = b"first\nsecond\nbase\nfourth\nfifth\nsixth\n"
        write(repo, "source/a", phrases)
        write(repo, "source/b", b"another tracked file\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "sources")
        git(repo, "branch", "base")
        for branch, destination in (("side", "right"), ("main", "left")):
            if branch == "side":
                git(repo, "switch", "-qc", branch)
            else:
                git(repo, "switch", "-q", branch)
            git(repo, "mv", "source", destination)
            write(repo, f"{destination}/a", phrases.replace(b"base", branch.encode()))
            if name == "directory-renames-tied-votes" and branch == "side":
                (repo / "left").mkdir()
                git(repo, "mv", "right/b", "left/b")
            git(repo, "commit", "-qam", f"rename to {destination}")
        return repo

    if name == "subtree-directory-split":
        for name in ("b", "c"):
            content = "".join(f"{name}{line}\n" for line in range(10))
            write(repo, f"dir/{name}", content.encode())
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "base")
        git(repo, "branch", "base")
        git(repo, "switch", "-qc", "side")
        for name in ("b", "c"):
            path = f"dir/{name}"
            original = (repo / path).read_bytes()
            write(repo, path, original.replace(f"{name}3".encode(), b"side"))
        write(repo, ".gitattributes", b"* merge=custom\n")
        write(repo, "a", b"anchor\n")
        write(repo, "café", b"second anchor\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "shared edit")
        git(repo, "switch", "-q", "main")
        git(repo, "cherry-pick", "side")
        git(repo, "mv", "dir", "moved")
        git(repo, "commit", "-qm", "rename directory")
        return repo

    paths = ("a file", "sub/café", "sub/tab\tname", "-option")
    for path in paths:
        write(repo, path, b"base\n")
    git(repo, "add", "--all")
    if name == "octopus-fallback-crlf":
        write(repo, ".gitattributes", b'"a file" text eol=crlf\n')
        git(repo, "add", ".gitattributes")
    git(repo, "commit", "-qm", "ancestor")
    git(repo, "branch", "base")
    if name in ("legacy-merge-eol", "legacy-one-file-eol"):
        data = b"one\ntwo\nthree\nfour\nfive\nsix\n"
        write(repo, ".gitattributes", b"notes text eol=crlf\n")
        write(repo, "notes", data)
        git(repo, "-c", "core.safecrlf=false", "add", ".gitattributes", "notes")
        git(repo, "commit", "-qm", "text base")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-qc", "side")
        write(repo, "notes", data.replace(b"two", b"their second").replace(b"\n", b"\r\n"))
        git(repo, "commit", "-qam", "side text")
        git(repo, "switch", "-q", "main")
        write(repo, "notes", data.replace(b"five", b"our fifth").replace(b"\n", b"\r\n"))
        git(repo, "commit", "-qam", "main text")
        if name == "legacy-one-file-eol":
            git(repo, "update-index", "--force-remove", "notes")
            records = [
                b"100644 %s %d\tnotes\n" % (git(repo, "rev-parse", f"{ref}:notes").strip(), stage)
                for stage, ref in enumerate(("base", "main", "side"), 1)
            ]
            status, _, stderr = run(["git", "update-index", "--index-info"], repo, b"".join(records))
            if status:
                raise RuntimeError(f"could not install one-file fixture stages: {stderr!r}")
        return repo

    if name.startswith("renormalize-stage-"):
        modes = {
            "ours-delete": ("binary", None, "binary"),
            "theirs-delete": ("binary", "binary", None),
            "both-delete": ("binary", None, None),
            "ours-add": (None, "binary", None),
            "theirs-add": (None, None, "binary"),
        }
        values = modes[name.removeprefix("renormalize-stage-")]
        contents = (b"start\nbase\nend\n", b"start\nours\nend\n", b"theirs\nbase\nend\n")
        for branch, driver, data in zip(("base", "main", "side"), values, contents):
            if branch == "side":
                git(repo, "switch", "-qc", "side", "base")
            if driver:
                write(repo, ".gitattributes", f"* merge={driver}\n".encode())
            else:
                (repo / ".gitattributes").unlink(missing_ok=True)
            write(repo, "file", data)
            git(repo, "add", "--all")
            git(repo, "commit", "-qm", branch)
            if branch == "base":
                git(repo, "branch", "-f", "base")
        git(repo, "switch", "-q", "main")
        return repo

    if name in ("renormalize-attributes-modified", "renormalize-attributes-added"):
        for driver in ("base", "ours", "theirs"):
            git(repo, "config", f"merge.{driver}.driver", f"echo {driver} %P >&2; cp %B %A")
        if name == "renormalize-attributes-modified":
            write(repo, ".gitattributes", b"* merge=base\n")
        write(repo, "note", b"base\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "attribute ancestor")
        git(repo, "switch", "-qc", "side")
        write(repo, ".gitattributes", b"* merge=theirs\n")
        write(repo, "note", b"theirs\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "incoming attrs")
        git(repo, "switch", "-q", "main")
        write(repo, ".gitattributes", b"* merge=ours\n")
        write(repo, "note", b"ours\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "local attrs")
        return repo
    if name == "untracked-modify-delete":
        write(repo, "shared note", b"base text\n")
        git(repo, "add", "shared note")
        git(repo, "commit", "-qm", "modify/delete base")
        git(repo, "switch", "-qc", "side")
        write(repo, "shared note", b"incoming edit\n")
        git(repo, "commit", "-qam", "edit")
        git(repo, "switch", "-q", "main")
        git(repo, "rm", "shared note")
        git(repo, "commit", "-qm", "delete")
        write(repo, "shared note", b"untracked original\n")
        write(repo, "shared note~side", b"untracked sibling\n")
        return repo
    if name == "legacy-add-add":
        git(repo, "config", "merge.take.driver", "cp %B %A")
        git(repo, "switch", "-qc", "side")
        write(repo, "shared note", b"incoming\n")
        git(repo, "add", "shared note")
        git(repo, "commit", "-qm", "incoming addition")
        git(repo, "switch", "-q", "main")
        write(repo, "shared note", b"local\n")
        git(repo, "add", "shared note")
        git(repo, "commit", "-qm", "local addition")
        return repo
    if name.startswith("rename-limit-"):
        data = b"".join(f"line {i}\n".encode() for i in range(20))
        write(repo, "source", data)
        git(repo, "add", "source")
        git(repo, "commit", "-qm", "rename limit ancestor")
        git(repo, "switch", "-qc", "side")
        git(repo, "mv", "source", "destination")
        write(repo, "destination", data.replace(b"line 5\n", b"side\n"))
        write(repo, "decoy", b"unrelated\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "edit and rename")
        git(repo, "switch", "-q", "main")
        if name == "rename-limit-needed":
            write(repo, "source", data.replace(b"line 10\n", b"main\n"))
        elif name == "rename-limit-shared-add":
            write(repo, "decoy", b"unrelated\n")
        elif name == "rename-limit-destination-collision":
            write(repo, "destination", b"a second addition\n")
        write(repo, "main-only", b"main\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "other head")
        return repo
    if name in ("shared-exact-destination", "split-destination-edited"):
        write(repo, "note", b"common content\n")
        git(repo, "add", "note")
        git(repo, "commit", "-qm", "rename ancestor")
        git(repo, "switch", "-qc", "side")
        git(repo, "mv", "note", "target")
        write(repo, "child/note", b"common content\n")
        if name == "split-destination-edited":
            write(repo, "target", b"independent addition\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "split destination")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "note", "target")
        git(repo, "commit", "-qm", "local rename")
        return repo
    if name == "same-rename-destination":
        lines = [f"line {i}\n".encode() for i in range(20)]
        write(repo, "source", b"".join(lines))
        git(repo, "add", "source")
        git(repo, "commit", "-qm", "source")
        git(repo, "switch", "-qc", "side")
        git(repo, "mv", "source", "same")
        write(repo, "same", b"".join(lines[:4] + [b"side\n"] + lines[5:]))
        git(repo, "commit", "-qam", "rename with edit")
        renamed = (repo / "same").read_bytes()
        git(repo, "switch", "-q", "main")
        write(repo, "source", b"".join(lines[:4] + [b"ours\n"] + lines[5:]))
        write(repo, "same", renamed)
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "edit source and add destination")
        return repo

    if name == "subtree-with-shared-directory":
        for path in ("root", "spare", "dir/b", "dir/c"):
            write(repo, path, (path + "\n").encode())
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "subtree base")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-qc", "side")
        (repo / "other").mkdir()
        git(repo, "mv", "root", "other/root")
        git(repo, "mv", "spare", "replacement")
        write(repo, "dir/b", b"side edit\n")
        git(repo, "commit", "-qam", "move roots and edit directory")
        git(repo, "switch", "-q", "main")
        write(repo, "spare", b"spare\nmain edit\n")
        git(repo, "commit", "-qam", "edit root")
        return repo

    if name == "split-rename-with-edit":
        source = b"".join(f"line {i}\n".encode() for i in range(20))
        write(repo, "source", source)
        git(repo, "add", "source")
        git(repo, "commit", "-qm", "source")
        git(repo, "switch", "-qc", "side")
        git(repo, "mv", "source", "right")
        write(repo, "right", source.replace(b"line 5\n", b"side edit\n"))
        git(repo, "commit", "-qam", "side rename")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "source", "left")
        git(repo, "commit", "-qm", "main rename")
        return repo

    if name == "two-source-renames-edited":
        for path in ("first", "second"):
            write(repo, path, "".join(f"{path} {line}\n" for line in range(12)).encode())
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "sources")
        git(repo, "switch", "-qc", "side")
        git(repo, "mv", "second", "shared")
        write(repo, "first", (repo / "first").read_bytes().replace(b"first 4", b"ours from side"))
        git(repo, "commit", "-qam", "move second and edit first")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "first", "shared")
        write(repo, "shared", (repo / "shared").read_bytes().replace(b"first 4", b"ours from main"))
        git(repo, "commit", "-qam", "move and edit first")
        return repo

    if name in ("two-source-renames", "two-source-renames-unmerged"):
        write(repo, "first", b"first source\n")
        write(repo, "second", b"second source\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "sources")
        git(repo, "branch", "-f", "base")
        git(repo, "switch", "-qc", "side")
        git(repo, "rm", "-q", "first")
        git(repo, "mv", "second", "shared")
        git(repo, "commit", "-qm", "remove first and move second")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "first", "shared")
        git(repo, "rm", "-q", "second")
        git(repo, "commit", "-qm", "move first and remove second")
        if name == "two-source-renames-unmerged":
            git(repo, "merge", "--no-edit", "side", allow=(1,))
        return repo

    if name == "rename-limit-relevant-source":
        for source in ("unchanged-one", "unchanged-two", "edited"):
            write(repo, source, (source + " original content\n").encode() * 8)
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "candidate sources")
        git(repo, "branch", "-f", "base")
        git(repo, "switch", "-qc", "side")
        write(repo, "edited", b"another change\n")
        git(repo, "commit", "-qam", "change the relevant source")
        git(repo, "switch", "-q", "main")
        git(repo, "rm", "unchanged-one", "unchanged-two", "edited")
        write(repo, "unrelated", b"unrelated addition\n" * 8)
        git(repo, "add", "unrelated")
        git(repo, "commit", "-qm", "delete sources and add a file")
        return repo

    if name == "one-sided-renames":
        for i in range(3):
            write(repo, f"old-{i}", b"initial line\n" * 8 + str(i).encode() + b"\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "old files")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-q", "-C", "side", "base")
        for i in range(3):
            git(repo, "rm", f"old-{i}")
            write(repo, f"new-{i}", b"unrelated content\n" * 8 + str(i).encode() + b"\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "new files")
        git(repo, "switch", "-q", "main")
        return repo

    if name == "aligned-directory-renames":
        for path in ("original/anchor", "other/source"):
            data = b"".join(f"{path} line {i}\n".encode() for i in range(15))
            write(repo, path, data)
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "rename sources")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-q", "-C", "side", "base")
        git(repo, "mv", "other/source", "original/file")
        git(repo, "commit", "-qm", "rename file")
        git(repo, "switch", "-q", "main")
        (repo / "moved").mkdir()
        git(repo, "mv", "original/anchor", "moved/anchor")
        git(repo, "mv", "other/source", "moved/file")
        git(repo, "commit", "-qm", "rename directory and file")
        return repo

    if name == "rename-add-collision":
        data = b"one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten\n"
        write(repo, "old", data)
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "rename source")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-q", "-C", "side", "base")
        write(repo, "old", data.replace(b"five\n", b"their fifth\n"))
        write(repo, "dest", b"independent addition\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "modify and add")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "old", "dest")
        write(repo, "dest", data.replace(b"five\n", b"our fifth\n"))
        git(repo, "commit", "-qam", "rename and modify")
        return repo

    if name in ("am-renamed-preimage", "recursive-renamed-preimage", "staged-rename"):
        data = b"".join(f"line {i}\n".encode() for i in range(20))
        write(repo, "source", data)
        git(repo, "add", "source")
        git(repo, "commit", "-qm", "archive base")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-qc", "side")
        write(repo, "source", data.replace(b"line 5\n", b"edited\n"))
        git(repo, "commit", "-qam", "side edit")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "source", "moved")
        if name == "recursive-renamed-preimage":
            write(repo, "moved", data.replace(b"line 12\n", b"another edit\n"))
            git(repo, "add", "moved")
        git(repo, "commit", "-qm", "move original")
        if name == "staged-rename":
            git(repo, "switch", "-qc", "third", "base")
            write(repo, "extra", b"a third head\n")
            git(repo, "add", "extra")
            git(repo, "commit", "-qm", "third head")
            git(repo, "switch", "-q", "main")
            git(repo, "mv", "moved", "rename")
            write(repo, "rename", data.replace(b"line 5\n", b"staged edit\n"))
            git(repo, "add", "rename")
        return repo

    if name == "dirty-rename-destination":
        path = repo / "old"
        text = b"".join(f"line {index}\n".encode() for index in range(20))
        write(repo, "old", text)
        git(repo, "add", "old")
        git(repo, "commit", "-qm", "tracked source")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-qc", "side")
        path.write_bytes(text.replace(b"line 6\n", b"theirs\n"))
        git(repo, "commit", "-qam", "edit source")
        git(repo, "switch", "-q", "main")
        git(repo, "mv", "old", "new")
        git(repo, "commit", "-qm", "move source")
        write(repo, "new", text.replace(b"line 12\n", b"local\n"))
        return repo

    if name == "am-fallback-cwd":
        lines = [f"line {i}\n".encode() for i in range(20)]
        write(repo, "original/file", b"".join(lines))
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "patch base")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-qc", "side")
        write(repo, "original/file", b"".join(lines[:4] + [b"side\n"] + lines[5:]))
        git(repo, "commit", "-qam", "side edit")
        (repo / "destination").mkdir()
        git(repo, "mv", "original/file", "destination/file")
        git(repo, "commit", "-qm", "move file")
        git(repo, "switch", "-q", "main")
        write(repo, "original/file", b"".join(lines[:1] + [b"ours\n"] + lines[2:]))
        git(repo, "commit", "-qam", "nearby main edit")
        return repo

    if name == "am-resolve-undo":
        path = "sub/café"
        data = b"".join(f"line {i}\n".encode() for i in range(20))
        write(repo, path, data)
        git(repo, "add", path)
        git(repo, "commit", "-qm", "base contents")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-q", "-C", "side", "base")
        write(repo, path, data.replace(b"line 1\n", b"incoming\n"))
        git(repo, "commit", "-qam", "side")
        git(repo, "switch", "-q", "main")
        write(repo, path, data.replace(b"line 3\n", b"local\n"))
        git(repo, "commit", "-qam", "main")
        return repo

    if name in ("rebase-attribute-warnings", "rebase-clean-stat-attributes"):
        write(repo, ".gitattributes", b"f base\n")
        write(repo, "retained", b"unchanged\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "base attributes")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-q", "-C", "side", "base")
        write(repo, ".gitattributes", b"f side\n")
        git(repo, "commit", "-qam", "invalid(side)")
        git(repo, "switch", "-q", "main")
        write(repo, ".gitattributes", b"f main\nattrs/* text eol=crlf\n")
        write(repo, "attrs/new", b"new file\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "invalid(main)")
        if name == "rebase-attribute-warnings":
            stamp = int(time.time()) + 3600
            os.utime(repo / "retained", (stamp, stamp))
        else:
            for path in repo.rglob("*"):
                if ".git" not in path.relative_to(repo).parts and path.is_file():
                    os.utime(path, (1700000000, 1700000000))
        return repo

    if name == "conflicted-checkout-attrs":
        write(repo, ".gitattributes", b"f base\n")
        git(repo, "add", ".gitattributes")
        git(repo, "commit", "-qm", "base attributes")
        git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-q", "-C", "side", "base")
        write(repo, ".gitattributes", b"f side\nattrs/* text eol=crlf\n")
        write(repo, "attrs/new", b"new file\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "side")
        git(repo, "switch", "-q", "main")
        write(repo, ".gitattributes", b"f main\n")
        git(repo, "commit", "-qam", "main")
        return repo

    if name.startswith("recursive-attrs-"):
        change = name.removeprefix("recursive-attrs-")
        if change != "add":
            write(repo, ".gitattributes", b"* merge=binary\n")
            git(repo, "add", ".gitattributes")
            git(repo, "commit", "-qm", "base attributes")
            git(repo, "branch", "-f", "base", "HEAD")
        git(repo, "switch", "-q", "-C", "side", "base")
        if change == "rename":
            git(repo, "mv", ".gitattributes", "renamed attributes")
        elif change == "delete":
            git(repo, "rm", ".gitattributes")
        elif change in ("add", "replace"):
            rule = b"* merge=binary\n" if change == "add" else b"* merge=text\n"
            write(repo, ".gitattributes", rule)
        write(repo, "added", b"incoming\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "side")
        git(repo, "switch", "-q", "main")
        write(repo, "added", b"local\n")
        git(repo, "add", "added")
        git(repo, "commit", "-qm", "main")
        return repo

    if name == "matching-renames":
        for branch in ("side", "main"):
            git(repo, "switch", "-q", "-C", branch, "base")
            for path in ("a file", "-option"):
                write(repo, path, b"one\ntwo\nthree\nfour\nfive\nsix\n")
            git(repo, "add", "--all")
            git(repo, "commit", "-qm", "grow files")
            git(repo, "mv", "--", "a file", "moved file")
            write(repo, "moved file", b"one\ntwo\nthree\nFOUR\nfive\nsix\n")
            git(repo, "add", "--all")
            git(repo, "commit", "-qm", branch)
        git(repo, "branch", "-f", "base", "main^")
        return repo

    for branch, paths_to_change in (
        ("side", paths), ("clean", ("extra",)), ("main", paths)
    ):
        git(repo, "switch", "-q", "-C", branch, "base")
        for path in paths_to_change:
            if name == "octopus-symlink" and branch != "clean":
                (repo / path).unlink()
                (repo / path).symlink_to(branch)
            else:
                write(repo, path, branch.encode() + b"\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", branch)

    if name.startswith("empty-continue-"):
        state = "CHERRY_PICK_HEAD" if name.endswith("-pick") else "REVERT_HEAD"
        write(repo, f".git/{state}", git(repo, "rev-parse", "side"))
        write(repo, ".git/MERGE_MSG", b"pending change\n")

    if name.startswith("rebase-stale-merge-"):
        write(repo, ".git/MERGE_HEAD", git(repo, "rev-parse", "side"))
        if name.endswith("-dirty"):
            write(repo, "a file", b"local\n")

    if name.startswith("refusal-state-"):
        states = name.removeprefix("refusal-state-").split("-")
        if "unmerged" in states:
            git(repo, "merge", "--no-edit", "side", allow=(1,))
            (repo / ".git" / "MERGE_HEAD").unlink()
        for state, filename in (("mergehead", "MERGE_HEAD"), ("pickhead", "CHERRY_PICK_HEAD")):
            if state in states:
                write(repo, f".git/{filename}", git(repo, "rev-parse", "side"))

    if name == "unrelated":
        git(repo, "switch", "-q", "--orphan", "orphan")
        write(repo, "independent", b"independent history\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "orphan")
        git(repo, "switch", "-q", "main")
    if name == "dirty-delete":
        git(repo, "switch", "-q", "-c", "delete", "base")
        git(repo, "rm", "--", "a file")
        write(repo, "extra", b"extra content\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "delete a file")
        git(repo, "switch", "-q", "main")
        write(repo, "a file", b"local\n")
    if name == "octopus-ff-dirty":
        git(repo, "reset", "--hard", "base")
        write(repo, "a file", b"unstaged text\n")
    if name == "octopus-fallback-dirty":
        write(repo, "a file", b"local whitespace \n")
    if name == "dirty":
        write(repo, "a file", b"local\n")
    if name == "untracked":
        write(repo, "extra", b"local\n")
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
    if name.startswith("am-"):
        driver_patch = git(repo, "format-patch", "--stdout", "base..side")
        write(repo, "mail/patch", driver_patch)
        if name == "am-session":
            status, _, diagnostic = run(["git", "am", "-3"], repo, driver_patch)
            if status != 128:
                raise RuntimeError(f"creating the am session exited {status}: {diagnostic[:100]!r}")
    if name == "cherry-in-progress":
        git(repo, "cherry-pick", "side", allow=(1,))
        git(repo, "checkout", "--ours", "--", *paths)
        git(repo, "add", "--all")
    if name in ("merged", "remerge-malformed-attrs"):
        git(repo, "merge", "--no-edit", "side", allow=(1,))
        for path in paths:
            write(repo, path, b"resolution\n")
        git(repo, "add", "--all")
        git(repo, "commit", "-qm", "resolved merge")
    if name == "merged-delete":
        git(repo, "switch", "-q", "-c", "delete", "base")
        git(repo, "rm", "--", "a file")
        git(repo, "commit", "-qm", "delete one file")
        git(repo, "switch", "-q", "main")
        git(repo, "merge", "--no-edit", "delete", allow=(1,))
        git(repo, "add", "--", "a file")
        git(repo, "commit", "-qm", "keep the modified file")
    if name == "remerge-malformed-attrs":
        write(repo, ".gitattributes", b"* (invalid)\n")
        write(repo, "sub/.gitattributes", b"* (nested)\n")
    if name in ("conflict", "resolved"):
        git(repo, "config", "rerere.enabled", "true")
        git(repo, "merge", "--no-edit", "side", allow=(1,))
        write(repo, "merge-helper", b"#!/bin/sh\nprintf '<%s>\\n' \"$4\"\n"
                                    b"case \"$4\" in 'a file') exit 1;; esac\n")
        (repo / "merge-helper").chmod(0o700)
    if name == "resolved":
        for path in paths:
            write(repo, path, b"resolved\n")
        git(repo, "rerere")
    if name == "fast-forward-squash-state":
        write(repo, ".git/MERGE_MSG", b"a previous operation\n")
        write(repo, ".git/MERGE_RR", b"")
    return repo


def snapshot(repo, linked):
    """Use logical index entries and flags, ignoring the index stat cache."""
    result = {
        "<index-stages>": git(repo, "ls-files", "--stage", "--resolve-undo", "-z"),
        "<index-flags>": git(repo, "ls-files", "-v", "-z"),
    }
    if linked:
        result["<linked-index-stages>"] = git(repo / "linked", "ls-files", "--stage", "--resolve-undo", "-z")
        result["<linked-index-flags>"] = git(repo / "linked", "ls-files", "-v", "-z")
    for path in sorted(repo.rglob("*")):
        relative = path.relative_to(repo).as_posix()
        if relative in (".git/index", "index", ".git/worktrees/linked/index"):
            continue
        mode = stat.S_IMODE(path.lstat().st_mode)
        if path.is_symlink():
            result[relative] = ("link", os.readlink(path))
        elif path.is_dir():
            result[relative] = ("dir", mode)
        elif path.is_file():
            if relative == ".git/rebase-apply/patch-merge-index":
                alternate = dict(ENV, GIT_INDEX_FILE=str(path))
                entries = run(["git", "ls-files", "--stage", "--resolve-undo", "-z"], repo, env=alternate)
                flags = run(["git", "ls-files", "-v", "-z"], repo, env=alternate)
                result[relative] = ("index", mode, entries, flags)
                continue
            data = path.read_bytes()
            if linked and relative in ("linked/.git", ".git/worktrees/linked/gitdir"):
                data = data.replace(os.fsencode(repo), b"<repo>")
            # Git picks random names for its temporary files.
            data = re.sub(rb"\.merge_file_\w{6}", b".merge_file_XXXXXX", data)
            result[relative] = ("file", mode, data)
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


MERGE_OPTIONS = (
    (), ("-n",), ("--stat",), ("--no-stat",), ("--summary",), ("--no-summary",),
    ("--log",), ("--no-log",), ("--log=1",), ("--squash",), ("--no-squash",),
    ("--commit",), ("--no-commit",), ("-e",), ("--no-edit",),
    ("--cleanup", "verbatim"), ("--cleanup=scissors",), ("--ff",), ("--no-ff",), ("--ff-only",),
    ("--rerere-autoupdate",), ("--no-rerere-autoupdate",), ("--verify-signatures",),
    ("--no-verify-signatures",), ("-m", "message"), ("--no-message",),
    ("-F", "a file"), ("-F", "missing/output"), ("--into-name", "dest"),
    ("--no-into-name",), ("-v",), ("--no-verbose",), ("-q",), ("--no-quiet",),
    ("--allow-unrelated-histories",), ("--no-allow-unrelated-histories",),
    ("--autostash",), ("--no-autostash",), ("--verify",), ("--no-verify",),
    ("--st",), ("--no-s",), ("--unknown",), ("--help-all",), ("-h",), ("--",),
)
MERGE_STRATEGIES = (
    ("-s", "ort"), ("-s", "recursive"), ("-s", "resolve"), ("-s", "octopus"),
    ("-s", "ours"), ("-s", "subtree"), ("-s", "resolve", "-s", "ort"),
    ("-s", "octopus", "-s", "ours"), ("-s", "unknown"), ("--no-strategy",),
    ("-X", "ours"), ("-X", "theirs"), ("-X", "renormalize"), ("-X", "no-renormalize"),
    ("-X", "subtree"), ("-X", "subtree=sub"), ("-X", "find-renames"),
    ("-X", "find-renames=45"), ("-X", "rename-threshold=80"), ("-X", "no-renames"),
    ("-X", "diff-algorithm=myers"), ("-X", "diff-algorithm=histogram"),
    ("-X", "patience"), ("-X", "histogram"), ("-X", "ignore-space-change"),
    ("-X", "ignore-all-space"), ("-X", "ignore-space-at-eol"), ("-X", "ignore-cr-at-eol"),
    ("-X", "unknown"), ("--no-strategy-option",),
)
MERGE_CONFIG = (
    ("merge.renormalize", "true"), ("merge.renames", "false"), ("merge.renames", "copies"),
    ("merge.renameLimit", "1"), ("merge.directoryRenames", "false"),
    ("merge.directoryRenames", "true"), ("merge.directoryRenames", "conflict"),
    ("merge.conflictStyle", "merge"), ("merge.conflictStyle", "diff3"),
    ("merge.conflictStyle", "zdiff3"), ("merge.stat", "false"), ("merge.log", "4"),
    ("merge.ff", "only"), ("merge.verbosity", "5"), ("merge.branchdesc", "true"),
    ("merge.suppressDest", "main"), ("branch.main.mergeOptions", "-X theirs"),
)


MERGE_TREE_OPTIONS = (
    (), ("--write-tree",), ("--write",), ("--trivial-merge",), ("--trivial",),
    ("--write-tree", "--trivial-merge"), ("--messages",), ("--no-messages",),
    ("--messages", "--name-only"), ("--name-only",), ("-z",), ("-z", "--messages"),
    ("-z", "--name-only"), ("--allow-unrelated-histories",),
    ("--no-allow-unrelated-histories",), ("--merge-base", "base"), ("--merge-base=base",),
    ("--merge-base=base^{tree}",), ("--merge-base=unknown",),
    ("--merge-base=base", "--no-merge-base"), ("--merge-base",),
    ("-X", "ours"), ("-Xtheirs",), ("--strategy-option=renormalize",),
    ("--strategy-option", "subtree=sub"), ("-X", "find-renames=100"), ("-X", "no-renames"),
    ("-X", "histogram"), ("-X", "ignore-space-change"), ("-X", "unknown"),
    ("-Xours", "--no-strategy-option"), ("--strategy-option",),
    ("--m",), ("--no-m",), ("--unknown",), ("-h",), ("--help-all",), ("--",),
)
MERGE_TREE_INPUTS = (
    b"", b"main side\n", b"main clean\nmain side\n", b"main clean",
    b"main  side\n", b"main\tside\n", b"base -- main side\n",
    b"main side\ninvalid\n", b"missing side\n", b"main side extra\n", b"\n"
)
REPLAY_OPERANDS = (
    (), ("main",), ("base..side",), ("base..side", "base..clean"), ("base..side", "^side"),
    ("base...clean",), ("--not", "side",), ("--all",), ("base..clean", "--", "extra"),
    ("base..clean", "--", "sub",), ("--",), ("--", "side"), ("unknown",),
)
REPLAY_OPTIONS = (
    (), ("--onto", "main"), ("--onto=main",), ("--ont", "main"), ("--onto",),
    ("--onto=unknown",), ("--onto=main", "--no-onto"), ("--no-onto",),
    ("--advance", "main"), ("--advance=refs/heads/main",), ("--adv", "main"),
    ("--advance", "main^"), ("--advance", "unknown"), ("--advance=main", "--no-advance"),
    ("--advance",), ("--onto=main", "--advance=main"), ("--contained", "--onto=main"),
    ("--contained", "--advance=main"), ("--contained",), ("--no-contained", "--onto=main"),
    ("--con", "--onto=main"), ("--unknown",), ("-h",), ("--help-all",),
)


def cases():
    for change in ("rename", "delete", "replace", "add", "keep"):
        fixture = f"recursive-attrs-{change}"
        yield Case(f"{fixture}-legacy", fixture,
                   ("merge-recursive-ours", "base", "--", "HEAD", "side"))
        yield Case(f"{fixture}-ort", fixture, ("merge", "side"))
    yield Case("merge-stash-before-strategy", "dirty",
               ("merge", "--autostash", "-s", "octopus", "-s", "ours", "side"))
    yield Case("rebase-invalid-conflict-attrs", "rebase-attribute-warnings",
               ("rebase", "side"),
               (("update-index", "--refresh"), ("config", "rerere.enabled", "true")))
    for case, args in (
        ("conflict", ("side",)),
        ("bad-option", ("-X", "bogus", "side")),
        ("up-to-date", ("HEAD",)),
        ("dirty", ("side",)),
    ):
        yield Case(f"rebase-previous-merge-state-{case}", f"rebase-stale-merge-{case}",
                   ("rebase", *args))
    for condition, fixture_name in (("racy", "rebase-attribute-warnings"),
                                    ("clean", "rebase-clean-stat-attributes")):
        yield Case(f"revert-invalid-conflict-attrs-{condition}", fixture_name,
                   ("revert", "--no-edit", "side"),
                   (("update-index", "--refresh"), ("config", "rerere.enabled", "true")))
    yield Case("rebase-invalid-conflict-attrs-clean-stat", "rebase-clean-stat-attributes",
               ("rebase", "side"),
               (("update-index", "--refresh"), ("config", "rerere.enabled", "true")))
    yield Case("merge-conflicted-checkout-attrs", "conflicted-checkout-attrs",
               ("merge", "side"))
    for setting in ("merge.renames", "diff.renames"):
        yield Case(f"recursive-delete-without-{setting}", "dirty-delete",
                   ("merge-recursive", "base", "--", "HEAD", "delete"),
                   (("reset", "-q", "--hard", "base"),
                    ("commit", "--allow-empty", "-qm", "diverge"),
                    ("config", setting, "false")))
    yield Case("merge-resolve-refuse-dirty", "dirty",
               ("merge-resolve", "base", "--", "HEAD", "side"))
    yield Case("recursive-skips-identical-rename-destination", "shared-exact-destination",
               ("-c", "merge.verbosity=5", "merge", "-s", "recursive", "--no-edit", "side"))
    for fixture_name, strategy in (("shared-exact-destination", "ort"),
                                    ("shared-exact-destination", "recursive"),
                                    ("split-destination-edited", "recursive")):
        yield Case(f"rename-{fixture_name}-{strategy}", fixture_name,
                   ("merge", "-s", strategy, "--no-edit", "side"))
    yield Case("rename-limit-only-relevant-source-counts", "rename-limit-relevant-source",
               ("-c", "merge.renameLimit=1", "cherry-pick", "-Xtheirs", "side"))
    for relevance in ("needed", "unneeded", "shared-add", "destination-collision"):
        yield Case(f"merge-rename-limit-{relevance}", f"rename-limit-{relevance}",
                   ("-c", "merge.renameLimit=1", "merge", "--no-edit", "side"))
    for head in ("base", "side"):
        yield Case(f"one-sided-rename-limit-{head}", "one-sided-renames",
                   ("-c", "merge.renameLimit=1", "merge-tree", "--merge-base=base", head, "side"))
    for setting, tip in product(("conflict", "true", "false"), ("main", "side")):
        other = "side" if tip == "main" else "main"
        yield Case(f"aligned-directory-renames-{setting}-{tip}", "aligned-directory-renames",
                   ("merge", "--no-edit", other),
                   (("switch", "-q", tip), ("config", "merge.directoryRenames", setting)))
    for shape, tip in product(("add", "delete"), ("main", "side")):
        setup = ()
        if shape == "delete":
            setup = (("switch", "-q", "side"), ("rm", "old"),
                     ("commit", "-qm", "delete original file"))
        other = "side" if tip == "main" else "main"
        yield Case(f"recursive-rename-{shape}-collision-{tip}", "rename-add-collision",
                   ("merge-recursive", "base", "--", "HEAD", other),
                   (*setup, ("switch", "-q", tip)))
    yield Case("tree-rename-add-collision", "rename-add-collision",
               ("merge-tree", "--write-tree", "--merge-base", "base", "main", "side"))
    for helper in ("merge-recursive", "merge-subtree"):
        yield Case(f"{helper}-matching-renames", "matching-renames",
                   (helper, "base", "--", "HEAD", "side"))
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


    for index, options in enumerate(MERGE_OPTIONS, 1):
        yield Case(f"merge-option-{index:02d}", "normal", ("merge", *options, "clean"))
    for index, options in enumerate(MERGE_STRATEGIES, 1):
        yield Case(f"merge-strategy-{index:02d}", "normal", ("merge", *options, "side"))
    for index, (key, value) in enumerate(MERGE_CONFIG, 1):
        yield Case(f"merge-config-{index:02d}", "normal", ("merge", "side"),
                   (("config", key, value),))
    for state, options in product(("normal", "conflict", "resolved"),
                                   (("--abort",), ("--quit",), ("--continue",), ("--abort", "side"))):
        token = options[0][2:] + ("-arg" if len(options) > 1 else "")
        yield Case(f"merge-control-{state}-{token}", state, ("merge", *options))
    for first, second in (("resolve", "ort"), ("ort", "resolve"), ("recursive", "ort")):
        yield Case(f"staged-strategy-refusal-{first}-{second}", "dirty",
                   ("merge", "-s", first, "-s", second, "--no-edit", "side"),
                   (("add", "--", "a file"),))
    for origin in ("modified", "added"):
        for enabled in ("true", "false"):
            yield Case(f"merge-tree-renormalize-attrs-{origin}-{enabled}", f"renormalize-attributes-{origin}",
                       ("-c", f"merge.renormalize={enabled}", "merge-tree", "main", "side"))
    for name, options in (
        ("ort", ("merge", "-s", "ort", "side")),
        ("recursive", ("merge", "-s", "recursive", "side")),
        ("recursive-theirs", ("merge-recursive-theirs", "--", "HEAD", "side")),
    ):
        yield Case(f"untracked-modify-delete-{name}", "untracked-modify-delete", options)
    yield Case("log-remerge-attribute-diagnostics", "remerge-malformed-attrs",
               ("log", "--remerge-diff", "-1"))
    yield Case("squash-fast-forward-clears-state", "fast-forward-squash-state",
               ("merge", "--squash", "--no-commit", "clean"))
    for target, option in product(("side", "clean"), ((), ("-q",), ("--no-commit",), ("--squash",))):
        mode = option[0].strip("-") if option else "default"
        yield Case(f"merge-octopus-single-{target}-{mode}", "normal",
                   ("merge", "-s", "octopus", *option, target))
    yield Case("merge-octopus-unrelated-fallback", "unrelated",
               ("merge", "-s", "octopus", "-s", "ours", "--allow-unrelated-histories", "side", "orphan"))
    yield Case("merge-octopus-quiet-fallback", "normal",
               ("merge", "-s", "octopus", "-s", "ours", "-q", "--no-commit", "side"))
    yield Case("merge-message-stdin-name", "normal", ("merge", "-F", "-", "clean"),
               stdin=b"message from stdin\n")
    yield Case("merge-verify-current", "normal", ("merge", "--verify-signatures", "main"))
    yield Case("merge-verify-multiple", "normal", ("merge", "--verify-signatures", "clean", "side"))
    yield Case("merge-verify-configured", "normal", ("merge", "--no-verify-signatures", "clean"),
               (("config", "merge.verifySignatures", "true"),))
    yield Case("merge-cherry-in-progress", "cherry-in-progress", ("merge", "HEAD", "HEAD"))
    yield Case("merge-cherry-in-progress-no-advice", "cherry-in-progress",
               ("-c", "advice.resolveConflict=false", "merge", "HEAD", "HEAD"))
    yield Case("merge-refuse-dirty-delete", "dirty-delete",
               ("merge", "-s", "recursive", "delete"))
    for strategy in ("ort", "recursive"):
        yield Case(f"split-rename-renormalize-{strategy}", "split-rename-with-edit",
                   ("merge", "-s", strategy, "-Xrenormalize", "--no-edit", "side"))
    yield Case("merge-keeps-identical-rename-destination", "same-rename-destination",
               ("merge", "--no-edit", "side"))
    yield Case("tree-subtree-scores-shared-directory", "subtree-with-shared-directory",
               ("merge-tree", "-Xsubtree=dir", "--merge-base=base", "main", "side"))
    for option in ("--commit", "--no-commit", "--squash"):
        yield Case(f"resolve-staged-refusal-{option[2:]}", "dirty",
                   ("merge", "-s", "resolve", option, "side"),
                   (("add", "--", "a file"),))
    for name, option in (("no-renormalize", "no-renormalize"), ("unknown", "undefined")):
        yield Case(f"resolve-xopt-unrelated-{name}", "unrelated",
                   ("merge", "-s", "resolve", "-X", option, "--no-commit",
                    "--allow-unrelated-histories", "orphan"))
        yield Case(f"resolve-xopt-related-{name}", "conflict",
                   ("merge", "-s", "resolve", "-X", option, "--no-commit", "side"))
    refusals = {
        "mergehead": (), "pickhead": (), "unmerged": (), "ff": ("--ff-only",),
        "squash": ("--squash", "--no-ff"), "strategy": ("-s", "missing"),
        "strategyoption": ("-X", "bogus"),
    }
    for first, second in combinations(refusals, 2):
        case = f"merge-refusal-pair-{first}-{second}"
        states = "-".join(key for key in (first, second) if not refusals[key])
        fixture_name = f"refusal-state-{states}"
        yield Case(case, fixture_name, ("merge", *refusals[first], *refusals[second], "side"))
    yield Case("merge-refusal-pair-pickhead-squash-commit", "refusal-state-pickhead",
               ("merge", "--squash", "--commit", "side"))
    yield Case("octopus-fallback-rewinds-filtered-file", "octopus-fallback-crlf",
               ("merge", "-s", "octopus", "-s", "ours", "--autostash", "side", "clean"))
    yield Case("octopus-fallback-rewinds-unstaged", "octopus-fallback-dirty",
               ("merge", "-s", "octopus", "-s", "ours", "--no-commit", "base", "side"))
    yield Case("octopus-fallback-rewinds-staged", "octopus-fallback-dirty",
               ("merge", "-s", "octopus", "-s", "ours", "side", "clean"),
               (("add", "--", "a file"),))
    yield Case("octopus-fallback-rewinds-from-ours", "octopus-fallback-dirty",
               ("-c", "branch.main.mergeOptions=-s ours", "merge", "-s", "octopus", "side"),
               (("add", "--", "a file"),))
    yield Case("octopus-helper-fast-forward-dirty-file", "octopus-ff-dirty",
               ("merge-octopus", "base", "--", "HEAD", "side", "clean"))
    yield Case("octopus-partial-helper-conflict", "octopus-symlink",
               ("merge-octopus", "base", "--", "HEAD", "side", "clean"),
               (("update-index", "--refresh"),))
    yield Case("octopus-partial-helper-missing-head", "normal",
               ("merge-octopus", "base", "--", "HEAD", "clean", "missing"),
               (("update-index", "--refresh"),))
    yield Case("octopus-partial-porcelain-rollback", "normal",
               ("merge", "-s", "octopus", "side", "clean"),
               (("update-index", "--refresh"),))
    for case, heads in (("single", ("side",)), ("reduced", ("side", "base"))):
        yield Case(f"octopus-dirty-order-merge-{case}", "dirty",
                   ("merge", "-s", "octopus", "-s", "ours", *heads),
                   (("add", "--", "a file"),))
    for case, heads in (("single", ("HEAD", "side")),
                        ("multiple", ("HEAD", "side", "clean")),
                        ("invalid-head", ("missing", "side", "clean"))):
        yield Case(f"octopus-dirty-order-helper-{case}", "dirty",
                   ("merge-octopus", "base", "--", *heads),
                   (("add", "--", "a file"),))
    for state in ("pick", "revert"):
        yield Case(f"cherry-pick-continue-empty-{state}", f"empty-continue-{state}",
                   ("cherry-pick", "--continue"))
    yield Case("cherry-pick-root-empty-tree-label", "normal",
               ("-c", "merge.conflictStyle=diff3", "cherry-pick",
                "-Xno-renormalize", "-Xrename-threshold=60%", "base"))
    yield Case("revert-empty-status-from-subdirectory", "dirty",
               ("revert", "--no-edit", "clean"), subdirectory="sub")
    yield Case("dirty-rename-destination-recursive", "dirty-rename-destination",
               ("merge-recursive", "base", "--", "HEAD", "side"))
    yield Case("dirty-rename-destination-am", "dirty-rename-destination",
               ("am", "-3"), stdin=b"@patch:side@")
    yield Case("dirty-rename-destination-ort", "dirty-rename-destination",
               ("merge", "--no-edit", "side"))
    for transition in ("add", "replace", "delete"):
        fixture_name = f"checkout-attr-transition-{transition}"
        yield Case(f"{fixture_name}-ort", fixture_name, ("merge", "--no-edit", "side"))
        yield Case(f"{fixture_name}-legacy", fixture_name,
                   ("merge-recursive-ours", "base", "--", "HEAD", "side"),
                   (("update-index", "--refresh"),))
        yield Case(f"{fixture_name}-am", fixture_name, ("am", "-3"), stdin=b"@patch:side@")
    yield Case("am-empty-patch-status", "am-empty-patch", ("status",))
    yield Case("am-empty-patch-status-without-hints", "am-empty-patch",
               ("-c", "advice.statusHints=false", "status"))
    yield Case("revert-keeps-empty-invocation-directory", "subtree-empty-revert",
               ("revert", "--no-edit", "--no-commit", "base"), subdirectory="dir")
    yield Case("revert-empty-shifted-subtree-commit", "subtree-empty-revert",
               ("revert", "--no-edit", "-Xsubtree", "base"))
    yield Case("revert-empty-shifted-subtree", "subtree-empty-revert",
               ("revert", "--no-edit", "-Xsubtree", "--no-commit", "base"))
    yield Case("merge-subtree-marker-paths", "subtree-marker-paths",
               ("-c", "merge.conflictStyle=diff3", "merge-subtree", "base", "--", "HEAD", "side"),
               (("update-index", "--refresh"),))
    yield Case("recursive-directory-renamed-two-ways", "directory-renamed-two-ways",
               ("merge-recursive", "base", "--", "HEAD", "side"),
               (("update-index", "--refresh"),))
    yield Case("recursive-directory-renames-tied-votes", "directory-renames-tied-votes",
               ("merge-recursive-theirs", "base", "--", "HEAD", "side"),
               (("update-index", "--refresh"),))
    yield Case("merge-subtree-directory-split", "subtree-directory-split",
               ("merge-subtree", "base", "--", "HEAD", "side"), (("update-index", "--refresh"),))
    yield Case("merge-subtree-refuses-staged", "dirty",
               ("merge", "-s", "subtree", "--squash", "side"), (("add", "--", "a file"),))
    for stage in ("ours-delete", "theirs-delete", "both-delete", "ours-add", "theirs-add"):
        fixture_name = f"renormalize-stage-{stage}"
        yield Case(f"tree-{fixture_name}", fixture_name,
                   ("merge-tree", "-Xrenormalize", "main", "side"))
    yield Case("tree-renormalize-stage-ours-add-off-head", "renormalize-stage-ours-add",
               ("merge-tree", "-Xrenormalize", "main", "side"),
               (("switch", "-q", "side"),))
    yield Case("tree-split-rename-shares-destination", "split-rename-shares-destination",
               ("merge-tree", "--stdin", "-z"),
               stdin=b"main side\nside main\ncross-main cross-side\ncross-side cross-main\n")
    yield Case("merge-index-renamed-add-add-without-empty-blob", "two-source-renames-unmerged",
               ("merge-index", "-o", "-q", "git-merge-one-file", "-a"))
    yield Case("two-renames-nested-content-conflict", "two-source-renames-edited",
               ("-c", "merge.conflictStyle=diff3", "merge", "-Xno-renames", "--no-edit", "side"))
    yield Case("recursive-two-renames-share-destination", "two-source-renames",
               ("merge-recursive-ours", "base", "--", "HEAD", "side"),
               (("update-index", "--refresh"),))
    yield Case("two-renames-share-destination", "two-source-renames",
               ("merge", "--no-edit", "side"))
    for renames in ("true", "false", "copies"):
        yield Case(f"staged-rename-refusal-{renames}", "staged-rename",
                   ("-c", f"diff.renames={renames}", "merge", "-Xno-renames", "side"))
    yield Case("staged-rename-refusal-rewind", "staged-rename",
               ("merge", "-s", "octopus", "-s", "ours", "--no-commit", "side", "third"))
    for driver in ("union", "take", "text"):
        for strategy in ("ort", "recursive"):
            yield Case(f"merge-add-add-{strategy}-{driver}", "legacy-add-add",
                       ("-c", f"merge.default={driver}", "merge", "-s", strategy, "side"))
        yield Case(f"am-add-add-{driver}", "legacy-add-add",
                   ("-c", f"merge.default={driver}", "am", "-3"), stdin=b"@patch:side@")
    for strategy in ("octopus", "resolve"):
        yield Case(f"legacy-raw-text-{strategy}", "legacy-merge-eol",
                   ("merge", "-s", strategy, "--no-edit", "side"))
    yield Case("legacy-raw-text-one-file", "legacy-one-file-eol",
               ("merge-one-file", "@object:base:notes", "@object:main:notes",
                "@object:side:notes", "notes", "100644", "100644", "100644"))
    yield Case("recursive-rename-undo-source", "recursive-renamed-preimage",
               ("merge", "-s", "recursive", "--no-edit", "side"))
    for renames in ("true", "false"):
        yield Case(f"am-fallback-renames-{renames}", "am-renamed-preimage",
                   ("-c", f"merge.renames={renames}", "am", "-3"), stdin=b"@patch:side@")
    yield Case("am-fallback-then-rename", "am-fallback-cwd", ("am", "-3"),
               subdirectory="original", stdin=b"@patch:side@")
    yield Case("am-record-resolve-undo", "am-resolve-undo",
               ("am", "-3"), stdin=b"@patch:side@")
    yield Case("recursive-record-resolve-undo", "am-resolve-undo",
               ("merge", "-s", "recursive", "side"))
    yield Case("ort-no-resolve-undo", "am-resolve-undo",
               ("merge", "-s", "ort", "side"))
    yield Case("am-refuse-dirty-delete", "dirty-delete", ("am", "-3"), stdin=b"@patch:delete@")
    yield Case("helper-subtree-up-to-date-quiet", "normal",
               ("-c", "merge.verbosity=0", "merge-subtree", "--", "HEAD", "base"))
    yield Case("merge-no-commit-name", "normal", ("merge",))
    yield Case("merge-empty-history", "empty", ("merge", "side"))
    yield Case("merge-multiple-heads", "normal", ("merge", "base", "clean", "side"))
    yield Case("merge-duplicate-head", "normal", ("merge", "clean", "clean"))
    yield Case("merge-bare", "bare", ("merge", "side"))
    yield Case("merge-dirty", "dirty", ("merge", "side"))
    yield Case("merge-untracked", "untracked", ("merge", "clean"))
    yield Case("merge-sha256", "sha256", ("merge", "side"))
    yield Case("merge-tree-legacy-driver-labels", "normal",
               ("-c", "merge.default=labels", "-c", "merge.labels.driver=echo %S %X %Y; exit 1",
                "merge-tree", "base", "main", "side"))
    yield Case("merge-tree-batch-subdirectory-paths", "normal",
               ("merge-tree", "--stdin", "-z"), subdirectory="sub",
               stdin=b"main side\nbase -- main side\n")
    yield Case("merge-file-missing-path-from-subdirectory", "normal",
               ("merge-file", "-p", "--ours", "HEAD:missing", "base:missing", "side:missing"),
               subdirectory="sub")
    yield Case("merge-subdirectory", "normal", ("merge", "side"), subdirectory="sub")


    for index, options in enumerate(MERGE_TREE_OPTIONS, 1):
        yield Case(f"tree-option-{index:02d}", "normal", ("merge-tree", *options, "main", "side"))
    for index, data in enumerate(MERGE_TREE_INPUTS, 1):
        for mode, options in (("text", ()), ("zero", ("-z", "--name-only", "--no-messages"))):
            yield Case(f"tree-stdin-{mode}-{index:02d}", "normal",
                       ("merge-tree", "--stdin", *options), stdin=data)
    for index, args in enumerate((
        (), ("main",), ("base", "main", "side"), ("--trivial-merge", "base", "main", "side"),
        ("--name-only", "base", "main", "side"), ("--messages", "base", "main", "side"),
        ("-z", "base", "main", "side"), ("missing", "main", "side"),
        ("main", "base^{tree}"), ("--merge-base", "base", "main^{tree}", "side^{tree}"),
        ("main", "main"), ("main", "clean"), ("--stdin", "main", "side"),
        ("--stdin", "--merge-base=base"), ("--stdin", "--trivial-merge"),
    ), 1):
        yield Case(f"tree-argument-{index:02d}", "normal", ("merge-tree", *args))
    yield Case("tree-sha256", "sha256", ("merge-tree", "--messages", "main", "side"))
    yield Case("tree-subdirectory", "normal", ("merge-tree", "main", "side"), subdirectory="sub")
    yield Case("tree-bare", "bare", ("merge-tree", "main", "side"))
    for index, options in enumerate(REPLAY_OPTIONS, 1):
        yield Case(f"replay-option-{index:02d}", "normal", ("replay", *options, "base..clean"))
    for index, args in enumerate(REPLAY_OPERANDS, 1):
        for mode, option in (("onto", "--onto=main"), ("advance", "--advance=main")):
            yield Case(f"replay-range-{mode}-{index:02d}", "normal", ("replay", option, *args))
    for state in ("normal", "bare", "empty", "sha256"):
        for target in ("clean", "side"):
            yield Case(f"replay-{state}-{target}", state, ("replay", "--onto=main", "base.." + target))
    yield Case("replay-subdirectory", "normal", ("replay", "--onto=main", "base..clean"), subdirectory="sub")


    yield Case("helper-merge-recursive-staged", "dirty", ("merge-recursive", "base", "--", "HEAD", "side"),
               (("add", "--", "a file"),))
    yield Case("am-status", "am-session", ("status", "-uno"))
    yield Case("am-status-quiet-advice", "am-session",
               ("-c", "advice.statusHints=false", "status", "-uno"))
    for verbosity in ("1", "2", "5"):
        yield Case(f"am-progress-{verbosity}", "am-input",
                   ("-c", f"merge.verbosity={verbosity}", "am", "-3", "mail/patch"))
    yield Case("remerge-conflicts", "merged", ("log", "-1", "--remerge-diff"))
    yield Case("remerge-unchanged-blob", "merged-delete", ("log", "-1", "--remerge-diff"))
    yield Case("remerge-path", "merged", ("log", "-1", "--remerge-diff", "--", "a file"))
    yield Case("remerge-ordinary", "normal", ("log", "-1", "--remerge-diff"))
    yield Case("merge-linked", "normal", ("merge", "--no-commit", "side"), linked=True)
    yield Case("tree-linked", "normal", ("merge-tree", "main", "side"), linked=True)
    yield Case("replay-linked", "normal", ("replay", "--onto=main", "base..clean"), linked=True)
    yield Case("rerere-linked", "normal", ("rerere", "remaining"), linked=True)
    strategy_helpers = ("merge-recursive", "merge-recursive-ours", "merge-recursive-theirs",
                        "merge-resolve", "merge-octopus", "merge-ours", "merge-subtree")
    helper_arguments = (
        (), ("-h",), ("--unknown",), ("--", "HEAD"), ("base", "--", "HEAD", "side"),
        ("base", "--", "HEAD", "clean"), ("base", "--", "HEAD", "clean", "side"),
        ("bad-base", "--", "HEAD", "side"), ("base", "main", "--", "HEAD", "clean"),
        ("-Xours", "base", "--", "HEAD", "side"), ("base", "--", "HEAD"),
    )
    for command, (index, args) in product(strategy_helpers, enumerate(helper_arguments, 1)):
        yield Case(f"helper-{command}-{index:02d}", "normal", (command, *args))

    for index, args in enumerate((
        (), ("-h",), ("--unknown",), ("-o",), ("-q",), ("true",), ("-o", "true", "-a"),
        ("-q", "false", "-a"), ("-o", "false", "-a"), ("true", "--", "-option"),
        ("true", "a file", "sub/café"), ("true", "missing"), ("true", "-a", "a file"),
        ("true", "sub/tab\tname"),
        ("./merge-helper", "a file", "sub/café"), ("-o", "./merge-helper", "a file", "sub/café"),
        ("./merge-helper", "sub/café", "a file", "sub/café"),
        ("./merge-helper", "sub/café", "missing"), ("-q", "./merge-helper", "a file", "sub/café"),
        ("./merge-helper", "-a", "--"), ("./merge-helper", "--"),
        ("-o", "-q", "false", "-a"),
    ), 1):
        yield Case(f"helper-index-{index:02d}", "conflict", ("merge-index", *args))

    record = b"@ref:side@\t\tbranch 'side' of .\n"
    for index, options in enumerate((
        (), ("-h",), ("--help-all",), ("--unknown",), ("--log",), ("--log=1",), ("--no-log",),
        ("--into-name", "dest"), ("--no-into-name",), ("-m", "message"), ("--no-message",),
        ("--file", "missing/input"), ("--",), ("unexpected",),
    ), 1):
        yield Case(f"helper-message-{index:02d}", "normal", ("fmt-merge-msg", *options), stdin=record)
    yield Case("helper-message-empty", "normal", ("fmt-merge-msg",))
    yield Case("helper-message-malformed", "normal", ("fmt-merge-msg",), stdin=b"malformed\n")
    for index, args in enumerate((
        (), ("-h",), ("--unknown",), ("", "", "", "a file", "", "", ""),
        ("@object:base:a file", "@object:main:a file", "@object:side:a file",
         "a file", "100644", "100644", "100644"),
        ("@object:base:-option", "@object:main:-option", "@object:side:-option",
         "-option", "100644", "100644", "100644"),
        ("@object:base:a file", "@object:main:a file", "", "a file", "100644", "100644", ""),
    ), 1):
        yield Case(f"helper-one-file-{index:02d}", "conflict", ("merge-one-file", *args))


def compare(case, template, base, ngit):
    sides = []
    for name, executable in (("git", "git"), ("ngit", ngit)):
        repo = base / name
        shutil.copytree(template, repo, symlinks=True)
        for setup in case.setup:
            git(repo, *setup)
        working = repo
        if case.linked:
            git(repo, "worktree", "add", "-q", "--detach", "linked", "HEAD")
            working = repo / "linked"
        args = []
        for word in case.args:
            if word.startswith("@blob:"):
                word = git(repo, "hash-object", "-w", word[6:]).strip().decode("ascii")
            elif word.startswith("@object:"):
                word = git(repo, "rev-parse", word[8:]).strip().decode("ascii")
            args.append(word)
        data = case.stdin
        if data.startswith(b"@patch:") and data.endswith(b"@"):
            ref = data[7:-1].decode("ascii")
            data = git(repo, "format-patch", "--stdout", f"base..{ref}")
        if b"@ref:side@" in data:
            data = data.replace(b"@ref:side@", git(repo, "rev-parse", "side").strip())
        result = run([executable, *args], working / case.subdirectory, data)
        sides.append((result, snapshot(repo, case.linked)))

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
        print("case\tfixture\tsetup\tsubdirectory\tcommand\tinput")
        for case in selected:
            print(case.name, case.fixture, "; ".join(map(shlex.join, case.setup)),
                  ("linked/" if case.linked else "") + case.subdirectory,
                  shlex.join(case.args), repr(case.stdin), sep="\t")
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
