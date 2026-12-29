#!/usr/bin/env python3
"""Compare ngit's small-command aliases with Git on temporary repositories."""
import argparse
import hashlib
import os
import random
import shutil
import subprocess
import sys
import tempfile
import time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           NGIT_NO_IMAGE="1",
           GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x")


def run(argv, cwd, input_data=None):
    p = subprocess.run(argv, cwd=cwd, env=ENV,
                       stdin=subprocess.DEVNULL if input_data is None else None,
                       input=input_data, capture_output=True, timeout=30)
    return p.returncode, p.stdout, p.stderr


def normalize(result, cwd):
    prefix = os.fsencode(cwd)
    return (result[0], result[1].replace(prefix, b"<repo>"),
            result[2].replace(prefix, b"<repo>"))


def state(path, ignore_report_wording=False, ignore_pack_files=False,
          ignore_clone_metadata=False, ignore_objects=False):
    result = []
    for root, dirs, files in os.walk(path, followlinks=False):
        dirs.sort()
        files.sort()
        for name in dirs + files:
            full = os.path.join(root, name)
            rel = os.path.relpath(full, path)
            if ignore_objects and rel.startswith(".git/objects/"):
                continue
            if ignore_pack_files and (rel == ".git/objects/pack" or
                                      rel.startswith(".git/objects/pack/")):
                continue
            if ignore_clone_metadata and (rel == ".git/config" or
                                          rel.startswith(".git/logs/")):
                continue
            mode = os.lstat(full).st_mode & 0o777
            if ignore_pack_files and rel == ".git/objects/info/packs":
                data = b"<Git and ngit use different valid pack names>"
            elif ignore_report_wording and name.startswith(("git-bugreport", "git-diagnostics")):
                data = b"<ngit and git use their own report wording>"
            elif os.path.islink(full):
                data = os.readlink(full).encode()
            elif os.path.isfile(full):
                with open(full, "rb") as f:
                    data = f.read()
            else:
                data = b""
            if rel != ".git/index":
                result.append((rel, mode, hashlib.sha256(data).digest()))
    index_path = os.path.join(path, ".git", "index")
    if os.path.isfile(index_path):
        index = subprocess.run(["git", "ls-files", "--stage", "--debug", "-z"],
                               cwd=path, env=ENV, capture_output=True, check=True).stdout
    else:
        index = b""
    # The stat cache contains inode and timestamp values that necessarily
    # differ between the two equal repository copies. Keep all other index
    # bytes, including staged OIDs, modes, stages, names and entry flags.
    normalized = []
    for chunk in index.split(b"\0"):
        if chunk.lstrip().startswith(b"ctime:"):
            lines = []
            for line in chunk.splitlines():
                if line.lstrip().startswith((b"ctime:", b"mtime:")):
                    continue
                if line.lstrip().startswith((b"dev:", b"uid:")):
                    continue
                if b"flags:" in line:
                    lines.append(b"flags:" + line.split(b"flags:", 1)[1])
                elif not line.lstrip().startswith((b"ino:", b"gid:", b"size:")):
                    lines.append(line)
            chunk = b"\n".join(lines)
        normalized.append(chunk)
    index = b"\0".join(normalized)
    return result, index


def command_case(rng, root, number, commands, forced=None):
    command = forced[0] if forced is not None else rng.choice(commands)
    ref = os.path.join(root, "ref", "repo")
    ng = os.path.join(root, "ngit", "repo")
    os.makedirs(ref)
    os.makedirs(ng)
    if command != "init-db":
        blob_oid = None
        replace_oids = None
        setup = os.path.join(root, "setup", "repo")
        os.makedirs(setup)
        object_format = "sha256" if rng.randrange(4) == 0 else "sha1"
        run(["git", "init", "-q", "--object-format=" + object_format, setup], root)
        with open(os.path.join(setup, "plain"), "wb") as f:
            f.write(("case %d\n" % number).encode())
        with open(os.path.join(setup, "space name"), "wb") as f:
            f.write(b"utf8 \xe2\x98\x83\n")
        if command == "check-mailmap":
            with open(os.path.join(setup, ".mailmap"), "wb") as f:
                f.write(b"New Person <new@x> Old Person <old@x>\nDefault <default@x> <only@x>\n")
            with open(os.path.join(setup, "extra.map"), "wb") as f:
                f.write(b"Extra <extra@x> Other <other@x>\n")
            blob_oid = run(["git", "hash-object", "-w", "extra.map"], setup)[1].decode().strip()
            run(["git", "-c", "user.name=A", "-c", "user.email=a@x",
                 "add", ".mailmap", "extra.map"], setup)
            run(["git", "-c", "user.name=A", "-c", "user.email=a@x",
                 "commit", "-qm", "mailmap fixture"], setup)
        if command == "column":
            run(["git", "config", "column.ui", "never"], setup)
            run(["git", "config", "column.case", "always,row,dense"], setup)
        if command == "fsck-objects":
            run(["git", "-C", setup, "hash-object", "-w", "--stdin"], root)
        if command == "request-pull":
            run(["git", "config", "user.name", "A"], setup)
            run(["git", "config", "user.email", "a@x"], setup)
            run(["git", "add", "plain", "space name"], setup)
            run(["git", "commit", "-m", "first"], setup)
            run(["git", "branch", "-M", "main"], setup)
            run(["git", "checkout", "-b", "topic"], setup)
            with open(os.path.join(setup, "space name"), "ab") as f:
                f.write(b"second\n")
            run(["git", "add", "space name"], setup)
            run(["git", "commit", "-m", "second"], setup)
            run(["git", "init", "--bare", "local.git"], setup)
            run(["git", "push", "local.git", "main", "topic"], setup)
        if command == "tag-trailer":
            run(["git", "config", "user.name", "A"], setup)
            run(["git", "config", "user.email", "a@x"], setup)
            run(["git", "add", "plain"], setup)
            run(["git", "commit", "-m", "first"], setup)
        if command == "refs-verify-populated":
            run(["git", "config", "user.name", "A"], setup)
            run(["git", "config", "user.email", "a@x"], setup)
            run(["git", "add", "plain"], setup)
            run(["git", "commit", "-m", "first"], setup)
        if command == "commit-options":
            run(["git", "add", "plain"], setup)
        if command == "ls-files-format":
            run(["git", "add", "plain", "space name"], setup)
        if command == "name-rev-all":
            run(["git", "config", "user.name", "A"], setup)
            run(["git", "config", "user.email", "a@x"], setup)
            run(["git", "add", "plain"], setup)
            run(["git", "commit", "-m", "first"], setup)
            run(["git", "tag", "v1"], setup)
        if command == "add-options":
            run(["git", "config", "user.name", "A"], setup)
            run(["git", "config", "user.email", "a@x"], setup)
            run(["git", "add", "plain", "space name"], setup)
            run(["git", "commit", "-m", "base"], setup)
            with open(os.path.join(setup, "plain"), "a", encoding="utf-8") as f:
                f.write("changed\n")
            nested = os.path.join(setup, "nested")
            os.makedirs(nested)
            run(["git", "init", "-q", nested], root)
            run(["git", "-C", nested, "config", "user.name", "A"], root)
            run(["git", "-C", nested, "config", "user.email", "a@x"], root)
            with open(os.path.join(nested, "child"), "w", encoding="utf-8") as f:
                f.write("child\n")
            run(["git", "-C", nested, "add", "child"], root)
            run(["git", "-C", nested, "commit", "-m", "child"], root)
            editor = os.path.join(root, "editor.sh")
            with open(editor, "w", encoding="utf-8") as f:
                f.write("#!/bin/sh\nsed -i 's/^+changed$/+edited/' \"$1\"\n")
            os.chmod(editor, 0o755)
        if command == "check-attr-source":
            run(["git", "config", "user.name", "A"], setup)
            run(["git", "config", "user.email", "a@x"], setup)
            with open(os.path.join(setup, ".gitattributes"), "w", encoding="utf-8") as f:
                f.write("plain source=committed\n")
            run(["git", "add", ".gitattributes"], setup)
            run(["git", "commit", "-m", "attributes"], setup)
            with open(os.path.join(setup, ".gitattributes"), "w", encoding="utf-8") as f:
                f.write("plain source=worktree\n")
        if command in ("replace", "replace-read", "replace-read-disabled", "replace-convert", "replace-edit",
                       "replace-fsck", "replace-gc", "replace-repack", "replace-clone"):
            run(["git", "config", "user.name", "A"], setup)
            run(["git", "config", "user.email", "a@x"], setup)
            run(["git", "add", "plain"], setup)
            run(["git", "commit", "-m", "original"], setup)
            old = run(["git", "rev-parse", "HEAD"], setup)[1].decode().strip()
            with open(os.path.join(setup, "plain"), "w", encoding="utf-8") as f:
                f.write("replacement\n")
            run(["git", "commit", "-am", "replacement"], setup)
            new = run(["git", "rev-parse", "HEAD"], setup)[1].decode().strip()
            replace_oids = (old, new)
            if command == "replace-edit":
                editor = os.path.join(root, "editor.sh")
                with open(editor, "w", encoding="utf-8") as f:
                    f.write("#!/bin/sh\nsed -i 's/^original$/edited/' \"$1\"\n")
                os.chmod(editor, 0o755)
            if command == "replace-convert":
                info = os.path.join(setup, ".git", "info")
                os.makedirs(info, exist_ok=True)
                with open(os.path.join(info, "grafts"), "w", encoding="ascii") as f:
                    f.write(new + "\n")
        shutil.rmtree(ref)
        shutil.rmtree(ng)
        shutil.copytree(setup, ref, symlinks=True)
        shutil.copytree(setup, ng, symlinks=True)
        if command in ("replace", "replace-read", "replace-read-disabled", "replace-fsck", "replace-gc", "replace-repack", "replace-clone"):
            for base in (ref, ng):
                run(["git", "replace", replace_oids[0], replace_oids[1]], base)
        if command == "for-each-repo":
            for base, label in ((ref, "ref"), (ng, "ngit")):
                for name in ("r1", "r2"):
                    child = os.path.join(root, label, name)
                    os.makedirs(child)
                    run(["git", "init", "-q", child], root)
                    with open(os.path.join(child, "marker"), "w", encoding="utf-8") as f:
                        f.write("child %s\n" % name)
                run(["git", "config", "maintenance.repo", "../r1"], base)
                run(["git", "config", "--add", "maintenance.repo", "../r2"], base)
                run(["git", "config", "--add", "maintenance.repo", "../missing"], base)
        if command == "hook":
            for base in (ref, ng):
                hook_dir = os.path.join(base, ".git", "hooks")
                os.makedirs(hook_dir, exist_ok=True)
                hook = os.path.join(hook_dir, "post-checkout")
                with open(hook, "w", encoding="utf-8") as f:
                    f.write("#!/bin/sh\nprintf 'hook:%s\\n' \"$1\"\nexit 7\n")
                os.chmod(hook, 0o755)
                with open(os.path.join(base, "input"), "w", encoding="utf-8") as f:
                    f.write("stdin data\n")
    if command == "init-db":
        choices = [[], ["-q"], ["--bare"], ["--object-format=sha256"],
                   ["--initial-branch=topic"], ["--bad-option"], ["one", "two"], ["-h"]]
        args = rng.choice(choices)
    elif command == "stage":
        choices = [["-A"], ["."], ["plain"], ["--dry-run", "."],
                   ["--intent-to-add", "plain"], ["--bad-option"], ["-h"], ["--", "space name"]]
        args = rng.choice(choices)
    elif command == "fsck-objects":
        choices = [[], ["--full"], ["--no-dangling"], ["--connectivity-only"],
                   ["--no-progress"], ["--bad-option"], ["-h"]]
        args = rng.choice(choices)
    elif command == "column":
        choices = [[], ["--mode=auto"], ["--mode=column"], ["--mode=row"],
                   ["--mode=plain"], ["--mode=column", "--width=12"],
                   ["--mode=plain", "--indent=>", "--nl=:"],
                   ["--mode=always,row,dense"], ["--mode=nodense"],
                   ["--mode=row", "--width=40"],
                   ["--mode=row,nodense", "--width=40", "--indent=  ", "--nl=|"],
                   ["--mode=column,dense", "--width=50", "--padding=3"],
                   ["--mode=dense,always", "--width=40"],
                   ["--mode=always", "--width=20"],
                   ["--raw-mode=17", "--width=30"],
                   ["--command=case"], ["--bad-option"], ["-h"]]
        args = rng.choice(choices)
    elif command == "for-each-repo":
        choices = [["--config=maintenance.repo", "--", "status", "--short"],
                   ["--keep-going", "--config=maintenance.repo", "--",
                    "status", "--short"],
                   ["--keep-going", "--config=maintenance.repo", "--",
                    "symbolic-ref", "HEAD"],
                   ["--config=maintenance.repo", "--", "status", "--short"],
                   ["--config=missing.key", "--", "status", "--short"],
                   ["--config=bad", "--", "status"],
                   ["--config=maintenance.repo", "status", "--short"],
                   ["--config=maintenance.repo", "status", "--short",
                    "--untracked-files=all"], ["-h"]]
        args = rng.choice(choices)
    elif command == "hook":
        choices = [["run", "post-checkout", "--", "arg"],
                   ["run", "--ignore-missing", "absent"],
                   ["run", "--to-stdin=input", "post-checkout"],
                   ["run", "--to-stdin=missing", "post-checkout"],
                   ["run", "post-checkout", "arg-without-delimiter"],
                   ["run", "absent"], ["run", "-h"], ["run", "--bad-option"]]
        choices.extend([[], ["bogus"]])
        args = rng.choice(choices)
    elif command == "request-pull":
        args = rng.choice([[], ["-h"], ["main", "local.git", "topic"]])
    elif command == "help":
        args = ["-h"]
    elif command == "replace":
        old, new = replace_oids
        args = rng.choice([["-f", old, new], ["-l"], ["--format=long", "-l"],
                           ["-d", old], ["--graft", new], ["-h"]])
    elif command == "replace-read":
        oid = replace_oids[0]
        args = rng.choice([["show", oid + ":plain"], ["cat-file", "-p", oid],
                           ["cat-file", "-t", oid],
                           ["log", "-1", "--format=%s", oid],
                           ["rev-list", "--count", oid]])
    elif command == "replace-read-disabled":
        oid = replace_oids[0]
        args = rng.choice([["show", oid + ":plain"], ["cat-file", "-p", oid],
                           ["cat-file", "-t", oid],
                           ["log", "-1", "--format=%s", oid],
                           ["rev-list", "--count", oid]])
    elif command == "replace-fsck":
        args = ["--full"]
    elif command == "replace-gc":
        args = rng.choice([[], ["--aggressive"]])
    elif command == "replace-repack":
        args = ["-ad"]
    elif command == "replace-clone":
        args = ["--no-hardlinks", ".", "../clone"]
    elif command == "replace-convert":
        args = ["--convert-graft-file"]
    elif command == "replace-edit":
        args = ["--edit", replace_oids[0]]
    elif command == "refs":
        args = rng.choice([["verify"], ["verify", "--strict"],
                           ["verify", "--verbose"], ["verify", "-h"],
                           ["migrate", "-h"], ["migrate", "--ref-format=files"]])
    elif command == "refs-verify-populated":
        args = ["verify", "--verbose"]
    elif command in ("diagnose", "bugreport"):
        args = ["-h"]
    elif command == "tag-trailer":
        args = rng.choice([["-a", "v1", "-m", "body", "--trailer=Reviewed-by: Me"],
                           ["-a", "v1", "-m", "body", "--trailer=Acked-by: A",
                            "--trailer=Tested-by: B"]])
    elif command == "commit-options":
        args = rng.choice([["--dry-run", "--short", "--null", "--untracked-files=all"],
                           ["--dry-run", "--short", "--untracked-files=no"],
                           ["--dry-run", "--verify"], ["--dry-run", "--post-rewrite"],
                           ["-h"]])
    elif command == "add-options":
        args = rng.choice([["--edit", "plain"], ["-e", "plain"], ["-e"],
                           ["--warn-embedded-repo", "plain"],
                           ["--no-warn-embedded-repo", "plain"],
                           ["--warn-embedded-repo", "nested"],
                           ["--no-warn-embedded-repo", "nested"], ["-h"]])
    elif command == "check-attr-source":
        args = rng.choice([["--source", "HEAD", "source", "plain"],
                           ["--source=HEAD", "source", "plain"],
                           ["--source", "HEAD", "-a", "plain"]])
    elif command == "ls-files-format":
        args = rng.choice([["--format=%(path)"],
                           ["--format=%(path)|%(stage)|%(objectmode)|%(objectname)"],
                           ["--format", "%(objecttype) %(path)"],
                           ["--format=%(objectsize) %(objectsize:padded) %(path)"],
                           ["--format=%(eolinfo:index) %(eolinfo:worktree) %(eolattr) %(path)"],
                           ["--format=%(path)%x41%%"],
                           ["--format=%(unknown)"]])
    elif command == "name-rev-all":
        args = rng.choice([["--all"], ["--name-only", "--all"]])
    else:
        choices = [["Old Person <old@x>"], ["<only@x>"], ["--stdin"],
                   ["Old Person <old@x>", "--stdin"], ["--bad-option"], ["-h"]]
        choices.extend([["--mailmap-file=extra.map", "Other <other@x>"],
                        ["--mailmap-file=missing.map", "Other <other@x>"],
                        ["--mailmap-blob=" + blob_oid, "Other <other@x>"],
                        ["--mailmap-blob=nope", "Other <other@x>"],
                        ["--mailmap-blob=HEAD", "Other <other@x>"],
                        ["--no-stdin", "Old Person <old@x>"],
                        ["--no-mailmap-file", "Old Person <old@x>"]])
        args = rng.choice(choices)
    if forced is not None:
        args = list(forced[1])
        if command == "check-mailmap" and blob_oid:
            args = [arg.replace("$BLOB", blob_oid) for arg in args]
        if command.startswith("replace") and replace_oids:
            args = [arg.replace("$OLD", replace_oids[0]).replace("$NEW", replace_oids[1])
                    for arg in args]
    input_data = (rng.choice([b"alpha\nbeta\ngamma\n",
                              b"short\na much longer entry here\nmid size\nx\n",
                              "日本語\nab\nc\n漢字\n".encode("utf-8"),
                              b"\033[31mred\033[m\nab\nc\n",
                              b"".join((str(i) + "\n").encode() for i in range(1, 26)),
                              b"".join((str(i) + "\n").encode() for i in range(90, 126))])
                  if command == "column" else
                  b"Old Person <old@x>\n<only@x>\n" if "--stdin" in args else None)
    if forced is not None and len(forced) > 2:
        input_data = forced[2]
    if command == "replace-read":
        argv = args
    elif command == "replace-read-disabled":
        argv = ["--no-replace-objects"] + args
    elif command == "replace-fsck":
        argv = ["fsck"] + args
    elif command == "replace-gc":
        argv = ["gc"] + args
    elif command == "replace-repack":
        argv = ["repack"] + args
    elif command == "replace-clone":
        argv = ["clone"] + args
    elif command == "replace-convert":
        argv = ["replace"] + args
    elif command == "replace-edit":
        argv = ["replace"] + args
    elif command == "tag-trailer":
        argv = ["tag"] + args
    elif command == "commit-options":
        argv = ["commit"] + args
    elif command == "add-options":
        argv = ["add"] + args
    elif command == "check-attr-source":
        argv = ["check-attr"] + args
    elif command == "ls-files-format":
        argv = ["ls-files"] + args
    elif command == "name-rev-all":
        argv = ["name-rev"] + args
    elif command == "refs-verify-populated":
        argv = ["refs"] + args
    else:
        argv = [command] + args
    if command == "replace-edit":
        ENV["GIT_EDITOR"] = editor
    if command == "tag-trailer":
        ENV["GIT_COMMITTER_DATE"] = "@1700000000 +0000"
    if command == "add-options":
        ENV["GIT_EDITOR"] = editor
    if command == "column":
        ENV["COLUMNS"] = "30"
    if command == "bugreport":
        ENV["GIT_EDITOR"] = "true"
    expected = normalize(run(["git"] + argv, ref, input_data), ref)
    actual = normalize(run([NGIT] + argv, ng, input_data), ng)
    if command in ("replace-gc", "replace-repack"):
        old = replace_oids[0]
        original_ref = normalize(run(["git", "--no-replace-objects", "cat-file", "-p", old], ref), ref)
        original_ng = normalize(run([NGIT, "--no-replace-objects", "cat-file", "-p", old], ng), ng)
        check_ref = normalize(run(["git", "fsck", "--full"], ref), ref)
        check_ng = normalize(run([NGIT, "fsck", "--full"], ng), ng)
        expected = (expected[0] or original_ref[0] or check_ref[0],
                    expected[1] + original_ref[1] + check_ref[1],
                    expected[2] + original_ref[2] + check_ref[2])
        actual = (actual[0] or original_ng[0] or check_ng[0],
                  actual[1] + original_ng[1] + check_ng[1],
                  actual[2] + original_ng[2] + check_ng[2])
    if command == "replace-clone":
        old = replace_oids[0]
        clone_ref = os.path.join(root, "ref", "clone")
        clone_ng = os.path.join(root, "ngit", "clone")
        original_ref = normalize(run(["git", "--no-replace-objects", "cat-file", "-p", old], clone_ref), clone_ref)
        original_ng = normalize(run([NGIT, "--no-replace-objects", "cat-file", "-p", old], clone_ng), clone_ng)
        check_ref = normalize(run(["git", "fsck", "--full"], clone_ref), clone_ref)
        check_ng = normalize(run([NGIT, "fsck", "--full"], clone_ng), clone_ng)
        expected = (expected[0] or original_ref[0] or check_ref[0],
                    expected[1] + original_ref[1] + check_ref[1],
                    expected[2] + original_ref[2] + check_ref[2])
        actual = (actual[0] or original_ng[0] or check_ng[0],
                  actual[1] + original_ng[1] + check_ng[1],
                  actual[2] + original_ng[2] + check_ng[2])
    # A dry run of git leaves the tree objects of the index; ngit writes nothing.
    flags = (command in ("bugreport", "diagnose"), command in ("replace-gc", "replace-repack"),
             False, argv[0] == "commit" and "--dry-run" in argv)
    same_tree = state(ref, *flags) == state(ng, *flags)
    if command == "replace-clone":
        same_tree = (same_tree and
                     state(os.path.join(root, "ref", "clone"), False, True, True) ==
                     state(os.path.join(root, "ngit", "clone"), False, True, True))
    if command == "replace-edit":
        ENV.pop("GIT_EDITOR", None)
    if command == "tag-trailer":
        ENV.pop("GIT_COMMITTER_DATE", None)
    if command == "add-options":
        ENV.pop("GIT_EDITOR", None)
    if command == "column":
        ENV.pop("COLUMNS", None)
    if command == "bugreport":
        ENV.pop("GIT_EDITOR", None)
    return argv, expected, actual, same_tree, root


def one_seed(seed, ngit, cases, keep, commands):
    global NGIT
    NGIT = ngit
    rng = random.Random(seed)
    failed = 0
    for case in range(cases):
        root = tempfile.mkdtemp(prefix="ngit-small-")
        argv, want, got, same_tree, root = command_case(rng, root, case, commands)
        if want != got or not same_tree:
            failed += 1
            print("seed %d case %d: %s" % (seed, case, " ".join(map(repr, argv))))
            if want != got:
                print("  git:  status=%d stdout=%r stderr=%r" % (want[0], want[1][:200], want[2][:200]))
                print("  ngit: status=%d stdout=%r stderr=%r" % (got[0], got[1][:200], got[2][:200]))
            if not same_tree:
                print("  repository differs")
            if keep:
                print("  kept " + root)
            else:
                shutil.rmtree(root)
        else:
            shutil.rmtree(root)
    return cases, failed


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--cases", type=int, default=20)
    parser.add_argument("--commands", default="init-db,stage,fsck-objects,column,check-mailmap,for-each-repo,hook,request-pull,help,refs,refs-verify-populated,bugreport,diagnose,replace,replace-read,replace-read-disabled,replace-convert,replace-edit,replace-fsck,replace-gc,replace-repack,replace-clone,tag-trailer,commit-options,add-options,check-attr-source,ls-files-format,name-rev-all")
    parser.add_argument("--keep", action="store_true")
    a = parser.parse_args()
    seeds = []
    for part in a.seeds.split(","):
        lo, _, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi or lo) + 1))
    if not seeds or a.cases < 1:
        print("small-random: 0 cases requested", file=sys.stderr)
        return 2
    ngit = os.path.abspath(a.ngit)
    commands = a.commands.split(",")
    start = time.time()
    seed_count = total = failed = 0
    while seed_count < len(seeds) or a.seconds:
        if a.seconds and time.time() - start >= a.seconds:
            break
        seed = seeds[seed_count] if seed_count < len(seeds) else seeds[-1] + seed_count - len(seeds) + 1
        cases, bad = one_seed(seed, ngit, a.cases, a.keep, commands)
        seed_count += 1
        total += cases
        failed += bad
    print("%d seeds, %d cases, %d differences" % (seed_count, total, failed))
    return 1 if not total or failed else 0


if __name__ == "__main__":
    sys.exit(main())
