#!/usr/bin/env python3
"""Differential randomized tests for ngit's merge-related commands.

Usage: merge-random.py NGIT --seeds S (--seconds N | --cases N) [--keep]
The first slice exercises rerere commands. Later merge slices use the same
fresh-repository, output, and repository-state comparison machinery.
"""
import argparse
import os
import re
import random
import shutil
import subprocess
import sys
import tempfile
import time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1", GIT_TEMPLATE_DIR="",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x",
           GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000")


def run(argv, cwd, env, data=None):
    p = subprocess.run(argv, cwd=cwd, env=env,
                       stdin=subprocess.DEVNULL if data is None else None,
                       input=data, capture_output=True, timeout=60)
    return p.returncode, p.stdout, p.stderr


def snapshot(root):
    """Capture refs, objects, index, and work tree from the complete repo."""
    result = {}
    rc, index, err = run(["git", "ls-files", "--stage", "--resolve-undo", "-z"], root, ENV)
    if rc:
        raise RuntimeError("git ls-files: " + err.decode("utf-8", "replace"))
    result["<index-entries>"] = index
    for base, dirs, files in os.walk(root, topdown=True, followlinks=False):
        relbase = os.path.relpath(base, root)
        for name in dirs + files:
            path = os.path.join(base, name)
            rel = os.path.normpath(os.path.join(relbase, name))
            if rel == os.path.join(".git", "index"):
                continue
            if os.path.islink(path):
                result[rel] = ("link", os.readlink(path))
            elif os.path.isfile(path):
                with open(path, "rb") as f:
                    data = re.sub(rb"\.merge_file_[A-Za-z0-9]{6}",
                                  b".merge_file_RANDOM", f.read())
                    result[rel] = ("file", os.stat(path).st_mode & 0o111, data)
            elif os.path.isdir(path):
                result[rel] = ("dir", os.stat(path).st_mode & 0o777)
    return result


def git(cwd, *args, check=True):
    rc, out, err = run(["git", *args], cwd, ENV)
    if check and rc:
        raise RuntimeError("git %s: %s" % (" ".join(args), err.decode("utf-8", "replace")))
    return rc, out, err


def make_template(root, rng, number):
    repo = os.path.join(root, "template-%d" % number)
    os.mkdir(repo)
    object_format = "sha256" if number % 7 == 0 else "sha1"
    git(repo, "init", "-q", "-b", "main", "--object-format=" + object_format)
    git(repo, "config", "user.name", "A")
    git(repo, "config", "user.email", "a@x")
    git(repo, "config", "rerere.enabled", rng.choice(["true", "true", "false"]))
    git(repo, "config", "rerere.autoupdate", rng.choice(["true", "false"]))
    for key, values in {
        "merge.conflictStyle": ["merge", "diff3", "zdiff3"],
        "merge.stat": ["true", "false"],
        "merge.log": ["true", "false", "3"],
        "merge.ff": ["true", "false", "only"],
        "merge.verbosity": ["0", "1", "5"],
        "merge.branchdesc": ["true", "false"],
        "merge.suppressDest": ["main", "topic/*"],
        "merge.renormalize": ["true", "false"],
        "merge.renames": ["true", "false"],
        "merge.renameLimit": ["1", "20"],
        "merge.directoryRenames": ["true", "false", "conflict"],
    }.items():
        git(repo, "config", key, rng.choice(values))
    driver = rng.choice(["none", "attribute", "set", "unset", "default"])
    if driver != "none":
        commands = ["cp %B %A", "printf %P >/dev/null; cp %B %A",
                    "test %L -gt 0 && cp %B %A", "cp %B %A; exit 1"]
        git(repo, "config", "merge.custom.driver", rng.choice(commands))
        git(repo, "config", "merge.custom.name", "random custom driver")
        git(repo, "config", "merge.custom.recursive", rng.choice(["text", "binary", "union"]))
        if driver == "attribute":
            with open(os.path.join(repo, ".gitattributes"), "w", encoding="utf-8") as f:
                f.write("f merge=custom\n")
        elif driver == "set":
            with open(os.path.join(repo, ".gitattributes"), "w", encoding="utf-8") as f:
                f.write("f merge\n")
        elif driver == "unset":
            with open(os.path.join(repo, ".gitattributes"), "w", encoding="utf-8") as f:
                f.write("f -merge\n")
        elif driver == "default":
            git(repo, "config", "merge.default", "custom")
    paths = ["f", "space name", "utf8-é", "sub/file"]
    for path in paths:
        full = os.path.join(repo, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w", encoding="utf-8") as f:
            f.write("base-%d\n" % number)
    git(repo, "add", "-A")
    git(repo, "commit", "-q", "-m", "base")
    git(repo, "checkout", "-q", "-b", "side")
    for path in paths:
        with open(os.path.join(repo, path), "w", encoding="utf-8") as f:
            f.write("theirs-%d\n" % number)
    git(repo, "commit", "-qam", "theirs")
    git(repo, "checkout", "-q", "main")
    for path in paths:
        with open(os.path.join(repo, path), "w", encoding="utf-8") as f:
            f.write("ours-%d\n" % number)
    git(repo, "commit", "-qam", "ours")
    return repo


def compare_result(command, args, expected, actual, gitrepo, ngitrepo):
    left, right = snapshot(gitrepo), snapshot(ngitrepo)
    if expected != actual:
        return command, args, expected, actual
    for name in sorted(set(left) | set(right)):
        if left.get(name) != right.get(name):
            return command + " state " + name, args, expected, actual
    return None


def compare(ngit, template, root, seed, case, rng):
    gitrepo = os.path.join(root, "git-%d" % case)
    ngitrepo = os.path.join(root, "ngit-%d" % case)
    shutil.copytree(template, gitrepo, symlinks=True)
    shutil.copytree(template, ngitrepo, symlinks=True)
    home = os.path.join(root, "home-%d" % case)
    os.mkdir(home)
    env = dict(ENV, HOME=home)
    if case % 23 == 0:
        source = rng.choice(["original", "space name", "café"])
        target = rng.choice(["renamed", "new name", "déplacé"])
        lines = [f"rename source {i}\n" for i in range(20)]
        for repo in (gitrepo, ngitrepo):
            with open(os.path.join(repo, source), "w", encoding="utf-8") as stream:
                stream.writelines(lines)
            git(repo, "add", "--", source)
            git(repo, "commit", "-qm", "rename base")
            git(repo, "mv", "--", source, target)
            with open(os.path.join(repo, target), "w", encoding="utf-8") as stream:
                stream.writelines(lines[:8] + ["edited\n"] + lines[9:])
            git(repo, "commit", "-qam", "move and edit")
            with open(os.path.join(repo, ".gitattributes"), "a", encoding="utf-8") as stream:
                stream.write("* (invalid)\n")
        args = ["merge-tree", "--merge-base=HEAD^", "HEAD", "HEAD"]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("equal-side rename attributes", args, expected, actual,
                              gitrepo, ngitrepo)
    if case % 23 == 1:
        retained = rng.choice(["retained", "retained file", "gardé"])
        stamp = int(time.time()) + 3600
        for repo in (gitrepo, ngitrepo):
            kept_path = os.path.join(repo, retained)
            attrs = os.path.join(repo, ".gitattributes")
            with open(kept_path, "w", encoding="utf-8") as stream:
                stream.write("unchanged\n")
            with open(attrs, "w", encoding="utf-8") as stream:
                stream.write("# clean attributes\n")
            git(repo, "add", "--", retained, ".gitattributes")
            git(repo, "commit", "-qm", "prepare index refresh")
            os.utime(kept_path, (stamp, stamp))
            git(repo, "update-index", "--refresh")
            oid = git(repo, "rev-parse", "HEAD:.gitattributes")[1].strip().decode("ascii")
            git(repo, "update-index", "--force-remove", "--", ".gitattributes")
            stages = f"100644 {oid} 1\t.gitattributes\n100644 {oid} 2\t.gitattributes\n"
            assert run(["git", "update-index", "--index-info"], repo, env, stages.encode())[0] == 0
            with open(attrs, "w", encoding="utf-8") as stream:
                stream.write("* (invalid)\n")
        args = rng.choice([["cherry-pick", "HEAD"], ["revert", "HEAD"],
                           ["reset", "-q", "--hard", "HEAD"]])
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("unmerged index refresh", args, expected, actual,
                              gitrepo, ngitrepo)
    if case % 23 == 2:
        path = rng.choice(["link", "shared link", "lién"])
        added = rng.choice(["added", "another file", "ajouté"])
        targets = rng.sample(["left", "right", "other"], 2)
        for repo in (gitrepo, ngitrepo):
            git(repo, "branch", "octopus-base", "HEAD^")
            git(repo, "switch", "-qc", "first", "octopus-base")
            with open(os.path.join(repo, added), "w", encoding="utf-8") as stream:
                stream.write("a clean head\n")
            git(repo, "add", "--", added)
            git(repo, "commit", "-qm", "clean head")
            for branch, target in zip(("right", "left"), targets):
                git(repo, "switch", "-qc", branch, "octopus-base")
                os.symlink(target, os.path.join(repo, path))
                git(repo, "add", "--", path)
                git(repo, "commit", "-qm", branch)
        args = ["merge", "-s", "octopus", "first", "right"]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("octopus accepted interim tree", args, expected, actual,
                              gitrepo, ngitrepo)
    if case % 23 == 3:
        operation = rng.choice(["edit", "rename", "unmerged"])
        old = os.path.join("first-dir", rng.choice(["file", "a file", "café"]))
        new = os.path.join("second-dir", rng.choice(["destination", "new file", "déplacé"]))
        for repo in (gitrepo, ngitrepo):
            for directory in ("first-dir", "second-dir"):
                os.mkdir(os.path.join(repo, directory))
            with open(os.path.join(repo, old), "w", encoding="utf-8") as stream:
                stream.write("a staged file\n")
            git(repo, "add", "--", old)
            git(repo, "commit", "-qm", "stat base")
            if operation == "rename":
                git(repo, "mv", "--", old, new)
            elif operation == "edit":
                with open(os.path.join(repo, old), "w", encoding="utf-8") as stream:
                    stream.write("a changed file\n")
                git(repo, "add", "--", old)
            else:
                oid = git(repo, "rev-parse", f"HEAD:{old}")[1].strip().decode()
                git(repo, "update-index", "--force-remove", "--", old)
                records = "".join(f"100644 {oid} {stage}\t{old}\n" for stage in (1, 2))
                assert run(["git", "update-index", "--index-info"], repo, env, records.encode())[0] == 0
            for directory, word in (("", "root"), ("first-dir", "first"), ("second-dir", "second")):
                with open(os.path.join(repo, directory, ".gitattributes"), "w", encoding="utf-8") as stream:
                    stream.write(f"* ({word})\n")
        args = ["diff", "--cached", rng.choice(["--stat", "--shortstat", "--numstat"])]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("staged stat attribute contexts", args, expected, actual,
                              gitrepo, ngitrepo)
    if case % 23 == 4:
        source = rng.choice(["source", "rename source", "original-é"])
        destination = rng.choice(["destination", "new name", "renamed-é"])
        collision = rng.choice(["shared", "destination", "modified-source"])
        lines = [f"rename source {n}\n".encode() for n in range(20)]
        edited = rng.randrange(len(lines))
        for repo in (gitrepo, ngitrepo):
            git(repo, "checkout", "-qb", "rename-limit-base", "HEAD^")
            git(repo, "config", "merge.default", "text")
            with open(os.path.join(repo, source), "wb") as f:
                f.writelines(lines)
            git(repo, "add", "--", source)
            git(repo, "commit", "-qm", "rename base")
            git(repo, "checkout", "-qb", "rename-limit-peer")
            git(repo, "mv", "--", source, destination)
            with open(os.path.join(repo, destination), "wb") as f:
                f.writelines(lines[:edited] + [b"rename edit\n"] + lines[edited + 1:])
            with open(os.path.join(repo, "rename-decoy"), "wb") as f:
                f.write(b"separate addition\n")
            git(repo, "add", "--", destination, "rename-decoy")
            git(repo, "commit", "-qm", "rename source")
            git(repo, "checkout", "-q", "rename-limit-base")
            path, content = {
                "shared": ("rename-decoy", b"separate addition\n"),
                "destination": (destination, b"independent addition\n"),
                "modified-source": (source, b"source modified in current head\n"),
            }[collision]
            with open(os.path.join(repo, path), "wb") as f:
                f.write(content)
            git(repo, "add", "--", path)
            git(repo, "commit", "-qm", "other head")
        args = ["-c", "merge.renameLimit=1", "merge", "--no-edit", "rename-limit-peer"]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("rename limit source relevance", args, expected, actual,
                              gitrepo, ngitrepo)
    if case % 23 == 5:
        path = rng.choice(["extra", "space name extra", "ajout-é"])
        sibling = rng.choice([False, True])
        for repo in (gitrepo, ngitrepo):
            git(repo, "checkout", "-qb", "modify-delete-base", "HEAD^")
            git(repo, "config", "merge.default", "text")
            file = os.path.join(repo, path)
            with open(file, "wb") as f:
                f.write(b"original data\n")
            git(repo, "add", "--", path)
            git(repo, "commit", "-qm", "modify/delete base")
            git(repo, "checkout", "-qb", "modify-delete-peer")
            with open(file, "wb") as f:
                f.write(b"incoming edit\n")
            git(repo, "commit", "-qam", "modify")
            git(repo, "checkout", "-q", "modify-delete-base")
            git(repo, "rm", "--", path)
            git(repo, "commit", "-qm", "delete")
            with open(file, "wb") as f:
                f.write(b"untracked original\n")
            if sibling:
                os.symlink("missing", file + "~modify-delete-peer")
        args = rng.choice([["merge", "-s", "recursive", "modify-delete-peer"],
                           ["merge-recursive-theirs", "--", "HEAD", "modify-delete-peer"]])
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("untracked modify/delete", args, expected, actual,
                              gitrepo, ngitrepo)
    if case % 23 == 6:
        path = rng.choice(["extra text", "new note", "café note"])
        has_base = rng.choice([False, True])
        for repo in (gitrepo, ngitrepo):
            git(repo, "checkout", "-qb", "attributes-base", "HEAD^")
            attr = os.path.join(repo, ".gitattributes")
            for driver in ("base", "left", "right"):
                git(repo, "config", f"merge.rn-{driver}.driver",
                    f"echo {driver} %P >&2; cp %B %A")
            if has_base:
                with open(attr, "wb") as f:
                    f.write(b"* merge=rn-base\n")
            else:
                git(repo, "rm", "--ignore-unmatch", "--", ".gitattributes")
            with open(os.path.join(repo, path), "wb") as f:
                f.write(b"merge ancestor\n")
            git(repo, "add", "--all")
            git(repo, "commit", "-qm", "attribute base")
            git(repo, "branch", "renormalize-start")
            for branch, name in (("renormalize-right", "right"), ("renormalize-left", "left")):
                git(repo, "checkout", "-qb", branch, "renormalize-start")
                with open(attr, "w", encoding="utf-8") as f:
                    f.write(f"* merge=rn-{name}\n")
                with open(os.path.join(repo, path), "w", encoding="utf-8") as f:
                    f.write(f"{name} modification\n")
                git(repo, "add", "--all")
                git(repo, "commit", "-qm", name)
        args = ["-c", "merge.renormalize=true", "merge-tree", "renormalize-left", "renormalize-right"]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("renormalized attribute stages", args, expected, actual,
                              gitrepo, ngitrepo)
    if case % 23 == 7:
        source = rng.choice(["note", "rename note", "original-é"])
        target = rng.choice(["target", "target note", "destiné"])
        edited = rng.choice([False, True])
        for repo in (gitrepo, ngitrepo):
            git(repo, "checkout", "-qb", "split-base", "HEAD^")
            git(repo, "config", "merge.default", "text")
            with open(os.path.join(repo, source), "wb") as f:
                f.write(b"common content\n")
            git(repo, "add", "--", source)
            git(repo, "commit", "-qm", "rename ancestor")
            git(repo, "checkout", "-qb", "split-peer")
            git(repo, "mv", "--", source, target)
            os.mkdir(os.path.join(repo, "split-child"))
            descendant = os.path.join("split-child", source)
            shutil.copyfile(os.path.join(repo, target), os.path.join(repo, descendant))
            if edited:
                with open(os.path.join(repo, target), "wb") as f:
                    f.write(b"independent addition\n")
            git(repo, "add", "--", target, descendant)
            git(repo, "commit", "-qm", "split destinations")
            git(repo, "checkout", "-q", "split-base")
            git(repo, "mv", "--", source, target)
            git(repo, "commit", "-qm", "local rename")
        strategy = "recursive" if edited else rng.choice(["ort", "recursive"])
        args = ["merge", "-s", strategy, "--no-edit", "split-peer"]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("split rename and independent addition", args, expected, actual,
                              gitrepo, ngitrepo)
    if rng.random() < 0.025:
        topic = rng.choice(["orphan", "topic/orphan"])
        for repo in (gitrepo, ngitrepo):
            git(repo, "switch", "-q", "--orphan", topic)
            with open(os.path.join(repo, "orphan-file"), "wb") as f:
                f.write(b"unrelated history\n")
            git(repo, "add", "orphan-file")
            git(repo, "commit", "-qm", "unrelated ancestor")
            git(repo, "switch", "-q", "main")
            git(repo, "config", "merge.ff", "true")
        args = ["merge", "-s", "octopus", "-s", "ours", "--allow-unrelated-histories",
                "side", topic]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("octopus fallback", args, expected, actual, gitrepo, ngitrepo)
    if rng.random() < 0.035:
        bases = rng.choice([["HEAD^", "HEAD"], ["HEAD", "side"],
                            ["side", "HEAD"], ["HEAD^", "HEAD^"]])
        args = ["merge-resolve", *bases, "--", "HEAD", "side"]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("resolve with multiple bases", args, expected, actual,
                              gitrepo, ngitrepo)
    if rng.random() < 0.06:
        directory = rng.choice(["patch-dir", "patch dir", "patch-é/deep"])
        path = directory + "/" + rng.choice(["f", "space name", "é"])
        attrs = directory + "/.gitattributes"
        rule, no_rule = b"* text eol=crlf\n", b"# no checkout rule\n"
        old_rule, new_rule = rng.choice([(rule, no_rule), (no_rule, rule)])
        # Exercise both timestamp relationships with the same preconditions
        # in the twins, regardless of when Git writes their index files.
        racy = case % 2 == 0
        stamp = int(time.time()) + 3600 if racy else 1700000000
        for repo in (gitrepo, ngitrepo):
            os.makedirs(os.path.join(repo, directory))
            for name, data in ((attrs, old_rule), (path, b"before\n")):
                filename = os.path.join(repo, name)
                with open(filename, "wb") as stream:
                    stream.write(data)
                os.utime(filename, (stamp, stamp))
            git(repo, "add", "--", directory)
            git(repo, "commit", "-qm", "patch base")
            git(repo, "update-index", "--refresh")
        patchrepo = os.path.join(root, "patch-%d" % case)
        shutil.copytree(gitrepo, patchrepo, symlinks=True)
        for name, data in ((attrs, new_rule), (path, b"after\n")):
            with open(os.path.join(patchrepo, name), "wb") as stream:
                stream.write(data)
        git(patchrepo, "commit", "-qam", "change checkout rule")
        patch = git(patchrepo, "format-patch", "--stdout", "-1")[1]
        args = ["am", "-3"]
        expected = run(["git", *args], gitrepo, env, patch)
        actual = run([ngit, *args], ngitrepo, env, patch)
        return compare_result("am checkout attributes", args, expected, actual, gitrepo, ngitrepo)
    if rng.random() < 0.06:
        settings = rng.choice(["true", "false", None])
        if settings is not None:
            for repo in (gitrepo, ngitrepo):
                git(repo, "config", "rerere.enabled", settings)
        options = rng.choice([[], ["--rerere-auto"], ["--no-rerere-autoupdate"],
                              ["status"], ["remaining"], ["--unknown"]])
        if rng.getrandbits(1):
            options.append("--help-all")
        else:
            options.insert(0, "--help-all")
        args = ["rerere", *options]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("rerere help-all", args, expected, actual, gitrepo, ngitrepo)
    if rng.random() < 0.06:
        path = rng.choice(["f", "space name", "utf8-é", "sub/file"])
        blobs = [git(gitrepo, "rev-parse", tree + ":" + path)[1].strip().decode("ascii")
                 for tree in ("main", "main^", "side")]
        args = ["merge-file", "--object-id"]
        if rng.getrandbits(1):
            args.append("-p")
        favor = rng.choice([None, "--ours", "--theirs", "--union"])
        if favor:
            args.append(favor)
        args += blobs
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("merge-file object ID", args, expected, actual, gitrepo, ngitrepo)
    if rng.random() < 0.18:
        base = git(gitrepo, "rev-parse", "main^")[1].strip().decode("ascii")
        side = git(gitrepo, "rev-parse", "side")[1].strip().decode("ascii")
        replay_case = rng.choice(["onto", "contained", "advance", "multi", "exclude", "empty",
                                  "symmetric", "negation", "pathspec", "invalid"])
        if replay_case == "onto":
            replay_args = ["replay", "--onto", base, "%s..%s" % (base, side)]
        elif replay_case == "contained":
            replay_args = ["replay", "--contained", "--onto", "main",
                           "%s..%s" % (base, side)]
        elif replay_case == "advance":
            replay_args = ["replay", "--advance", "main", "%s..%s" % (base, side)]
        elif replay_case == "multi":
            replay_args = ["replay", "--onto", base, "%s..main" % base, "%s..side" % base]
        elif replay_case == "exclude":
            replay_args = ["replay", "--onto", base, "side", "^" + base]
        elif replay_case == "symmetric":
            replay_args = ["replay", "--advance", "main", "%s...side" % base]
        elif replay_case == "negation":
            replay_args = ["replay", "--onto", base, "side", "--not", base]
        elif replay_case == "pathspec":
            replay_args = ["replay", "--onto", base, "%s..side" % base, "--",
                           rng.choice(["f", "sub", "missing/output"])]
        elif replay_case == "invalid":
            replay_args = ["replay", "--onto", "main", rng.choice(["bad-revision", "--unknown"])]
        else:
            replay_args = ["replay", "--onto", "main", "side..side"]
        expected = run(["git", *replay_args], gitrepo, env)
        actual = run([ngit, *replay_args], ngitrepo, env)
        if expected != actual:
            return "replay command", replay_args, expected, actual
        left, right = snapshot(gitrepo), snapshot(ngitrepo)
        if left != right:
            names = sorted(set(left) | set(right))
            changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
            return "replay state " + changed, replay_args, expected, actual
        return None
    if rng.random() < 0.1:
        head = git(gitrepo, "rev-parse", "side")[1].strip().decode("ascii")
        source = rng.choice([".", "../remote"])
        record = (head + "\t\tbranch 'side' of " + source + "\n").encode("utf-8")
        for repo in (gitrepo, ngitrepo):
            git(repo, "config", "merge.branchdesc", "true")
            git(repo, "config", "branch.side.description", "First line\n\nLast line ")
            with open(os.path.join(repo, "FETCH_INPUT"), "wb") as f:
                f.write(record)
        helper_args = rng.choice([["-F", "FETCH_INPUT"], ["--file=FETCH_INPUT"],
                                  ["-m", "custom", "-F", "FETCH_INPUT"],
                                  ["--no-log", "-F", "FETCH_INPUT"],
                                  ["--log", "-F", "FETCH_INPUT"]])
        expected = run(["git", "fmt-merge-msg", *helper_args], gitrepo, env)
        actual = run([ngit, "fmt-merge-msg", *helper_args], ngitrepo, env)
        if expected != actual:
            return "fmt-merge-msg helper", helper_args, expected, actual
        return None
    if rng.random() < 0.1:
        helper_args, data = rng.choice([
            (["--write-tree", "main", "side"], None),
            (["--write", "main", "side"], None),
            (["--trivial", "main~1", "main", "side"], None),
            (["--m", "main", "side"], None),
            (["--no-m", "main", "side"], None),
            (["--help-all", "main", "side"], None),
            (["-z", "--name-only", "--messages", "main", "side"], None),
            (["--merge-base", "main~1", "main", "side"], None),
            (["--trivial-merge", "main~1", "main", "side"], None),
            (["-X", "ours", "main", "side"], None),
            (["--stdin"], b"main side\nmain~1 -- main side\nmain main\n"),
            (["--stdin", "-z", "--name-only"], b"main side\nmain~1 -- main side\n"),
            (["--stdin", "--no-messages"], b"main main\r\nside main\r\n"),
            (["--write-tree", "-Xdiff-algorithm=default", "main", "side"], None),
            (["--write-tree", "-Xfind-renames=bad", "main", "side"], None),
            (["--write-tree", "-Xsubtree", "main", "side"], None),
            (["--write-tree", "-Xsubtree=sub", "main", "side"], None),
            (["--stdin"], b"")])
        expected = run(["git", "merge-tree", *helper_args], gitrepo, env, data)
        actual = run([ngit, "merge-tree", *helper_args], ngitrepo, env, data)
        if expected != actual:
            return "merge-tree helper", helper_args, expected, actual
        left, right = snapshot(gitrepo), snapshot(ngitrepo)
        if left != right:
            names = sorted(set(left) | set(right))
            changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
            return "merge-tree state " + changed, helper_args, expected, actual
        return None
    if rng.random() < 0.1:
        helper_args = rng.choice([[], ["-h"], ["base", "--", "HEAD", "side"],
                                  ["unknown-option"], ["base", "--", "HEAD"]])
        expected = run(["git", "merge-ours", *helper_args], gitrepo, env)
        actual = run([ngit, "merge-ours", *helper_args], ngitrepo, env)
        if expected != actual:
            return "merge-ours helper", helper_args, expected, actual
        left, right = snapshot(gitrepo), snapshot(ngitrepo)
        if left != right:
            names = sorted(set(left) | set(right))
            changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
            return "merge-ours state " + changed, helper_args, expected, actual
        return None
    if rng.random() < 0.1:
        command = rng.choice(["merge-recursive", "merge-recursive-ours",
                              "merge-recursive-theirs", "merge-resolve",
                              "merge-octopus", "merge-subtree"])
        variants = [["main~1", "--", "main", "side"], ["-h"], [],
                    ["main~1", "main", "side"], ["missing", "--", "main", "side"]]
        if command == "merge-octopus":
            variants.append(["main~1", "--", "main", "main", "side"])
        helper_args = rng.choice(variants)
        expected = run(["git", command, *helper_args], gitrepo, env)
        actual = run([ngit, command, *helper_args], ngitrepo, env)
        if expected != actual:
            return command + " helper", helper_args, expected, actual
        left, right = snapshot(gitrepo), snapshot(ngitrepo)
        if left != right:
            names = sorted(set(left) | set(right))
            changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
            return command + " state " + changed, helper_args, expected, actual
        return None
    if rng.random() < 0.08:
        setting = rng.choice(['-s "ours"', '--no-ff --stat', '-m "configured message"',
                              '--cleanup=scissors', '--squash --no-ff'])
        for repo in (gitrepo, ngitrepo):
            git(repo, "config", "branch.main.mergeOptions", setting)
        args = ["merge", "--no-edit", "side"]
        expected = run(["git", *args], gitrepo, env)
        actual = run([ngit, *args], ngitrepo, env)
        return compare_result("branch merge options", args, expected, actual, gitrepo, ngitrepo)
    if rng.random() < 0.12:
        # A merge-index call is meaningful only with unmerged stages.
        expected_merge = run(["git", "-c", "merge.ff=false", "merge", "side"], gitrepo, env)
        actual_merge = run([ngit, "-c", "merge.ff=false", "merge", "side"], ngitrepo, env)
        if expected_merge != actual_merge:
            return "merge-index fixture", ["merge", "side"], expected_merge, actual_merge
        helper_args = rng.choice([["true", "-a"], ["false", "-a"],
                                  ["-q", "false", "-a"], ["-o", "false", "-a"],
                                  ["true", "--", "f"], ["true", "--", "missing"],
                                  ["-h"]])
        expected_args = ["git", "merge-index", *helper_args]
        actual_args = [ngit, "merge-index", *helper_args]
        expected = run(expected_args, gitrepo, env)
        actual = run(actual_args, ngitrepo, env)
        if expected != actual:
            return "merge-index helper", helper_args, expected, actual
        left, right = snapshot(gitrepo), snapshot(ngitrepo)
        if left != right:
            names = sorted(set(left) | set(right))
            changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
            return "merge-index state " + changed, helper_args, expected, actual
        return None
    if rng.random() < 0.12:
        expected_merge = run(["git", "-c", "merge.ff=false", "merge", "side"], gitrepo, env)
        actual_merge = run([ngit, "-c", "merge.ff=false", "merge", "side"], ngitrepo, env)
        if expected_merge != actual_merge:
            return "merge-one-file fixture", ["merge", "side"], expected_merge, actual_merge
        rc, raw, err = run(["git", "ls-files", "--stage", "-z"], gitrepo, env)
        records = {}
        for record in raw.split(b"\0"):
            if not record:
                continue
            metadata, path = record.split(b"\t", 1)
            mode, oid, stage = metadata.split()
            records.setdefault(path.decode("utf-8"), {})[int(stage)] = (oid.decode(), mode.decode())
        path = "f"
        values = [records.get(path, {}).get(i, ("", "")) for i in (1, 2, 3)]
        merge_one_args = [values[0][0], values[1][0], values[2][0], path,
                          values[0][1], values[1][1], values[2][1]]
        expected = run(["git", "merge-one-file", *merge_one_args], gitrepo, env)
        actual = run([ngit, "merge-one-file", *merge_one_args], ngitrepo, env)
        if expected != actual:
            return "merge-one-file helper", merge_one_args, expected, actual
        left, right = snapshot(gitrepo), snapshot(ngitrepo)
        if left != right:
            names = sorted(set(left) | set(right))
            changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
            return "merge-one-file state " + changed, merge_one_args, expected, actual
        return None
    if rng.random() < 0.4:
        rrflag = rng.choice([[], ["--rerere-autoupdate"], ["--no-rerere-autoupdate"]])
        strategies = rng.choice([[], [], ["-s", "ours", "-s", "ort"],
                                 ["-s", "ort", "-s", "ours"],
                                 ["--strategy=ort", "--strategy=ort"],
                                 ["-s", "subtree"],
                                 ["-s", "recursive", "-s", "ort"]])
        xopts = rng.choice([[], [], ["-X", "ours"], ["-Xtheirs"],
                            ["-X", "no-renames"], ["-Xfind-renames=20%"],
                            ["-Xrename-threshold=50%"], ["-X", "patience"],
                            ["-X", "renormalize"], ["-Xno-renormalize"],
                            ["-Xdiff-algorithm=histogram"], ["-Xignore-space-change"],
                            ["-Xignore-all-space"], ["-Xignore-space-at-eol"],
                            ["-Xignore-cr-at-eol"], ["-Xsubtree"],
                            ["-Xsubtree=sub"]])
        merge_args = ["merge", *rrflag, *strategies, *xopts, "side"]
        expected = run(["git", *merge_args], gitrepo, env)
        actual = run([ngit, *merge_args], ngitrepo, env)
        if expected != actual:
            return "merge command", merge_args, expected, actual
        left, right = snapshot(gitrepo), snapshot(ngitrepo)
        if left != right:
            names = sorted(set(left) | set(right))
            changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
            return "merge state " + changed, merge_args, expected, actual
        return None
    rc, _, err = run(["git", "-c", "merge.ff=false", "merge", "side"], gitrepo, env)
    if rc not in (0, 1):
        return "fixture git merge", ["merge", "side"], (rc, b"", err), (0, b"", b"")
    rc, _, err = run(["git", "-c", "merge.ff=false", "merge", "side"], ngitrepo, env)
    if rc not in (0, 1):
        return "fixture ngit merge", ["merge", "side"], (0, b"", b""), (rc, b"", err)
    verb = rng.choice(["", "clear", "forget", "diff", "status", "remaining", "gc",
                       "unknown", "status extra"])
    opts = rng.choice([[], ["--rerere-autoupdate"], ["--no-rerere-autoupdate"],
                       ["--rerere"], ["--no-rer"], ["-h"], ["--bad-option"]])
    paths = rng.choice([[], ["f"], ["space name"], ["utf8-é"], ["sub"], ["."], ["missing"]])
    args = ([verb] if verb else []) + opts
    if verb == "forget":
        args += paths
    if verb == "status extra":
        args = ["status", "extra"]
    expected = run(["git", "rerere", *args], gitrepo, env)
    actual = run([ngit, "rerere", *args], ngitrepo, env)
    # Diagnostics that name the repository are normalized before comparison.
    def clean(out, err, path):
        return (out.replace(path.encode(), b"<repo>"), err.replace(path.encode(), b"<repo>"))
    eout, eerr = clean(expected[1], expected[2], gitrepo)
    aout, aerr = clean(actual[1], actual[2], ngitrepo)
    if expected[0] != actual[0] or eout != aout or eerr != aerr:
        return "command", args, expected, actual
    left, right = snapshot(gitrepo), snapshot(ngitrepo)
    if left != right:
        names = sorted(set(left) | set(right))
        changed = next((name for name in names if left.get(name) != right.get(name)), "unknown")
        return "state " + changed, args, expected, actual
    return None


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", required=True)
    limits = parser.add_mutually_exclusive_group(required=True)
    limits.add_argument("--seconds", type=float)
    limits.add_argument("--cases", type=int)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    ngit = os.path.abspath(args.ngit)
    # Keep test repositories outside the product and runtime checkouts.
    root = tempfile.mkdtemp(prefix="ngit-merge-random-")
    os.chdir(root)
    home = os.path.join(root, "home")
    os.mkdir(home)
    ENV["HOME"] = home
    seeds = []
    for part in args.seeds.split(","):
        lo, sep, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi if sep else lo) + 1))
    if not seeds:
        print("FAIL no seeds supplied", flush=True)
        return 1
    deadline = (time.monotonic() + max(0, args.seconds)
                if args.seconds is not None else float("inf"))
    limit = args.cases if args.cases is not None else float("inf")
    cases = failures = 0
    failure_causes = {}
    kept = False
    try:
        next_seed = seeds[0]
        while cases < limit and time.monotonic() < deadline:
            seed = next_seed
            next_seed += 1
            rng = random.Random(seed)
            template = make_template(root, rng, seed)
            for local_case in range(20):
                if cases >= limit or time.monotonic() >= deadline:
                    break
                case = cases
                result = compare(ngit, template, root, seed, case, rng)
                if result:
                    failures += 1
                    cause = result[0].split(" state ", 1)[0]
                    failure_causes.setdefault(cause,
                                              (seed, local_case, result[1], result[2], result[3]))
                    if args.keep:
                        kept = True
                    else:
                        for prefix in ("git-%d" % case, "ngit-%d" % case, "home-%d" % case):
                            shutil.rmtree(os.path.join(root, prefix), ignore_errors=True)
                else:
                    for prefix in ("git-%d" % case, "ngit-%d" % case, "home-%d" % case):
                        shutil.rmtree(os.path.join(root, prefix), ignore_errors=True)
                cases += 1
            shutil.rmtree(template)
        if cases == 0:
            print("FAIL seed=%s case=0 no cases ran" % args.seeds, flush=True)
            return 1
        print("merge-random: seeds=%s..%d cases=%d failures=%d" %
              (args.seeds, next_seed - 1, cases, failures), flush=True)
        for cause, (first_seed, first_case, first_args, expected, actual) in sorted(failure_causes.items()):
            print("difference %s first-seed=%d case=%d args=%r" %
                  (cause, first_seed, first_case, first_args), flush=True)
            print("  rc=%d/%d out=%r/%r err=%r/%r" %
                  (expected[0], actual[0], expected[1][:80], actual[1][:80],
                   expected[2][:100], actual[2][:100]), flush=True)
        if kept:
            print("kept=%s" % root, flush=True)
        return int(failures != 0)
    finally:
        if not kept:
            shutil.rmtree(root, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())
