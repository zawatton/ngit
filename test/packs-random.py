#!/usr/bin/env python3
"""Compare ngit's pack commands with Git on generated repositories.

Usage: packs-random.py NGIT --seeds S[,S2|A-B] --seconds N [--keep]
"""
import argparse
import os
import random
import subprocess
import sys
import tempfile
import time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x")


def run(argv, cwd):
    return subprocess.run(argv, cwd=cwd, env=ENV, stdin=subprocess.DEVNULL,
                          capture_output=True, timeout=60)


def seedspec(value):
    result = []
    for part in value.split(","):
        if "-" in part:
            first, last = map(int, part.split("-", 1))
            result.extend(range(first, last + 1))
        else:
            result.append(int(part))
    return result


def one_case(ngit, seed, number, keep):
    rng = random.Random(seed * 100003 + number)
    root = tempfile.mkdtemp(prefix="ngit-packs-")
    try:
        run(["git", "init", "-q", "-b", "main", root], root)
        for i in range(rng.randrange(1, 5)):
            name = rng.choice(["plain", "space name", "é_日本", "line\nname"])
            with open(os.path.join(root, name), "wb") as stream:
                stream.write(rng.randbytes(rng.randrange(1, 100)))
            run(["git", "add", "-A"], root)
            run(["git", "commit", "-qm", "pack case %d" % i], root)
        version = rng.choice([1, 2])
        run(["git", "config", "pack.indexVersion", str(version)], root)
        run(["git", "repack", "-ad"], root)
        indexes = [os.path.join(root, ".git", "objects", "pack", f)
                   for f in os.listdir(os.path.join(root, ".git", "objects", "pack"))
                   if f.endswith(".idx")]
        if not indexes:
            raise RuntimeError("Git did not write a pack index")
        with open(indexes[0], "rb") as stream:
            index = stream.read()
        variant = rng.randrange(8)
        options = [[], ["-h"], ["--object-format=sha1"],
                   ["--object-f=sha1"], ["--object-format", "sha1"],
                   ["--bogus"], ["--object-format"], ["stray"]][variant]
        results = []
        for program in (["git", "show-index"] + options,
                        [ngit, "show-index"] + options):
            results.append(subprocess.run(program, cwd=root, env=ENV, input=index,
                                          capture_output=True, timeout=60))
        a, b = results
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d version=%d options=%r" %
                  (seed, number, version, options), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        source = os.path.join(root, "source")
        os.mkdir(source)
        run(["git", "init", "-q", "-b", "main", source], source)
        for i in range(rng.randrange(2, 5)):
            name = rng.choice(["plain", "space name", "é_日本", "line\nname"])
            with open(os.path.join(source, name), "wb") as stream:
                stream.write(rng.randbytes(rng.randrange(1, 200)))
            run(["git", "add", "-A"], source)
            run(["git", "commit", "-qm", "unpack case %d" % i], source)
        run(["git", "repack", "-a"], source)
        packdir = os.path.join(source, ".git", "objects", "pack")
        packfile = next(os.path.join(packdir, f) for f in os.listdir(packdir)
                        if f.endswith(".pack"))
        with open(packfile, "rb") as stream:
            pack = stream.read()
        size = len(pack)
        choices = [[], ["-n"], ["-q"], ["-r"], ["--strict"], ["-h"],
                   ["--max-input-size=%d" % size], ["--max-input-size=1"],
                   ["--max-input-size"], ["--str"], ["--bad"]]
        unpack_options = choices[rng.randrange(len(choices))]
        ref_repo, ngit_repo = os.path.join(root, "ref"), os.path.join(root, "ngit")
        run(["git", "init", "-q", ref_repo], root)
        run(["git", "init", "-q", ngit_repo], root)
        a = subprocess.run(["git", "unpack-objects"] + unpack_options, cwd=ref_repo,
                           env=ENV, input=pack, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "unpack-objects"] + unpack_options, cwd=ngit_repo,
                           env=ENV, input=pack, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d unpack-options=%r" % (seed, number, unpack_options), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        def state(repo):
            objects = run(["git", "cat-file", "--batch-all-objects",
                           "--batch-check=%(objectname) %(objecttype) %(objectsize)"], repo)
            refs = run(["git", "for-each-ref", "--format=%(refname) %(objectname)"], repo)
            index = run(["git", "ls-files", "--stage", "-z"], repo)
            work = run(["git", "status", "--porcelain=v1", "-z", "--untracked-files=all"], repo)
            count = run(["git", "count-objects", "-v"], repo)
            metadata = tuple((os.path.relpath(path, repo),
                              open(os.path.join(repo, path), "rb").read()
                              if os.path.exists(os.path.join(repo, path)) else None)
                             for path in (".git/info/refs", ".git/objects/info/packs",
                                          ".git/objects/info/commit-graph"))
            split_dir = os.path.join(repo, ".git", "objects", "info", "commit-graphs")
            split_metadata = tuple((name, open(os.path.join(split_dir, name), "rb").read())
                                   for name in sorted(os.listdir(split_dir))
                                   if os.path.isfile(os.path.join(split_dir, name))) if os.path.isdir(split_dir) else ()
            return tuple((p.returncode, p.stdout, p.stderr)
                         for p in (objects, refs, index, work, count)) + metadata + (split_metadata,)
        if state(ref_repo) != state(ngit_repo):
            print("seed=%d case=%d unpack-state options=%r" %
                  (seed, number, unpack_options), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        for label, payload in (("empty", b""), ("truncated", pack[:min(100, len(pack))])):
            ref_bad = os.path.join(root, "ref-" + label)
            ngit_bad = os.path.join(root, "ngit-" + label)
            run(["git", "init", "-q", ref_bad], root)
            run(["git", "init", "-q", ngit_bad], root)
            a = subprocess.run(["git", "unpack-objects", "-r"], cwd=ref_bad,
                               env=ENV, input=payload, capture_output=True, timeout=60)
            b = subprocess.run([ngit, "unpack-objects", "-r"], cwd=ngit_bad,
                               env=ENV, input=payload, capture_output=True, timeout=60)
            if ((a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr)
                    or state(ref_bad) != state(ngit_bad)):
                print("seed=%d case=%d unpack-%s" % (seed, number, label), file=sys.stderr)
                print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
                print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        damaged = bytearray(pack)
        damaged[-1] ^= 1
        for recover_options in ([], ["-r"]):
            ref_bad = os.path.join(root, "ref-bad" + str(len(recover_options)))
            ngit_bad = os.path.join(root, "ngit-bad" + str(len(recover_options)))
            run(["git", "init", "-q", ref_bad], root)
            run(["git", "init", "-q", ngit_bad], root)
            a = subprocess.run(["git", "unpack-objects"] + recover_options, cwd=ref_bad,
                               env=ENV, input=damaged, capture_output=True, timeout=60)
            b = subprocess.run([ngit, "unpack-objects"] + recover_options, cwd=ngit_bad,
                               env=ENV, input=damaged, capture_output=True, timeout=60)
            if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
                print("seed=%d case=%d damaged-pack options=%r" %
                      (seed, number, recover_options), file=sys.stderr)
                print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
                print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
            if state(ref_bad) != state(ngit_bad):
                print("seed=%d case=%d damaged-pack-state options=%r" %
                      (seed, number, recover_options), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        import shutil
        prune_options = [[], ["-n"], ["--dry"], ["-nq"], ["--q"],
                         ["--no-dry-run"], ["--no-quiet"], ["--bad"], ["-h"], ["operand"]][rng.randrange(10)]
        ref_prune, ngit_prune = os.path.join(root, "ref-prune"), os.path.join(root, "ngit-prune")
        shutil.copytree(source, ref_prune)
        shutil.copytree(source, ngit_prune)
        a = subprocess.run(["git", "prune-packed"] + prune_options, cwd=ref_prune,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "prune-packed"] + prune_options, cwd=ngit_prune,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d prune-packed options=%r" %
                  (seed, number, prune_options), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if state(ref_prune) != state(ngit_prune):
            print("seed=%d case=%d prune-packed-state options=%r" %
                  (seed, number, prune_options), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        pack_names = [".git/objects/pack/" + f for f in os.listdir(packdir)
                      if f.endswith(".pack")]
        redundant_cases = [[], ["--i-still-use-this"], ["--all"],
                           ["--i-still-use-this", "--all"],
                           ["--i-still-use-this", "--verbose", "--all"],
                           ["--i-still-use-this", "--alt-odb", "--all"],
                           ["--i-still-use-this"] + pack_names,
                           ["--i-still-use-this", "--bad"], ["-h"]]
        redundant_options = redundant_cases[rng.randrange(len(redundant_cases))]
        ref_redundant = os.path.join(root, "ref-redundant")
        ngit_redundant = os.path.join(root, "ngit-redundant")
        shutil.copytree(source, ref_redundant)
        shutil.copytree(source, ngit_redundant)
        a = subprocess.run(["git", "pack-redundant"] + redundant_options,
                           cwd=ref_redundant, env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "pack-redundant"] + redundant_options,
                           cwd=ngit_redundant, env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d pack-redundant options=%r" %
                  (seed, number, redundant_options), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if state(ref_redundant) != state(ngit_redundant):
            print("seed=%d case=%d pack-redundant-state options=%r" %
                  (seed, number, redundant_options), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        update_options = [[], ["-f"], ["--fo"], ["--no-force"], ["--bad"], ["operand"]][rng.randrange(6)]
        ref_update, ngit_update = os.path.join(root, "ref-update"), os.path.join(root, "ngit-update")
        shutil.copytree(source, ref_update)
        shutil.copytree(source, ngit_update)
        a = subprocess.run(["git", "update-server-info"] + update_options, cwd=ref_update,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "update-server-info"] + update_options, cwd=ngit_update,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d update-server-info options=%r" %
                  (seed, number, update_options), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if state(ref_update) != state(ngit_update):
            print("seed=%d case=%d update-server-info-state options=%r" %
                  (seed, number, update_options), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        ref_graph, ngit_graph = os.path.join(root, "ref-graph"), os.path.join(root, "ngit-graph")
        graph_mode = rng.choice(["default", "--reachable", "--rea", "--stdin-commits",
                                 "--stdin-c", "--stdin-packs", "--stdin-p"])
        split_graph = rng.randrange(2)
        split_base = split_tip = None
        if split_graph:
            split_base = run(["git", "rev-list", "--max-parents=0", "HEAD"], source).stdout.splitlines()[0]
            tree = run(["git", "mktree"], source).stdout.strip()
            dates = dict(ENV, GIT_AUTHOR_DATE="@946684800 +0000",
                         GIT_COMMITTER_DATE="@946684800 +0000")
            created = subprocess.run(["git", "commit-tree", tree.decode(), "-m", "split layer"],
                                     cwd=source, env=dates, input=b"", capture_output=True, timeout=60)
            if created.returncode:
                raise RuntimeError("could not create split graph commit: %r" % created.stderr)
            split_tip = created.stdout.strip()
            graph_mode = "--stdin-commits"
        shutil.copytree(source, ref_graph)
        shutil.copytree(source, ngit_graph)
        append_graph = rng.randrange(2) if not split_graph else 0
        if split_graph:
            for repo, program in ((ref_graph, ["git"]), (ngit_graph, [ngit])):
                initial_options = ["commit-graph", "write", "--object-dir=" +
                                   os.path.join(repo, ".git", "objects"), "--split=no-merge",
                                   "--stdin-commits"]
                initial = subprocess.run(program + initial_options, cwd=repo, env=ENV,
                                         input=split_base + b"\n", capture_output=True, timeout=60)
                if initial.returncode:
                    raise RuntimeError("could not create base split graph: %r" % initial.stderr)
        if append_graph:
            run(["git", "commit-graph", "write", "--reachable"], ref_graph)
            run([ngit, "commit-graph", "write", "--reachable"], ngit_graph)
        ref_graph_options = ["--object-dir=" + os.path.join(ref_graph, ".git", "objects")]
        ngit_graph_options = ["--object-dir=" + os.path.join(ngit_graph, ".git", "objects")]
        if graph_mode != "default":
            ref_graph_options.append(graph_mode)
            ngit_graph_options.append(graph_mode)
        if split_graph:
            ref_graph_options.insert(1, "--split=no-merge")
            ngit_graph_options.insert(1, "--split=no-merge")
        if append_graph:
            ref_graph_options.append("--append")
            ngit_graph_options.append("--append")
        graph_input = None
        if graph_mode.startswith("--stdin-"):
            if split_graph:
                graph_input = split_tip + b"\n"
            elif "packs" in graph_mode:
                graph_input = (os.path.basename(packfile[:-5] + ".idx").encode() + b"\n")
            else:
                graph_input = run(["git", "rev-parse", "HEAD"], source).stdout.strip() + b"\n"
        a = subprocess.run(["git", "commit-graph", "write"] + ref_graph_options,
                           cwd=ref_graph, env=ENV, input=graph_input,
                           capture_output=True, timeout=60)
        b = subprocess.run([ngit, "commit-graph", "write"] + ngit_graph_options,
                           cwd=ngit_graph, env=ENV, input=graph_input,
                           capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d commit-graph-write options=%r" %
                  (seed, number, graph_mode), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if state(ref_graph) != state(ngit_graph):
            print("seed=%d case=%d commit-graph-state options=%r" %
                  (seed, number, graph_mode), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        ref_verify_options = ["--object-dir=" + os.path.join(ref_graph, ".git", "objects")]
        ngit_verify_options = ["--object-dir=" + os.path.join(ngit_graph, ".git", "objects")]
        a = subprocess.run(["git", "commit-graph", "verify"] + ref_verify_options, cwd=ref_graph,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "commit-graph", "verify"] + ngit_verify_options, cwd=ngit_graph,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d commit-graph-verify" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if split_graph:
            replace_options = ["commit-graph", "write", "--reachable", "--split=replace"]
            a = subprocess.run(["git"] + replace_options, cwd=ref_graph, env=ENV,
                               capture_output=True, timeout=60)
            b = subprocess.run([ngit] + replace_options, cwd=ngit_graph, env=ENV,
                               capture_output=True, timeout=60)
            if ((a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr)
                    or state(ref_graph) != state(ngit_graph)):
                print("seed=%d case=%d commit-graph-split-replace" % (seed, number), file=sys.stderr)
                print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
                print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        empty_source = os.path.join(root, "empty-source")
        os.mkdir(empty_source)
        run(["git", "init", "-q", "-b", "main", empty_source], empty_source)
        empty_env = dict(ENV, GIT_AUTHOR_DATE="@946684800 +0000",
                         GIT_COMMITTER_DATE="@946684800 +0000")
        empty_commit = subprocess.run(["git", "commit", "--allow-empty", "-qm", "empty"],
                                      cwd=empty_source, env=empty_env, input=b"",
                                      capture_output=True, timeout=60)
        if empty_commit.returncode:
            raise RuntimeError("could not create empty graph commit: %r" % empty_commit.stderr)
        loose_ref, loose_ngit = (os.path.join(root, "loose-commit-graph-ref"),
                                 os.path.join(root, "loose-commit-graph-ngit"))
        shutil.copytree(empty_source, loose_ref)
        shutil.copytree(empty_source, loose_ngit)
        a = subprocess.run(["git", "commit-graph", "write"], cwd=loose_ref,
                           env=ENV, input=b"", capture_output=True, timeout=60)
        b = subprocess.run([ngit, "commit-graph", "write"], cwd=loose_ngit,
                           env=ENV, input=b"", capture_output=True, timeout=60)
        if ((a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr)
                or state(loose_ref) != state(loose_ngit)):
            print("seed=%d case=%d commit-graph-default-empty-packs" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        empty_ref, empty_ngit = os.path.join(root, "empty-ref"), os.path.join(root, "empty-ngit")
        shutil.copytree(empty_source, empty_ref)
        shutil.copytree(empty_source, empty_ngit)
        a = subprocess.run(["git", "commit-graph", "write", "--reachable", "--changed-paths"],
                           cwd=empty_ref, env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "commit-graph", "write", "--reachable", "--changed-paths"],
                           cwd=empty_ngit, env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d empty-changed-paths-write" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        empty_graph = ".git/objects/info/commit-graph"
        if open(os.path.join(empty_ref, empty_graph), "rb").read() != open(os.path.join(empty_ngit, empty_graph), "rb").read():
            print("seed=%d case=%d empty-changed-paths-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        for repo, program in ((empty_ref, "git"), (empty_ngit, ngit)):
            checked = subprocess.run([program, "commit-graph", "verify"], cwd=repo,
                                     env=ENV, capture_output=True, timeout=60)
            if checked.returncode:
                print("seed=%d case=%d empty-changed-paths-verify" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        path_source = os.path.join(root, "path-source")
        os.mkdir(path_source)
        run(["git", "init", "-q", "-b", "main", path_source], path_source)
        with open(os.path.join(path_source, "a"), "wb") as stream:
            stream.write(b"changed path\n")
        with open(os.path.join(path_source, "space name"), "wb") as stream:
            stream.write(b"quoted path\n")
        with open(os.path.join(path_source, "caf\u00e9"), "wb") as stream:
            stream.write(b"utf8 path\n")
        path_env = dict(ENV, GIT_AUTHOR_DATE="@946684801 +0000",
                        GIT_COMMITTER_DATE="@946684801 +0000")
        path_commit = subprocess.run(["git", "add", "a", "space name", "caf\u00e9"], cwd=path_source,
                                     env=path_env, capture_output=True, timeout=60)
        if path_commit.returncode:
            return False
        path_commit = subprocess.run(["git", "commit", "-qm", "path"], cwd=path_source,
                                     env=path_env, capture_output=True, timeout=60)
        if path_commit.returncode:
            return False
        with open(os.path.join(path_source, "b"), "wb") as stream:
            stream.write(b"another changed path\n")
        path_env.update(GIT_AUTHOR_DATE="@946684802 +0000",
                        GIT_COMMITTER_DATE="@946684802 +0000")
        path_commit = subprocess.run(["git", "add", "b"], cwd=path_source,
                                     env=path_env, capture_output=True, timeout=60)
        if path_commit.returncode:
            return False
        path_commit = subprocess.run(["git", "commit", "-qm", "second path"], cwd=path_source,
                                     env=path_env, capture_output=True, timeout=60)
        if path_commit.returncode:
            return False
        path_ref, path_ngit = os.path.join(root, "path-ref"), os.path.join(root, "path-ngit")
        shutil.copytree(path_source, path_ref)
        shutil.copytree(path_source, path_ngit)
        a = subprocess.run(["git", "commit-graph", "write", "--reachable", "--changed-paths"],
                           cwd=path_ref, env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "commit-graph", "write", "--reachable", "--changed-paths"],
                           cwd=path_ngit, env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d changed-paths-write" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if open(os.path.join(path_ref, ".git/objects/info/commit-graph"), "rb").read() != open(os.path.join(path_ngit, ".git/objects/info/commit-graph"), "rb").read():
            print("seed=%d case=%d changed-paths-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        old_commit = run(["git", "rev-parse", "HEAD~1"], path_ref).stdout.strip()
        head_commit = run(["git", "rev-parse", "HEAD"], path_ref).stdout.strip()
        for revision_input in (old_commit + b"\n",
                               head_commit + b"\n^" + old_commit + b"\n"):
            packed = subprocess.run(["git", "pack-objects", "--revs",
                                     ".git/objects/pack/pack"], cwd=path_ref, env=ENV,
                                    input=revision_input, capture_output=True, timeout=60)
            if packed.returncode:
                print("seed=%d case=%d midx-pack-seed" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        for name in os.listdir(os.path.join(path_ref, ".git/objects/pack")):
            if name.endswith((".idx", ".pack", ".rev")):
                destination = os.path.join(path_ngit, ".git/objects/pack", name)
                if os.path.exists(destination):
                    os.chmod(destination, 0o644)
                shutil.copy2(os.path.join(path_ref, ".git/objects/pack", name), destination)
        a = subprocess.run(["git", "multi-pack-index", "--object-dir",
                            os.path.join(path_ref, ".git", "objects"), "write"], cwd=path_ref,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "multi-pack-index", "--object-dir=" +
                            os.path.join(path_ngit, ".git", "objects"), "write"], cwd=path_ngit,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d multi-pack-index-write" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        midx = ".git/objects/pack/multi-pack-index"
        if open(os.path.join(path_ref, midx), "rb").read() != open(os.path.join(path_ngit, midx), "rb").read():
            print("seed=%d case=%d multi-pack-index-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        a = subprocess.run(["git", "multi-pack-index", "write", "--bitmap"],
                           cwd=path_ref, env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "multi-pack-index", "write", "--bitmap"],
                           cwd=path_ngit, env=ENV, capture_output=True, timeout=60)
        ref_bitmaps = sorted(name for name in os.listdir(os.path.join(path_ref, ".git/objects/pack"))
                             if name.endswith(".bitmap"))
        ngit_bitmaps = sorted(name for name in os.listdir(os.path.join(path_ngit, ".git/objects/pack"))
                              if name.endswith(".bitmap"))
        if ((a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr) or
                ref_bitmaps != ngit_bitmaps or
                any(open(os.path.join(path_ref, ".git/objects/pack", name), "rb").read() !=
                    open(os.path.join(path_ngit, ".git/objects/pack", name), "rb").read()
                    for name in ref_bitmaps) or
                open(os.path.join(path_ref, midx), "rb").read() !=
                open(os.path.join(path_ngit, midx), "rb").read()):
            print("seed=%d case=%d multi-pack-index-bitmap" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        pack_names = sorted(name for name in os.listdir(os.path.join(path_ref, ".git/objects/pack"))
                            if name.endswith(".idx"))
        preferred = pack_names[0]
        a = subprocess.run(["git", "multi-pack-index", "write",
                            "--preferred-pack=" + preferred], cwd=path_ref,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "multi-pack-index", "write",
                            "--preferred-pack=" + preferred], cwd=path_ngit,
                           env=ENV, capture_output=True, timeout=60)
        if ((a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr) or
                open(os.path.join(path_ref, midx), "rb").read() !=
                open(os.path.join(path_ngit, midx), "rb").read()):
            print("seed=%d case=%d multi-pack-index-preferred-pack" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if len(pack_names) > 1:
            selected = pack_names[0] + "\n"
            a = subprocess.run(["git", "multi-pack-index", "write", "--stdin-packs"],
                               cwd=path_ref, env=ENV, input=selected.encode(),
                               capture_output=True, timeout=60)
            b = subprocess.run([ngit, "multi-pack-index", "write", "--stdin-packs"],
                               cwd=path_ngit, env=ENV, input=selected.encode(),
                               capture_output=True, timeout=60)
            if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
                print("seed=%d case=%d multi-pack-index-stdin-packs" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
            if open(os.path.join(path_ref, midx), "rb").read() != open(os.path.join(path_ngit, midx), "rb").read():
                print("seed=%d case=%d multi-pack-index-stdin-packs-state" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
            before_ref = open(os.path.join(path_ref, midx), "rb").read()
            before_ngit = open(os.path.join(path_ngit, midx), "rb").read()
            a = subprocess.run(["git", "multi-pack-index", "write", "--stdin-packs"],
                               cwd=path_ref, env=ENV, input=b"", capture_output=True, timeout=60)
            b = subprocess.run([ngit, "multi-pack-index", "write", "--stdin-packs"],
                               cwd=path_ngit, env=ENV, input=b"", capture_output=True, timeout=60)
            if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
                print("seed=%d case=%d multi-pack-index-empty-stdin-packs" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
            if (open(os.path.join(path_ref, midx), "rb").read() != before_ref or
                    open(os.path.join(path_ngit, midx), "rb").read() != before_ngit):
                print("seed=%d case=%d multi-pack-index-empty-stdin-packs-state" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
            for repo, program in ((path_ref, "git"), (path_ngit, ngit)):
                restored = subprocess.run([program, "multi-pack-index", "write"], cwd=repo,
                                          env=ENV, capture_output=True, timeout=60)
                if restored.returncode:
                    return False
        a = subprocess.run(["git", "multi-pack-index", "verify"], cwd=path_ref,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "multi-pack-index", "verify"], cwd=path_ngit,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d multi-pack-index-verify" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        a = subprocess.run(["git", "cat-file", "-p", "HEAD"], cwd=path_ref,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "cat-file", "-p", "HEAD"], cwd=path_ngit,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d multi-pack-index-read" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        # A checksum-damaged MIDX must fall back to the verified pack indexes.
        midx_ngit = os.path.join(path_ngit, midx)
        valid_midx = open(midx_ngit, "rb").read()
        os.chmod(midx_ngit, 0o644)
        with open(midx_ngit, "wb") as damaged:
            damaged.write(valid_midx[:-1] + bytes([valid_midx[-1] ^ 1]))
        b = subprocess.run([ngit, "cat-file", "-p", "HEAD"], cwd=path_ngit,
                           env=ENV, capture_output=True, timeout=60)
        with open(midx_ngit, "wb") as restored:
            restored.write(valid_midx)
        os.chmod(midx_ngit, 0o444)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d damaged-multi-pack-index-read" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        loose_oids = []
        for contents in (b"alpha\n", b"beta\n"):
            made = subprocess.run(["git", "hash-object", "-w", "--stdin"], cwd=path_ref,
                                  env=ENV, input=contents, capture_output=True, timeout=60)
            if made.returncode:
                return False
            loose_oids.append(made.stdout.strip())
        duplicate_packs = []
        for sequence, ordered in enumerate((loose_oids, list(reversed(loose_oids)))):
            packed = subprocess.run(["git", "pack-objects", ".git/objects/pack/pack"],
                                    cwd=path_ref, env=ENV,
                                    input=b"\n".join(ordered) + b"\n",
                                    capture_output=True, timeout=60)
            if packed.returncode:
                return False
            duplicate_packs.append(packed.stdout.strip().decode())
            for ext in (".pack", ".idx", ".rev"):
                path = os.path.join(path_ref, ".git/objects/pack",
                                    "pack-" + duplicate_packs[-1] + ext)
                if os.path.exists(path):
                    os.utime(path, (1700000000 + sequence, 1700000000 + sequence))
        for name in os.listdir(os.path.join(path_ref, ".git/objects/pack")):
            if name.endswith((".idx", ".pack", ".rev")):
                destination = os.path.join(path_ngit, ".git/objects/pack", name)
                if os.path.exists(destination):
                    os.chmod(destination, 0o644)
                shutil.copy2(os.path.join(path_ref, ".git/objects/pack", name), destination)
        ref_pack_dir = os.path.join(path_ref, ".git/objects/pack")
        ngit_pack_dir = os.path.join(path_ngit, ".git/objects/pack")
        for repo, program in ((path_ref, "git"), (path_ngit, ngit)):
            written = subprocess.run([program, "multi-pack-index", "write"], cwd=repo,
                                     env=ENV, capture_output=True, timeout=60)
            if written.returncode:
                return False
        if open(os.path.join(ref_pack_dir, "multi-pack-index"), "rb").read() != open(os.path.join(ngit_pack_dir, "multi-pack-index"), "rb").read():
            print("seed=%d case=%d duplicate-multi-pack-index-write" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        a = subprocess.run(["git", "multi-pack-index", "write", "--bitmap"],
                           cwd=path_ref, env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "multi-pack-index", "write", "--bitmap"],
                           cwd=path_ngit, env=ENV, capture_output=True, timeout=60)
        ref_bitmap_state = sorted(
            (name, open(os.path.join(ref_pack_dir, name), "rb").read())
            for name in os.listdir(ref_pack_dir) if name.endswith(".bitmap"))
        ngit_bitmap_state = sorted(
            (name, open(os.path.join(ngit_pack_dir, name), "rb").read())
            for name in os.listdir(ngit_pack_dir) if name.endswith(".bitmap"))
        if ((a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr) or
                ref_bitmap_state != ngit_bitmap_state or
                open(os.path.join(ref_pack_dir, "multi-pack-index"), "rb").read() !=
                open(os.path.join(ngit_pack_dir, "multi-pack-index"), "rb").read()):
            print("seed=%d case=%d duplicate-multi-pack-index-bitmap" % (seed, number),
                  file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        for repo, program in ((path_ref, "git"), (path_ngit, ngit)):
            expired = subprocess.run([program, "multi-pack-index", "expire"], cwd=repo,
                                     env=ENV, capture_output=True, timeout=60)
            if expired.returncode:
                print("seed=%d case=%d multi-pack-index-expire" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        ref_pack_state = sorted((name, open(os.path.join(ref_pack_dir, name), "rb").read())
                                for name in os.listdir(ref_pack_dir))
        ngit_pack_state = sorted((name, open(os.path.join(ngit_pack_dir, name), "rb").read())
                                 for name in os.listdir(ngit_pack_dir))
        if ref_pack_state != ngit_pack_state:
            print("seed=%d case=%d multi-pack-index-expire-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        a = subprocess.run(["git", "multi-pack-index", "repack"], cwd=path_ref,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "multi-pack-index", "repack"], cwd=path_ngit,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d multi-pack-index-repack" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        for repo, program in ((path_ref, "git"), (path_ngit, ngit)):
            checked = subprocess.run([program, "multi-pack-index", "verify"], cwd=repo,
                                     env=ENV, capture_output=True, timeout=60)
            if checked.returncode:
                print("seed=%d case=%d multi-pack-index-repack-verify" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        # A regular repack must invalidate the MIDX and bitmap after pack
        # removal. Exercise it on copies so the MIDX-specific cases below
        # retain their prepared inputs.
        repack_ref, repack_ngit = (os.path.join(root, "repack-ref"),
                                   os.path.join(root, "repack-ngit"))
        shutil.copytree(path_ref, repack_ref)
        shutil.copytree(path_ngit, repack_ngit)
        a = subprocess.run(["git", "repack", "-adq"], cwd=repack_ref,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "repack", "-adq"], cwd=repack_ngit,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d repack-after-midx" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        for repo, program in ((repack_ref, "git"), (repack_ngit, ngit)):
            if os.path.exists(os.path.join(repo, midx)):
                print("seed=%d case=%d repack-after-midx-stale" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
            checked = subprocess.run([program, "multi-pack-index", "verify"], cwd=repo,
                                     env=ENV, capture_output=True, timeout=60)
            if checked.returncode:
                print("seed=%d case=%d repack-after-midx-verify" % (seed, number), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        object_listing = ["git", "cat-file", "--batch-all-objects",
                          "--batch-check=%(objectname) %(objecttype) %(objectsize)"]
        if run(object_listing, path_ref).stdout != run(object_listing, path_ngit).stdout:
            print("seed=%d case=%d multi-pack-index-repack-objects" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        a = subprocess.run(["git", "multi-pack-index", "repack", "--batch-size=1"],
                           cwd=path_ref, env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "multi-pack-index", "repack", "--batch-size=1"],
                           cwd=path_ngit, env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d multi-pack-index-repack-small-batch" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        single_source = os.path.join(root, "single-pack-source")
        os.mkdir(single_source)
        run(["git", "init", "-q", "-b", "main", single_source], single_source)
        with open(os.path.join(single_source, "one"), "wb") as stream:
            stream.write(b"single pack\n")
        run(["git", "add", "one"], single_source)
        run(["git", "commit", "-qm", "single"], single_source)
        listing = run(["git", "rev-list", "--objects", "--all"], single_source)
        packed = subprocess.run(["git", "pack-objects", ".git/objects/pack/pack"],
                                cwd=single_source, env=ENV, input=listing.stdout,
                                capture_output=True, timeout=60)
        if packed.returncode:
            return False
        single_ref, single_ngit = os.path.join(root, "single-ref"), os.path.join(root, "single-ngit")
        shutil.copytree(single_source, single_ref)
        shutil.copytree(single_source, single_ngit)
        for repo, program in ((single_ref, "git"), (single_ngit, ngit)):
            for command in ("write", "repack"):
                result = subprocess.run([program, "multi-pack-index", command], cwd=repo,
                                        env=ENV, capture_output=True, timeout=60)
                if result.returncode:
                    print("seed=%d case=%d single-pack-midx-%s" % (seed, number, command), file=sys.stderr)
                    print("kept=" + root, file=sys.stderr)
                    return False
        single_midx = ".git/objects/pack/multi-pack-index"
        if open(os.path.join(single_ref, single_midx), "rb").read() != open(os.path.join(single_ngit, single_midx), "rb").read():
            print("seed=%d case=%d single-pack-midx-repack-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        graph_paths = [os.path.join(repo, ".git", "objects", "info", "commit-graph")
                       for repo in (ref_graph, ngit_graph)]
        if all(os.path.exists(path) for path in graph_paths):
            for graph_path in graph_paths:
                os.chmod(graph_path, 0o644)
                damaged = bytearray(open(graph_path, "rb").read())
                damaged[-1] ^= 1
                with open(graph_path, "wb") as stream:
                    stream.write(damaged)
            a = subprocess.run(["git", "commit-graph", "verify"] + ref_verify_options, cwd=ref_graph,
                               env=ENV, capture_output=True, timeout=60)
            b = subprocess.run([ngit, "commit-graph", "verify"] + ngit_verify_options, cwd=ngit_graph,
                               env=ENV, capture_output=True, timeout=60)
            if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
                print("seed=%d case=%d damaged-commit-graph-verify" % (seed, number), file=sys.stderr)
                print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
                print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        if split_graph:
            for repo in (ref_graph, ngit_graph):
                split_dir = os.path.join(repo, ".git", "objects", "info", "commit-graphs")
                chain = open(os.path.join(split_dir, "commit-graph-chain"), encoding="ascii").read().splitlines()
                graph_path = os.path.join(split_dir, "graph-" + chain[-1] + ".graph")
                os.chmod(graph_path, 0o644)
                damaged = bytearray(open(graph_path, "rb").read())
                damaged[-1] ^= 1
                with open(graph_path, "wb") as stream:
                    stream.write(damaged)
            a = subprocess.run(["git", "commit-graph", "verify"] + ref_verify_options,
                               cwd=ref_graph, env=ENV, capture_output=True, timeout=60)
            b = subprocess.run([ngit, "commit-graph", "verify"] + ngit_verify_options,
                               cwd=ngit_graph, env=ENV, capture_output=True, timeout=60)
            if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
                print("seed=%d case=%d damaged-split-commit-graph-verify" %
                      (seed, number), file=sys.stderr)
                print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
                print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        thin_source = os.path.join(root, "thin-source")
        os.mkdir(thin_source)
        run(["git", "init", "-q", "-b", "main", thin_source], thin_source)
        with open(os.path.join(thin_source, "large"), "wb") as stream:
            stream.write(b"0123456789abcdef" * 20000 + b"\n")
        run(["git", "add", "large"], thin_source)
        run(["git", "commit", "-qm", "thin base"], thin_source)
        thin_base = run(["git", "rev-parse", "HEAD"], thin_source).stdout.strip()
        with open(os.path.join(thin_source, "large"), "wb") as stream:
            stream.write(b"0123456789abcdef" * 10000 + b"X" + b"0123456789abcdef" * 10000 + b"\n")
        run(["git", "add", "large"], thin_source)
        run(["git", "commit", "-qm", "thin tip"], thin_source)
        thin_tip = run(["git", "rev-parse", "HEAD"], thin_source).stdout.strip()
        thin = subprocess.run(["git", "pack-objects", "--stdout", "--thin", "--revs"],
                              cwd=thin_source, env=ENV,
                              input=thin_tip + b"\n^" + thin_base + b"\n",
                              capture_output=True, timeout=60)
        if thin.returncode:
            print("seed=%d case=%d index-pack-thin-seed" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        thin_ref = os.path.join(root, "thin-ref.git")
        thin_ngit = os.path.join(root, "thin-ngit.git")
        shutil.copytree(os.path.join(thin_source, ".git"), thin_ref)
        shutil.copytree(os.path.join(thin_source, ".git"), thin_ngit)
        a = subprocess.run(["git", "--git-dir=" + thin_ref, "index-pack", "--stdin", "--fix-thin"],
                           cwd=root, env=ENV, input=thin.stdout, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "--git-dir=" + thin_ngit, "index-pack", "--stdin", "--fix-thin"],
                           cwd=root, env=ENV, input=thin.stdout, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d index-pack-fix-thin" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        def thin_state(repo):
            pack_dir = os.path.join(repo, "objects", "pack")
            return sorted((name, open(os.path.join(pack_dir, name), "rb").read())
                          for name in os.listdir(pack_dir))
        if thin_state(thin_ref) != thin_state(thin_ngit):
            print("seed=%d case=%d index-pack-fix-thin-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        no_rev_ref = os.path.join(root, "thin-no-rev-ref.git")
        no_rev_ngit = os.path.join(root, "thin-no-rev-ngit.git")
        shutil.copytree(os.path.join(thin_source, ".git"), no_rev_ref)
        shutil.copytree(os.path.join(thin_source, ".git"), no_rev_ngit)
        a = subprocess.run(["git", "--git-dir=" + no_rev_ref, "index-pack", "--stdin",
                            "--fix-thin", "--no-rev-index"], cwd=root, env=ENV,
                           input=thin.stdout, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "--git-dir=" + no_rev_ngit, "index-pack", "--stdin",
                            "--fix-thin", "--no-rev-index"], cwd=root, env=ENV,
                           input=thin.stdout, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d index-pack-no-rev-index" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if thin_state(no_rev_ref) != thin_state(no_rev_ngit):
            print("seed=%d case=%d index-pack-no-rev-index-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False

        # Partial clones still repack reachable loose objects and prune local
        # unreachable loose objects.  Keep all Git traffic local: the promisor
        # URL below is deliberately unusable and no command contacts it.
        partial_ref = os.path.join(root, "partial-ref.git")
        partial_ngit = os.path.join(root, "partial-ngit.git")
        shutil.copytree(os.path.join(root, ".git"), partial_ref)
        shutil.copytree(os.path.join(root, ".git"), partial_ngit)
        partial_unreachable = {}
        def partial_state(repo):
            refs = []
            for walk, dirs, files in os.walk(os.path.join(repo, "refs")):
                dirs.sort()
                for name in sorted(files):
                    path = os.path.join(walk, name)
                    refs.append((os.path.relpath(path, repo), open(path, "rb").read()))
            objects = subprocess.run(
                ["git", "--git-dir=" + repo, "cat-file", "--batch-all-objects",
                 "--batch-check=%(objectname)"], env=ENV, input=b"", capture_output=True,
                timeout=60).stdout.splitlines()
            return refs, sorted(objects)
        for repo in (partial_ref, partial_ngit):
            subprocess.run(["git", "--git-dir=" + repo, "config", "pack.indexVersion", "2"],
                           env=ENV, capture_output=True, timeout=60)
            subprocess.run(["git", "--git-dir=" + repo, "repack", "-ad"],
                           env=ENV, capture_output=True, timeout=60)
            subprocess.run(["git", "--git-dir=" + repo, "config", "core.logallrefupdates", "false"],
                           env=ENV, capture_output=True, timeout=60)
            subprocess.run(["git", "--git-dir=" + repo, "config", "extensions.partialclone", "origin"],
                           env=ENV, capture_output=True, timeout=60)
            subprocess.run(["git", "--git-dir=" + repo, "config", "remote.origin.promisor", "true"],
                           env=ENV, capture_output=True, timeout=60)
            subprocess.run(["git", "--git-dir=" + repo, "config", "remote.origin.url", "/no/network"],
                           env=ENV, capture_output=True, timeout=60)
            blob = subprocess.run(["git", "--git-dir=" + repo, "hash-object", "-w", "--stdin"],
                                  env=ENV, input=b"reachable partial loose\n",
                                  capture_output=True, timeout=60).stdout.strip()
            subprocess.run(["git", "--git-dir=" + repo, "update-ref", "refs/tags/partial-blob", blob],
                           env=ENV, capture_output=True, timeout=60)
            partial_unreachable[repo] = subprocess.run(
                ["git", "--git-dir=" + repo, "hash-object", "-w", "--stdin"],
                env=ENV, input=b"unreachable partial loose\n",
                capture_output=True, timeout=60).stdout.strip()
        a = subprocess.run(["git", "--git-dir=" + partial_ref, "repack", "-d"],
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "--git-dir=" + partial_ngit, "repack", "-d"],
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d partial-repack" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        partial_ref_objects = partial_state(partial_ref)
        partial_ngit_objects = partial_state(partial_ngit)
        if (partial_ref_objects != partial_ngit_objects or
                partial_unreachable[partial_ref] not in partial_ref_objects[1] or
                partial_unreachable[partial_ngit] not in partial_ngit_objects[1]):
            print("seed=%d case=%d partial-repack-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        a = subprocess.run(["git", "--git-dir=" + partial_ref, "prune", "--expire=now"],
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "--git-dir=" + partial_ngit, "prune", "--expire=now"],
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d partial-prune" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        partial_ref_objects = partial_state(partial_ref)
        partial_ngit_objects = partial_state(partial_ngit)
        if (partial_ref_objects != partial_ngit_objects or
                partial_unreachable[partial_ref] in partial_ref_objects[1] or
                partial_unreachable[partial_ngit] in partial_ngit_objects[1]):
            print("seed=%d case=%d partial-prune-state" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        # A partial clone can have a locally present ref object whose tree was
        # promised and is absent.  Prune must keep the ref and skip traversal
        # at that missing edge without contacting its promisor.
        missing_tree = {}
        for repo in (partial_ref, partial_ngit):
            tree = subprocess.run(["git", "--git-dir=" + repo, "hash-object", "-w",
                                   "-t", "tree", "--stdin"], env=ENV, input=b"",
                                  capture_output=True, timeout=60).stdout.strip()
            commit_data = (b"tree " + tree + b"\nauthor A <a@x> 1700000000 +0000\n"
                           b"committer C <c@x> 1700000000 +0000\n\nmissing promised tree\n")
            commit = subprocess.run(["git", "--git-dir=" + repo, "hash-object", "-w",
                                     "-t", "commit", "--stdin"], env=ENV,
                                    input=commit_data, capture_output=True, timeout=60).stdout.strip()
            subprocess.run(["git", "--git-dir=" + repo, "update-ref",
                            "refs/heads/missing-promised-tree", commit],
                           env=ENV, capture_output=True, timeout=60)
            tree_path = os.path.join(repo, "objects", tree[:2].decode(), tree[2:].decode())
            os.unlink(tree_path)
            missing_tree[repo] = commit
        a = subprocess.run(["git", "--git-dir=" + partial_ref, "prune", "--expire=now"],
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "--git-dir=" + partial_ngit, "prune", "--expire=now"],
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d partial-prune-missing-promisor" % (seed, number), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if partial_state(partial_ref) != partial_state(partial_ngit):
            print("seed=%d case=%d partial-prune-missing-promisor-state" %
                  (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        for task in ("commit-graph", "prefetch", "loose-objects",
                     "incremental-repack", "pack-refs", "gc"):
            task_ref = os.path.join(root, "maintenance-" + task + "-ref.git")
            task_ngit = os.path.join(root, "maintenance-" + task + "-ngit.git")
            shutil.copytree(os.path.join(root, ".git"), task_ref)
            shutil.copytree(os.path.join(root, ".git"), task_ngit)
            for repo in (task_ref, task_ngit):
                subprocess.run(["git", "--git-dir=" + repo, "config", "pack.indexVersion", "2"],
                               env=ENV, capture_output=True, timeout=60)
                subprocess.run(["git", "--git-dir=" + repo, "repack", "-ad"],
                               env=ENV, capture_output=True, timeout=60)
            a = subprocess.run(["git", "--git-dir=" + task_ref, "maintenance", "run",
                                "--task=" + task], env=ENV, capture_output=True, timeout=60)
            b = subprocess.run([ngit, "--git-dir=" + task_ngit, "maintenance", "run",
                                "--task=" + task], env=ENV, capture_output=True, timeout=60)
            if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
                print("seed=%d case=%d maintenance-task=%s" % (seed, number, task),
                      file=sys.stderr)
                print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]),
                      file=sys.stderr)
                print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]),
                      file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
            if partial_state(task_ref) != partial_state(task_ngit):
                print("seed=%d case=%d maintenance-task-state=%s" % (seed, number, task),
                      file=sys.stderr)
                print("kept=" + root, file=sys.stderr)
                return False
        cruft_options = rng.choice([
            [],
            ["--cruft", "--prune=2.weeks.ago"],
            ["--cruft", "--prune=now"],
            ["--no-cruft", "--prune=2.weeks.ago"],
            ["--cruft", "--prune=2.weeks.ago", "--max-cruft-size=1"],
        ])
        cruft_config = rng.choice([
            None, ("gc.cruftPacks", "false"), ("gc.cruftExpire", "now"),
            ("gc.maxCruftSize", "1"),
        ])
        cruft_ref = os.path.join(root, "cruft-ref.git")
        cruft_ngit = os.path.join(root, "cruft-ngit.git")
        cruft_payload = rng.randbytes(73)
        shutil.copytree(os.path.join(root, ".git"), cruft_ref)
        shutil.copytree(os.path.join(root, ".git"), cruft_ngit)
        for repo in (cruft_ref, cruft_ngit):
            subprocess.run(["git", "--git-dir=" + repo, "config", "pack.indexVersion", "2"],
                           env=ENV, capture_output=True, timeout=60)
            subprocess.run(["git", "--git-dir=" + repo, "repack", "-ad"],
                           env=ENV, capture_output=True, timeout=60)
            if cruft_config:
                subprocess.run(["git", "--git-dir=" + repo, "config",
                                cruft_config[0], cruft_config[1]],
                               env=ENV, capture_output=True, timeout=60)
            created = subprocess.run(["git", "--git-dir=" + repo, "hash-object", "-w", "--stdin"],
                                     env=ENV, input=cruft_payload, capture_output=True, timeout=60)
            if ("--prune=now" in cruft_options or
                    (cruft_config == ("gc.cruftExpire", "now") and
                     "--no-cruft" not in cruft_options)):
                oid = created.stdout.strip().decode()
                loose = os.path.join(repo, "objects", oid[:2], oid[2:])
                os.utime(loose, (1700000000, 1700000000))
        a = subprocess.run(["git", "--git-dir=" + cruft_ref, "gc"] + cruft_options,
                           env=ENV, capture_output=True, timeout=60)
        b = subprocess.run([ngit, "--git-dir=" + cruft_ngit, "gc"] + cruft_options,
                           env=ENV, capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d gc-cruft options=%r" % (seed, number, cruft_options),
                  file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:300], a.stderr[:300]),
                  file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:300], b.stderr[:300]),
                  file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if partial_state(cruft_ref) != partial_state(cruft_ngit):
            print("seed=%d case=%d gc-cruft-state options=%r" %
                  (seed, number, cruft_options), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        def cruft_pack_groups(repo):
            groups = []
            pack_dir = os.path.join(repo, "objects", "pack")
            for name in sorted(os.listdir(pack_dir)):
                if not name.endswith(".idx"):
                    continue
                index = os.path.join(pack_dir, name)
                listing = subprocess.run(["git", "--git-dir=" + repo, "verify-pack", "-v", index],
                                         env=ENV, capture_output=True, timeout=60)
                objects = []
                for line in listing.stdout.splitlines():
                    oid = line.split(b" ", 1)[0]
                    if len(oid) in (40, 64):
                        objects.append(oid)
                groups.append(tuple(sorted(objects)))
            return sorted(groups)
        if cruft_pack_groups(cruft_ref) != cruft_pack_groups(cruft_ngit):
            print("seed=%d case=%d gc-cruft-pack-groups options=%r" %
                  (seed, number, cruft_options), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        a = subprocess.run(["git", "index-pack", "-h"], cwd=root, env=ENV,
                           capture_output=True, timeout=60)
        b = subprocess.run([ngit, "index-pack", "-h"], cwd=root, env=ENV,
                           capture_output=True, timeout=60)
        if (a.returncode, a.stdout, a.stderr) != (b.returncode, b.stdout, b.stderr):
            print("seed=%d case=%d index-pack-help" % (seed, number), file=sys.stderr)
            print("kept=" + root, file=sys.stderr)
            return False
        if keep:
            print("kept=" + root)
        else:
            import shutil
            shutil.rmtree(root)
        return True
    except Exception:
        print("seed=%d case=%d kept=%s" % (seed, number, root), file=sys.stderr)
        raise


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", required=True)
    parser.add_argument("--seconds", type=float, required=True)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    started = time.monotonic()
    cases = 0
    for seed in seedspec(args.seeds):
        number = 0
        while time.monotonic() - started < args.seconds:
            cases += 1
            number += 1
            if not one_case(args.ngit, seed, number, args.keep):
                return 1
    if not cases:
        print("0 cases", file=sys.stderr)
        return 1
    print("packs-random: %d pack command cases passed" % cases)
    return 0


if __name__ == "__main__":
    sys.exit(main())
