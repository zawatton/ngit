#!/usr/bin/env python3
"""Compare ngit's rebase options with Git on reproducible repositories."""
import argparse, hashlib, os, random, shlex, shutil, subprocess, sys, time


def run(argv, cwd, env):
    p = subprocess.run(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=30)
    return p.returncode, p.stdout, p.stderr


def tree_digest(root):
    h = hashlib.sha256()
    for base, dirs, files in os.walk(root):
        dirs.sort(); files.sort()
        for name in files:
            relpath = os.path.relpath(os.path.join(base, name), root)
            if relpath == os.path.join(".git", "index") or relpath.startswith(os.path.join(".git", "objects") + os.sep):
                continue
            path = os.path.join(base, name)
            rel = os.path.relpath(path, root).encode()
            h.update(rel + b"\0")
            with open(path, "rb") as f:
                h.update(f.read())
    return h.digest()


def git(args, cwd, env):
    return run([GIT] + args, cwd, env)


def object_inventory(exe, cwd, env):
    status, out, err = run([exe, "cat-file", "--batch-all-objects", "--batch-check"], cwd, env)
    # Git treats the canonical empty tree as an implicit object and does not
    # list it here; ngit may materialize it while applying a root rebase.
    lines = [line for line in out.splitlines()
             if not line.endswith(b" tree 0")]
    return status, tuple(sorted(lines)), err


def ref_inventory(exe, cwd, env):
    status, out, err = run([exe, "show-ref"], cwd, env)
    return status, tuple(sorted(out.splitlines())), err


def make_subtree_repo(path, rng, env, conflict):
    """Make two tips that store neighboring file sets at different levels."""
    os.mkdir(path)
    object_format = rng.choice(("sha1", "sha256"))
    assert git(["init", "-q", "-b", "main", "--object-format=" + object_format], path, env)[0] == 0
    prefix = rng.choice(("lib", "src/pkg", "lib/é space", "a/b/c/d"))
    wrap = rng.choice((False, True))
    flat = os.path.join(path, "anchor")
    nested = os.path.join(path, prefix, "anchor")
    before, after = (flat, nested) if wrap else (nested, flat)
    os.makedirs(os.path.dirname(before), exist_ok=True)
    with open(before, "w") as f:
        f.write("base %d\n" % rng.randrange(1000))
    assert git(["add", "-A"], path, env)[0] == 0
    assert git(["commit", "-qm", "base"], path, env)[0] == 0
    assert git(["branch", "topic"], path, env)[0] == 0
    os.makedirs(os.path.dirname(after), exist_ok=True)
    os.rename(before, after)
    if conflict:
        with open(after, "w") as f:
            f.write("upstream change\n")
    with open(os.path.join(path, "maintainer"), "w") as f:
        f.write("main\n")
    assert git(["add", "-A"], path, env)[0] == 0
    assert git(["commit", "-qm", "move"], path, env)[0] == 0
    assert git(["switch", "-q", "topic"], path, env)[0] == 0
    if conflict:
        with open(before, "w") as f:
            f.write("topic change\n")
    for n in range(rng.randrange(1, 4)):
        with open(os.path.join(os.path.dirname(before), "new-%d" % n), "w") as f:
            f.write("topic %d\n" % rng.randrange(1000))
    assert git(["add", "-A"], path, env)[0] == 0
    assert git(["commit", "-qm", "addition"], path, env)[0] == 0
    return prefix


def make_strategy_merge_repo(path, rng, env, ngit, shared=False):
    """Make a history with two picks and a merge, optionally installing a strategy."""
    os.mkdir(path)
    def git_step(*args):
        status, out, err = git(list(args), path, env)
        assert status == 0, (args, err)
        return out.strip().decode()
    git_step("init", "-q", "-b", "main")
    shared_lines = ["top\n"] + ["%d\n" % rng.randrange(1000) for _ in range(6)] + ["bottom\n"] if shared else []
    if shared:
        with open(os.path.join(path, "shared"), "w") as f:
            f.writelines(shared_lines)
        git_step("add", "shared")
    git_step("commit", "--allow-empty", "-qm", "base")
    git_step("branch", "topic")
    git_step("branch", "side")
    content = {}
    tips = {}
    for branch in ("main", "topic", "side"):
        git_step("switch", "-q", branch)
        content[branch] = "%s %d\n" % (branch, rng.randrange(1000))
        name = branch + "-file"
        with open(os.path.join(path, name), "w") as f:
            f.write(content[branch])
        git_step("add", name)
        if shared and branch in ("side", "topic"):
            lines = shared_lines.copy()
            lines[0 if branch == "topic" or shared == "conflict" else -1] = branch + "\n"
            with open(os.path.join(path, "shared"), "w") as f:
                f.writelines(lines)
            git_step("add", "shared")
        git_step("commit", "-qm", branch)
        tips[branch] = git_step("rev-parse", "HEAD")
    git_step("switch", "-q", "topic")
    favor = ["-X", "ours"] if shared == "conflict" else []
    git_step("merge", "-q", "--no-ff", *favor, "-m", "topic and side", "side")
    if ngit is None:
        return
    helper_dir = os.path.join(os.path.dirname(path), "strategy-bin")
    os.mkdir(helper_dir)
    helper = os.path.join(helper_dir, "git-merge-test-recreate")
    with open(helper, "w") as f:
        f.write("#!/bin/sh\nset -eu\nprintf 'strategy input: <%s>\\n' \"$@\"\n"
                "mode=\nfor arg; do\n  [ \"$arg\" != HEAD ] || mode=both\n"
                "  last=$arg\ndone\n"
                'if [ -z "$mode" ]; then\n'
                f'  case "$last" in\n    {tips["topic"]}) mode=topic;;\n'
                f'    {tips["side"]}) mode=side;;\n    *) exit 2;;\n  esac\nfi\n')
        for branch, opposite in (("topic", "side"), ("side", "topic")):
            f.write(f'if [ "$mode" != {opposite} ]; then\n'
                    f'  printf %s {shlex.quote(content[branch])} >{branch}-file\n'
                    f'  {shlex.quote(ngit)} add -- {branch}-file\nfi\n')
    os.chmod(helper, 0o755)
    env["PATH"] = helper_dir + os.pathsep + env["PATH"]


def make_repo(path, rng, env, mode):
    os.mkdir(path)
    assert git(["init", "-q", "-b", "main"], path, env)[0] == 0
    assert git(["config", "rebase.backend", "apply"], path, env)[0] == 0
    if mode == "renormalize":
        entries = {
            "change": b"one\r\ntwo\r\nthree\r\n",
            "delete": b"one\r\ntwo\r\nthree\r\n",
        }
        for name, data in entries.items():
            with open(os.path.join(path, name), "wb") as f:
                f.write(data)
        assert git(["add", "-A"], path, env)[0] == 0
        assert git(["commit", "-qm", "base"], path, env)[0] == 0
        assert git(["branch", "topic"], path, env)[0] == 0
        entries = {"change": b"one\ntwo\nmain\n", "delete": b"one\ntwo\nthree\n",
                   ".gitattributes": b"* text\n"}
        for name, data in entries.items():
            with open(os.path.join(path, name), "wb") as f:
                f.write(data)
        assert git(["add", "-A"], path, env)[0] == 0
        assert git(["commit", "-qm", "upstream"], path, env)[0] == 0
        assert git(["switch", "-q", "topic"], path, env)[0] == 0
        with open(os.path.join(path, "change"), "wb") as f:
            f.write(b"topic\r\ntwo\r\nthree\r\n")
        os.unlink(os.path.join(path, "delete"))
        assert git(["add", "-A"], path, env)[0] == 0
        assert git(["commit", "-qm", "topic"], path, env)[0] == 0
        return
    full = os.path.join(path, "base")
    with open(full, "w") as f:
        f.write("".join("%d\n" % n for n in range(1, 11)))
    assert git(["add", "-A"], path, env)[0] == 0
    assert git(["commit", "-qm", "base"], path, env)[0] == 0
    if mode in ("replay", "overlap", "conflict", "same", "empty"):
        assert git(["switch", "-qc", "topic"], path, env)[0] == 0
        if mode == "same":
            with open(os.path.join(path, "same"), "w") as f: f.write("same\n")
            assert git(["add", "-A"], path, env)[0] == 0
            assert git(["commit", "-qm", "same-topic"], path, env)[0] == 0
        elif mode == "empty":
            assert git(["commit", "--allow-empty", "-qm", "empty-topic"], path, env)[0] == 0
            with open(os.path.join(path, "topic-file"), "w") as f: f.write("topic\n")
            assert git(["add", "-A"], path, env)[0] == 0
            assert git(["commit", "-qm", "topic"], path, env)[0] == 0
        elif mode in ("overlap", "conflict"):
            with open(full) as f: text = f.read()
            with open(full, "w") as f: f.write(text.replace("5\n", "five-topic\n"))
            assert git(["add", "-A"], path, env)[0] == 0
            assert git(["commit", "-qm", "topic"], path, env)[0] == 0
        else:
            for commit in range(rng.randrange(1, 4)):
                name = "topic-%d" % commit
                with open(os.path.join(path, name), "w") as f:
                    f.write("%d-%d%s\n" % (commit, rng.randrange(1000),
                                           "  " if rng.randrange(2) else ""))
                assert git(["add", "-A"], path, env)[0] == 0
                assert git(["commit", "-qm", "t%d" % commit], path, env)[0] == 0
        assert git(["switch", "-q", "main"], path, env)[0] == 0
        if mode == "same":
            with open(os.path.join(path, "same"), "w") as f: f.write("same\n")
        elif mode == "overlap":
            with open(full) as f: text = f.read()
            with open(full, "w") as f: f.write(text.replace("7\n", "seven-up\n"))
        elif mode == "conflict":
            with open(full) as f: text = f.read()
            with open(full, "w") as f: f.write(text.replace("5\n", "seven-up\n"))
        else:
            with open(os.path.join(path, "upstream"), "w") as f:
                f.write("upstream\n")
        assert git(["add", "-A"], path, env)[0] == 0
        assert git(["commit", "-qm", "upstream"], path, env)[0] == 0
        assert git(["switch", "-q", "topic"], path, env)[0] == 0
    else:
        for commit in range(rng.randrange(1, 8)):
            name = rng.choice(["a", "b", "sub/c"])
            full = os.path.join(path, name)
            os.makedirs(os.path.dirname(full), exist_ok=True)
            with open(full, "a") as f:
                f.write("%d-%d%s\n" % (commit, rng.randrange(1000),
                                       "  " if rng.randrange(2) else ""))
            assert git(["add", "-A"], path, env)[0] == 0
            assert git(["commit", "-qm", "c%d" % commit], path, env)[0] == 0


def compare_apply_controls(root, ngit, env, rng, action, verbose):
    source = os.path.join(root, "source")
    os.mkdir(source)

    def write(path, name, text):
        with open(os.path.join(path, name), "w", encoding="utf-8") as f:
            f.write(text + "\n")

    setup_env = dict(env, GIT_AUTHOR_DATE="1600000000 +0330") if action == "context" else env

    def setup(*args):
        result = git(list(args), source, setup_env)
        assert result[0] == 0, (args, result)

    path = rng.choice(["tracked", "été name"])
    base, topic, upstream, resolution = rng.sample(range(1000), 4)
    setup("init", "-q", "-b", "main")
    context = action == "context"
    write(source, path, "%d\n2\n3\n4\n5" % base if context else str(base))
    write(source, "local", "clean")
    setup("add", "-A")
    setup("commit", "-qm", "base")
    setup("switch", "-qc", "topic")
    write(source, path, "%d\n%d\n3\n4\n5" % (base, topic) if context else str(topic))
    setup("commit", "-qam", "topic", "-m", "topic message body")
    if not context:
        setup("commit", "--allow-empty", "-qm", "empty", "-m", "empty message body")
    write(source, "third", str(rng.randrange(1000)))
    setup("add", "third")
    setup("commit", "-qm", "third")
    setup("switch", "-q", "main")
    write(source, path, "%d\n2\n3\n4\n5" % upstream if context else str(upstream))
    setup("commit", "-qam", "upstream")
    setup("switch", "-q", "topic")
    write(source, "local", "dirty")

    repos = [(exe, os.path.join(root, label)) for exe, label in ((GIT, "git"), (ngit, "ngit"))]
    for _, repo in repos:
        shutil.copytree(source, repo)
        git(["update-index", "-q", "--refresh"], repo, env)

    def compare(args):
        outcomes = []
        for exe, repo in repos:
            output = run([exe, *args], repo, env)
            index = git(["ls-files", "--stage"], repo, env)
            outcomes.append((output, tree_digest(repo), index, ref_inventory(exe, repo, env)))
        fields = ("output", "files and reflogs", "index", "refs")
        differences = [field for field, left, right in zip(fields, *outcomes) if left != right]
        if differences:
            print("apply %s: %s differ" % (" ".join(args), ", ".join(differences)), file=sys.stderr)
            if "output" in differences:
                print("git=%r ngit=%r" % (outcomes[0][0], outcomes[1][0]), file=sys.stderr)
        return bool(differences)

    options = ["-C0", "--committer-date-is-author-date"] if context else []
    if verbose:
        options += ["--verbose"]
    failed = compare(["rebase", "--apply", "--autostash", *options, "main"])
    failed |= compare(["status", "--long"])
    failed |= compare(["rebase", "--show-current-patch"])
    if context:
        return failed
    if action == "continue":
        for _, repo in repos:
            write(repo, path, str(resolution))
        failed |= compare(["add", "--", path])
    failed |= compare(["rebase", "--" + action])
    if action in ("continue", "skip"):
        failed |= compare(["status", "--long"])
        failed |= compare(["rebase", "--show-current-patch"])
        failed |= compare(["rebase", "--skip"])
    return failed


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=10)
    parser.add_argument("--cases", type=int)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    if args.seconds <= 0:
        parser.error("--seconds must be positive")
    if args.cases is not None and args.cases <= 0:
        parser.error("--cases must be positive")
    ngit = os.path.abspath(args.ngit)
    global GIT
    GIT = shutil.which("git")
    if not GIT:
        parser.error("git not found in PATH")
    seeds = []
    for part in args.seeds.split(","):
        if "-" in part:
            a, b = map(int, part.split("-", 1)); seeds.extend(range(a, b + 1))
        else:
            seeds.append(int(part))
    cases = differences = 0
    for seed_index, seed in enumerate(seeds):
        seed_started = time.monotonic()
        rng = random.Random(seed)
        seed_cases = 0
        seed_limit = (None if args.cases is None else
                      (args.cases - cases + len(seeds) - seed_index - 1) //
                      (len(seeds) - seed_index))
        while ((seed_cases < seed_limit) if args.cases is not None else
               (time.monotonic() - seed_started < args.seconds or seed_cases == 0)):
            root = subprocess.check_output(
                ["sh", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'], text=True).strip()
            home = os.path.join(root, "home"); os.mkdir(home)
            env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
            env.update(HOME=home, LC_ALL="C", GIT_CONFIG_NOSYSTEM="1",
                       GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@example",
                       GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@example",
                       GIT_EDITOR="true",
                       GIT_AUTHOR_DATE="1700000000 +0000",
                       GIT_COMMITTER_DATE="1700000000 +0000")
            if cases % 32 == 31:
                actions = ("continue", "skip", "abort", "quit", "context")
                action = actions[cases // 32 % len(actions)]
                verbose = cases // 32 % 2 == 0
                failed = compare_apply_controls(root, ngit, env, rng, action, verbose)
                if failed:
                    differences += 1
                    print("seed %d case %d: apply %s%s" %
                          (seed, cases, action, " (kept %s)" % root if args.keep else ""),
                          file=sys.stderr)
                if not (args.keep and failed):
                    shutil.rmtree(root)
                cases += 1
                seed_cases += 1
                continue
            source = os.path.join(root, "source")
            mode = ("builtin-merge" if cases % 32 == 1 else
                    "subtree" if cases % 32 == 7 else
                    "renormalize" if cases % 32 == 5 else
                    "replay" if cases % 32 in (9, 19, 20, 21, 22, 23, 24, 25, 26, 27) else
                    "empty" if cases % 32 in (16, 17, 18) else
                    "same" if cases % 32 in (12, 13, 14, 15) else
                    "overlap" if cases % 16 in (10, 11) else
                    "conflict" if cases % 32 in (28, 29) else
                    "replay" if cases % 2 == 0 else "noop")
            if mode == "builtin-merge":
                builtin_cases = (
                    ("ours", False, None),
                    ("resolve", True, "debug-unpack"),
                    ("resolve", True, "debug-unpack"),
                    ("resolve", False, None),
                    ("resolve", True, None),
                    ("subtree", True, None),
                    ("recursive", True, None),
                    ("subtree", "conflict", "ours"),
                    ("resolve", True, "verbose"),
                    ("resolve", True, "ours"),
                    ("resolve", True, "dry-run"),
                )
                builtin_variant = cases // 32 % len(builtin_cases)
                strategy, shared, strategy_option = builtin_cases[builtin_variant]
                if builtin_variant == 2:
                    editor = os.path.join(root, "synthetic-merge")
                    with open(editor, "w") as script:
                        script.write("#!/bin/sh\nprintf 'reset topic~1\nmerge side # replay\n' >\"$1\"\n")
                    os.chmod(editor, 0o755)
                    env.update(GIT_SEQUENCE_EDITOR=editor, GIT_EDITOR="false",
                               GIT_AUTHOR_NAME="Synthetic Author")
                make_strategy_merge_repo(source, rng, env, None, shared=shared)
            elif mode == "subtree":
                subtree_variant = cases // 32 % 8
                if subtree_variant >= 6:
                    make_strategy_merge_repo(source, rng, env, ngit)
                else:
                    prefix = make_subtree_repo(source, rng, env, subtree_variant == 5)
            else:
                make_repo(source, rng, env, mode)
            gd, nd = os.path.join(root, "git"), os.path.join(root, "ngit")
            shutil.copytree(source, gd); shutil.copytree(source, nd)
            upstream = "HEAD" if mode == "noop" else "main"
            opts = [["--apply"], ["--apply", "--whitespace=nowarn"],
                    ["--whitespace=nowarn"], ["--whitespace=fix"], ["-C", "2"], [], ["-C", "100"],
                    ["-C", "7"], ["--apply"]][(cases % 16) // 2]
            if mode == "builtin-merge":
                opts = ["--rebase-merges", "--strategy=" + strategy]
                if builtin_variant == 2:
                    opts += ["--interactive"]
                if strategy_option:
                    opts += ["-X", strategy_option]
            elif mode == "subtree":
                if subtree_variant >= 6:
                    opts = ["--rebase-merges", "--strategy=test-recreate"]
                    if subtree_variant == 7:
                        opts.append("-Xflag")
                else:
                    opts = (["--strategy=subtree"] if subtree_variant >= 4 else
                            [("-Xsubtree", "-Xsubtree=")[subtree_variant - 2]] if subtree_variant >= 2 else
                            ["-Xsubtree=" + (prefix if subtree_variant == 0 else "missing")])
            elif mode == "renormalize":
                variant = cases // 32 % 5
                if variant:
                    for repo in (gd, nd):
                        assert git(["config", "merge.renormalize", "true"], repo, env)[0] == 0
                opts = ["--merge"] + (["-Xrenormalize"] if variant == 0 else
                                      ["-Xno-renormalize"] if variant == 2 else [])
            elif mode == "replay" and cases % 32 == 0:
                opts = ["--onto", "main...topic"]
            elif mode == "replay" and cases % 32 == 2:
                opts = ["--fork-point"]
            elif mode == "noop" and cases % 32 == 3:
                opts = ["--no-fork-point"]
            elif mode == "replay" and cases % 32 == 4:
                opts = ["--keep-base"]
            elif mode == "replay" and cases % 32 == 6:
                opts = ["--root"]
                upstream = "topic"
            elif mode == "replay" and cases % 32 == 8:
                opts = ["--apply", "--root"]
                upstream = "topic"
            elif mode == "replay" and cases % 32 == 9:
                variant = cases // 32 % 6
                if variant < 2:
                    opts = ["--strategy", ("ngit-test-missing", "octopus")[variant]]
                else:
                    helper_dir = os.path.join(root, "bin")
                    os.mkdir(helper_dir)
                    helper = os.path.join(helper_dir, "git-merge-ngit-test-strategy")
                    with open(helper, "w") as f:
                        f.write("#!/bin/sh\nprintf '<%%s>\\n' \"$@\"\n"
                                "printf 'strategy stderr\\n' >&2\n"
                                "exit %d\n" % (0, 1, 2, 7)[variant - 2])
                    os.chmod(helper, 0o755)
                    env["PATH"] = helper_dir + os.pathsep + env["PATH"]
                    opts = ["--strategy=ngit-test-strategy", "-Xmode=%d" % rng.randrange(1000),
                            "-Xflag"]
            elif mode == "overlap" and cases % 16 == 10:
                opts = ["--strategy=recursive"]
            elif mode == "overlap" and cases % 16 == 11:
                opts = ["-X", "ours"]
            elif mode == "same":
                opts = (["--apply", "--reapply-cherry-picks", "--empty=drop"]
                        if cases % 32 == 15 else
                        ["--reapply-cherry-picks", "--empty=" +
                         ("drop" if cases % 32 == 12 else "keep" if cases % 32 == 13 else "stop")])
            elif mode == "empty":
                opts = ["--no-keep-empty" if cases % 32 == 16 else "--keep-empty"]
            elif mode == "replay" and cases % 32 in (19, 20, 21):
                opts = [["--committer-date-is-author-date"], ["--ignore-date"],
                        ["--reset-author-date"]][cases % 32 - 19]
            elif mode == "replay" and cases % 32 in (22, 23, 24, 25, 26, 27):
                opts = {22: ["--signoff"], 23: ["--force-rebase"], 24: ["--stat"],
                        25: ["--no-verify"], 26: ["--ignore-whitespace"],
                        27: ["--exec", "true", "--exec", "true"]}[cases % 32]
            elif cases % 32 == 30:
                combos = (
                    ["--whitespace=bogus", "--root", "--keep-base"],
                    ["--apply", "--keep-empty", "--no-keep-empty", "--empty=drop"],
                    ["--apply", "--keep-empty", "--keep-base"],
                    ["--whitespace=fix"],
                    ["--ignore-whitespace", "--whitespace=nowarn"],
                    ["--apply", "--ignore-whitespace", "--whitespace=nowarn"],
                    ["--apply", "-C", "2", "--no-keep-empty"],
                    ["--apply", "--keep-base", "--reapply-cherry-picks"],
                    ["--whitespace=nowarn", "--reschedule-failed-exec"],
                    ["--apply", "--merge", "--empty=ask"],
                    ["--apply", "-i", "--empty=ask"],
                    ["--whitespace=fix", "--ignore-whitespace", "--empty=bogus"],
                    ["--apply", "--no-keep-empty", "--keep-empty"],
                )
                variant = cases // 32 % len(combos)
                opts = combos[variant]
                if variant == 0:
                    upstream = ""
                if variant == 2:
                    for repo in (gd, nd):
                        with open(os.path.join(repo, "base"), "a") as dirty:
                            dirty.write("dirty worktree\n")
                if variant == 3:
                    for repo in (gd, nd):
                        assert git(["config", "rebase.rebaseMerges", "true"], repo, env)[0] == 0
                    upstream = ""
            command = ["rebase"] + opts + ([upstream] if upstream else [])
            outputs = [run([GIT, *command], gd, env), run([ngit, *command], nd, env)]
            cases += 1; seed_cases += 1
            indexes = [run([GIT, "ls-files", "--stage"], path, env)
                       for path in (gd, nd)]
            objects = [object_inventory(exe, path, env)
                       for exe, path in ((GIT, gd), (ngit, nd))]
            refs = [ref_inventory(exe, path, env)
                    for exe, path in ((GIT, gd), (ngit, nd))]
            mismatch = (outputs[0] != outputs[1] or tree_digest(gd) != tree_digest(nd)
                        or indexes[0] != indexes[1] or objects[0] != objects[1]
                        or refs[0] != refs[1])
            if mismatch:
                differences += 1
                print("seed %d case %d: rebase %s %s%s" %
                      (seed, cases, " ".join(opts), upstream, " (kept %s)" % root if args.keep else ""), file=sys.stderr)
                print("git stdout=%r ngit stdout=%r" % (outputs[0][1], outputs[1][1]), file=sys.stderr)
                print("git stderr=%r ngit stderr=%r" % (outputs[0][2], outputs[1][2]), file=sys.stderr)
                print("exit git=%d ngit=%d; stdout_equal=%s stderr_equal=%s tree_equal=%s index_equal=%s objects_equal=%s refs_equal=%s" %
                      (outputs[0][0], outputs[1][0], outputs[0][1] == outputs[1][1],
                       outputs[0][2] == outputs[1][2], tree_digest(gd) == tree_digest(nd),
                       indexes[0] == indexes[1], objects[0] == objects[1], refs[0] == refs[1]), file=sys.stderr)
                if args.keep:
                    print(root, file=sys.stderr)
            if mode == "builtin-merge" and builtin_variant == 2:
                resume_env = dict(env, GIT_EDITOR="true", GIT_AUTHOR_NAME="Resume Author")
                for command in (["status", "--long"], ["rebase", "--continue"]):
                    git_status = run([GIT, *command], gd, resume_env)
                    ngit_status = run([ngit, *command], nd, resume_env)
                    if (git_status != ngit_status or tree_digest(gd) != tree_digest(nd)
                            or git(["ls-files", "--stage"], gd, env) != git(["ls-files", "--stage"], nd, env)
                            or ref_inventory(GIT, gd, env) != ref_inventory(ngit, nd, env)):
                        differences += 1
                        print(f"seed {seed} case {cases}: synthetic merge {' '.join(command)} differs",
                              file=sys.stderr)
            if mode == "conflict":
                if args.keep:
                    shutil.copytree(gd, os.path.join(root, "git-stopped"))
                    shutil.copytree(nd, os.path.join(root, "ngit-stopped"))
                    shutil.copytree(os.path.join(gd, ".git", "rebase-apply"),
                                    os.path.join(root, "git-state-before-continue"))
                    shutil.copytree(os.path.join(nd, ".git", "rebase-apply"),
                                    os.path.join(root, "ngit-state-before-continue"))
                status_before = [tree_digest(gd), tree_digest(nd)]
                statuses = [run([GIT, "status", "--short"], gd, env),
                            run([ngit, "status", "--short"], nd, env)]
                status_unchanged = (status_before[0] == tree_digest(gd)
                                    and status_before[1] == tree_digest(nd))
                if statuses[0] != statuses[1] or not status_unchanged:
                    differences += 1
                    print("seed %d case %d: status during conflict differs; exit %d/%d stdout=%s stderr=%s state_unchanged=%s" %
                          (seed, cases, statuses[0][0], statuses[1][0],
                           statuses[0][1] == statuses[1][1], statuses[0][2] == statuses[1][2],
                           status_unchanged), file=sys.stderr)
                abort_g, abort_n = os.path.join(root, "abort-g"), os.path.join(root, "abort-n")
                shutil.copytree(gd, abort_g); shutil.copytree(nd, abort_n)
                skip_g, skip_n = os.path.join(root, "skip-g"), os.path.join(root, "skip-n")
                shutil.copytree(gd, skip_g); shutil.copytree(nd, skip_n)
                # Resolve the same conflicted path in each copy and continue.
                # The apply backend keeps this behavior across the command
                # boundary, so this also exercises persisted backend state.
                for path, exe in ((gd, GIT), (nd, ngit)):
                    with open(os.path.join(path, "base"), "w") as f:
                        f.write("resolved\n")
                    run([exe, "add", "base"], path, env)
                continued = [run([GIT, "rebase", "--continue"], gd, env),
                             run([ngit, "rebase", "--continue"], nd, env)]
                cont_indexes = [run([GIT, "ls-files", "--stage"], path, env)
                                for path in (gd, nd)]
                cont_objects = [object_inventory(exe, path, env)
                                for exe, path in ((GIT, gd), (ngit, nd))]
                cont_refs = [ref_inventory(exe, path, env)
                             for exe, path in ((GIT, gd), (ngit, nd))]
                if (continued[0] != continued[1] or tree_digest(gd) != tree_digest(nd)
                        or cont_indexes[0] != cont_indexes[1]
                        or cont_objects[0] != cont_objects[1]
                        or cont_refs[0] != cont_refs[1]):
                    differences += 1
                    print("seed %d case %d: continue after conflict differs; exit %d/%d, stdout %s, stderr %s, tree %s, index %s, objects %s, refs %s" %
                          (seed, cases, continued[0][0], continued[1][0],
                           continued[0][1] == continued[1][1],
                           continued[0][2] == continued[1][2],
                           tree_digest(gd) == tree_digest(nd),
                           cont_indexes[0] == cont_indexes[1],
                           cont_objects[0] == cont_objects[1],
                           cont_refs[0] == cont_refs[1]), file=sys.stderr)
                    print("continue git=%r ngit=%r" %
                          (continued[0][1], continued[1][1]), file=sys.stderr)
                # A stopped apply rebase must still be abortable.  Compare
                # the command and the complete repository after that step;
                # this catches state that is invisible in the initial output.
                show_before = [tree_digest(abort_g), tree_digest(abort_n)]
                shown = [run([GIT, "rebase", "--show-current-patch"], abort_g, env),
                         run([ngit, "rebase", "--show-current-patch"], abort_n, env)]
                show_unchanged = (show_before[0] == tree_digest(abort_g)
                                  and show_before[1] == tree_digest(abort_n))
                if shown[0] != shown[1] or not show_unchanged:
                    differences += 1
                    print("seed %d case %d: show-current-patch after conflict differs; exit %d/%d stdout=%s stderr=%s state_unchanged=%s" %
                          (seed, cases, shown[0][0], shown[1][0],
                           shown[0][1] == shown[1][1], shown[0][2] == shown[1][2],
                           show_unchanged), file=sys.stderr)
                    if shown[0][1] != shown[1][1]:
                        print("show git=%r ngit=%r" % (shown[0][1][:160], shown[1][1][:160]),
                              file=sys.stderr)
                aborted = [run([GIT, "rebase", "--abort"], abort_g, env),
                           run([ngit, "rebase", "--abort"], abort_n, env)]
                abort_indexes = [run([GIT, "ls-files", "--stage"], path, env)
                                 for path in (abort_g, abort_n)]
                abort_objects = [object_inventory(exe, path, env)
                                 for exe, path in ((GIT, abort_g), (ngit, abort_n))]
                abort_refs = [ref_inventory(exe, path, env)
                              for exe, path in ((GIT, abort_g), (ngit, abort_n))]
                abort_mismatch = (aborted[0] != aborted[1]
                                  or tree_digest(abort_g) != tree_digest(abort_n)
                                  or abort_indexes[0] != abort_indexes[1]
                                  or abort_objects[0] != abort_objects[1]
                                  or abort_refs[0] != abort_refs[1])
                if abort_mismatch:
                    differences += 1
                    print("seed %d case %d: abort after conflict differs" %
                          (seed, cases), file=sys.stderr)
                skipped = [run([GIT, "rebase", "--skip"], skip_g, env),
                           run([ngit, "rebase", "--skip"], skip_n, env)]
                skip_indexes = [run([GIT, "ls-files", "--stage"], path, env)
                                for path in (skip_g, skip_n)]
                skip_objects = [object_inventory(exe, path, env)
                                for exe, path in ((GIT, skip_g), (ngit, skip_n))]
                skip_refs = [ref_inventory(exe, path, env)
                             for exe, path in ((GIT, skip_g), (ngit, skip_n))]
                if (skipped[0] != skipped[1] or tree_digest(skip_g) != tree_digest(skip_n)
                        or skip_indexes[0] != skip_indexes[1]
                        or skip_objects[0] != skip_objects[1]
                        or skip_refs[0] != skip_refs[1]):
                    differences += 1
                    print("seed %d case %d: skip after conflict differs" %
                          (seed, cases), file=sys.stderr)
            if not args.keep:
                shutil.rmtree(root)
    print("%d cases, %d differences" % (cases, differences))
    return 1 if differences or cases == 0 else 0


if __name__ == "__main__":
    sys.exit(main())
