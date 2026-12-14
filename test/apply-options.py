#!/usr/bin/env python3
"""Compare apply output and tree/index effects with Git 2.47.3."""
import hashlib
import os
from pathlib import Path
import shutil
import stat
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
NGIT = os.environ.get("NGIT_APPLY_COMMAND", str(ROOT / "bin/ngit"))
MATCH = os.environ.get("APPLY_OPTIONS_MATCH", "")
passed = failed = 0


def run(argv, cwd, env, data=None):
    p = subprocess.run(argv, cwd=cwd, env=env, input=data, stdout=subprocess.PIPE,
                       stderr=subprocess.PIPE, timeout=20)
    return p.returncode, p.stdout, p.stderr


def git(repo, env, *args):
    rc, out, err = run(["git", *args], repo, env)
    if rc:
        raise RuntimeError(f"fixture git {args!r}: {rc} {err!r}")
    return out


def init(repo, env):
    repo.mkdir()
    git(repo, env, "init", "-q", "-b", "main")
    for name, data in {"a.txt": b"alpha\nbeta\ngamma\n", "d/b.txt": b"one\ntwo\nthree\n",
                       "keep.txt": b"keep\n", "binary.bin": b"old\0binary\377\n"}.items():
        p = repo / name
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_bytes(data)
    git(repo, env, "add", "-A")
    git(repo, env, "-c", "user.name=Fixture", "-c", "user.email=fixture@example.test",
        "commit", "-qm", "base")


def patch_for(parent, env, label, edits, executable_paths=(), base_edits=None, unified=3):
    src = parent / ("src-" + label)
    init(src, env)
    if base_edits:
        for name, data in base_edits.items():
            p = src / name
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_bytes(data)
        git(src, env, "add", "-A")
        git(src, env, "-c", "user.name=Fixture", "-c", "user.email=fixture@example.test",
            "commit", "-qm", "context base")
    for name, data in edits.items():
        p = src / name
        p.parent.mkdir(parents=True, exist_ok=True)
        if data is None:
            p.unlink()
        else:
            p.write_bytes(data)
            git(src, env, "add", "-N", "--", name)
    for name in executable_paths:
        p = src / name
        p.chmod(p.stat().st_mode | 0o111)
    return git(src, env, "diff", "--binary", f"-U{unified}", "HEAD")


def state(repo, env):
    tree = []
    for p in sorted(repo.rglob("*")):
        rel = p.relative_to(repo)
        if rel.parts[0] == ".git":
            continue
        if p.is_symlink():
            raw = b"link\0" + os.readlink(p).encode()
            mode = stat.S_IFLNK | stat.S_IMODE(p.lstat().st_mode)
        elif p.is_file():
            raw = b"file\0" + p.read_bytes()
            mode = stat.S_IFREG | stat.S_IMODE(p.stat().st_mode)
        elif p.is_dir():
            raw = b"dir\0"
            mode = stat.S_IFDIR | stat.S_IMODE(p.stat().st_mode)
        else:
            continue
        tree.append((str(rel), mode, hashlib.sha256(raw).digest()))
    return tree, run(["git", "ls-files", "-s", "-z"], repo, env)


def compare(parent, env, label, opts, patch, stdin=False, case_env=None, setup=None):
    global passed, failed
    if MATCH and MATCH not in label:
        return
    results, states = [], []
    ancestor_file = parent / "fake-ancestor.index"
    case_env = case_env or env
    for executable in (["git"], [NGIT]):
        repo = parent / "repo"
        if repo.exists():
            shutil.rmtree(repo)
        outside = parent / "apply-escape.txt"
        if label.startswith("unsafe traversal"):
            outside.write_bytes(b"before\n")
        init(repo, env)
        if setup:
            setup(repo)
        argv = [*executable, "apply", *[
            a.replace("@@INDEX@@", str(ancestor_file)) for a in opts]]
        if ancestor_file.exists():
            ancestor_file.unlink()
        if stdin:
            result = run(argv, repo, case_env, patch)
        else:
            pf = parent / "input.patch"
            pf.write_bytes(patch)
            result = run([*argv, str(pf)], repo, case_env)
        results.append(result)
        observed = [state(repo, env)]
        if label.startswith("unsafe traversal"):
            observed.append(outside.read_bytes() if outside.exists() else None)
        if any("--build-fake-ancestor=" in a for a in opts):
            auxenv = env.copy()
            auxenv["GIT_INDEX_FILE"] = str(ancestor_file)
            observed.append(run(["git", "ls-files", "-s", "-z"], repo, auxenv))
        states.append(tuple(observed))
    ok = results[0] == results[1] and states[0] == states[1]
    if ok:
        passed += 1
    else:
        failed += 1
        print(f"FAIL {label}: result_equal={results[0] == results[1]} state_equal={states[0] == states[1]}")
        if results[0] != results[1]:
            print(f"  git={results[0]!r}\n  ngit={results[1]!r}")


def main():
    with tempfile.TemporaryDirectory(prefix="ngit-apply-options-", dir=os.environ.get("TMPDIR")) as tmp:
        parent = Path(tmp)
        home = parent / "home"
        home.mkdir()
        env = {k: v for k, v in os.environ.items()
               if not k.startswith("GIT_") and (not k.startswith("NGIT_") or
                                                 k in ("NGIT_NELISP", "NGIT_NELISP_ROOT"))
               and k not in ("EDITOR", "VISUAL")}
        env.update(HOME=str(home), LC_ALL="C", TZ="UTC", GIT_CONFIG_NOSYSTEM="1",
                   GIT_AUTHOR_NAME="Fixture", GIT_AUTHOR_EMAIL="fixture@example.test",
                   GIT_COMMITTER_NAME="Fixture", GIT_COMMITTER_EMAIL="fixture@example.test",
                   GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
        normal = patch_for(parent, env, "normal", {
            "a.txt": b"alpha\nBETA\ngamma\n", "d/b.txt": b"one\nTWO\nthree\n",
            "binary.bin": b"new\0binary\376\n"})
        added = patch_for(parent, env, "added", {"new/deep.txt": b"added\n"})
        deleted = patch_for(parent, env, "deleted", {"keep.txt": None})
        mode_change = patch_for(parent, env, "mode", {}, ["keep.txt"])
        whitespace_patch = patch_for(parent, env, "whitespace", {"a.txt": b"alpha\nbeta \ngamma\n"})
        context_patch = patch_for(
            parent, env, "context", {"a.txt": b"alpha word\nBETA\ngamma\n"},
            base_edits={"a.txt": b"alpha word\nbeta\ngamma\n"})
        zero_context = patch_for(parent, env, "zero-context",
                                 {"a.txt": b"alpha\nBETA\ngamma\n"}, unified=0)
        partial = patch_for(parent, env, "partial", {
            "a.txt": b"ALPHA\nbeta\ngamma\n", "d/b.txt": b"one\nTWO\nthree\n"})
        many_base = b"".join(f"line-{i:02d}\n".encode() for i in range(30))
        many_changed = many_base.replace(b"line-01\n", b"changed-one\n").replace(
            b"line-28\n", b"changed-two\n")
        two_hunks = patch_for(parent, env, "two-hunks", {"a.txt": many_changed},
                              base_edits={"a.txt": many_base})
        conflict_patch = patch_for(parent, env, "threeway", {
            "a.txt": b"alpha\nTHEIRS\ngamma\n"})
        binary_threeway = patch_for(parent, env, "threeway-binary", {
            "binary.bin": b"new\0binary\376\n"})
        new_deleted = patch_for(parent, env, "new-deleted", {
            "fresh/file.txt": b"fresh\n", "keep.txt": None})
        mode_and_text = patch_for(parent, env, "mode-text", {"keep.txt": b"changed\n"},
                                  executable_paths=("keep.txt",))
        missing_preimage = patch_for(parent, env, "missing-preimage", {
            "a.txt": b"alpha\nBETA\ngamma\n"})
        rename_copy_src = parent / "src-rename-copy"
        init(rename_copy_src, env)
        git(rename_copy_src, env, "mv", "keep.txt", "renamed.txt")
        shutil.copyfile(rename_copy_src / "a.txt", rename_copy_src / "copied.txt")
        git(rename_copy_src, env, "add", "copied.txt")
        rename_copy = git(rename_copy_src, env, "diff", "--binary", "-M", "-C",
                          "--find-copies-harder", "HEAD")
        cases = []
        def add(label, opts, data=normal, stdin=False, setup=None):
            cases.append((label, opts, data, stdin, None, setup))

        # Path filtering checks that the last matching rule takes precedence.
        filters = [["--include=a.txt"], ["--include=d/*"], ["--exclude=a.txt"],
                   ["--exclude=d/*"], ["--include=a.txt", "--exclude=a.txt"],
                   ["--exclude=a.txt", "--include=a.txt"], ["--include=*.txt", "--exclude=d/*"],
                   ["--exclude=d/*", "--include=*.txt"], ["--include=a.txt", "--include=d/*"],
                   ["--include=missing"], ["--exclude=missing"], ["--include=a.txt", "--stat"],
                   ["--stat", "--include=a.txt"], ["--exclude=d/*", "--numstat"],
                   ["--numstat", "--exclude=d/*"]]
        for x in filters: add("filter " + " ".join(x), x)
        # Strip count and directory prefix options.
        paths = [["--directory=x"], ["--directory", "x"], ["-p0"], ["-p1"], ["-p", "1"],
                 ["-p2"], ["--directory=x", "-p1"], ["-p1", "--directory=x"],
                 ["--directory=x", "--include=a.txt"], ["--include=a.txt", "--directory=x"]]
        for x in paths: add("paths " + " ".join(x), x)
        # Context search controls. Exercise exact and shortened context, line
        # counts reconstructed from damaged headers, and zero-context hunks.
        for opts in (["-C0"], ["-C1"], ["-C2"], ["-C3"], ["-C10"],
                     ["-C", "0"], ["-C", "2"], ["-C0", "--unidiff-zero"],
                     ["-C2", "--unidiff-zero"], ["--unidiff-zero", "-C1"]):
            add("context control " + " ".join(opts), opts, normal)
        for opts in (["--recount"], ["--recount", "-C1"], ["-C2", "--recount"],
                     ["--inaccurate-eof"], ["--recount", "--inaccurate-eof"],
                     ["--unidiff-zero"], ["--unidiff-zero", "--recount"]):
            add("hunk control " + " ".join(opts), opts, normal)
        for opts in (["-C0", "--unidiff-zero"], ["-C1", "--unidiff-zero"],
                     ["-C0", "--unidiff-zero", "--recount"],
                     ["--unidiff-zero"], ["--recount", "--unidiff-zero"]):
            add("zero context " + " ".join(opts), opts, zero_context)
        # Report modes, --apply precedence and option combinations.
        reports = [["--stat"], ["--numstat"], ["--summary"], ["--stat", "--apply"],
                   ["--apply", "--stat"], ["--numstat", "--apply"], ["--summary", "--apply"],
                   ["--stat", "--summary"], ["--summary", "--stat"], ["--stat", "--numstat"],
                   ["--numstat", "--stat"], ["--stat", "--check"], ["--check", "--stat"],
                   ["--stat", "--cached"], ["--cached", "--stat"], ["--stat", "-p1"],
                   ["--numstat", "--include=a.txt"], ["--summary", "--exclude=a.txt"]]
        for x in reports: add("report " + " ".join(x), x)
        for opts in (["--summary"], ["--summary", "--apply"], ["--apply", "--summary"]):
            add("summary rename and copy " + " ".join(opts), opts, rename_copy)
        for label, opts, data in [("empty allow", ["--allow-empty"], b""),
                                  ("empty default", [], b""), ("empty quiet", ["--allow-empty", "-q"], b""),
                                  ("no-add", ["--no-add"], added), ("add", ["--add"], added),
                                  ("intent-to-add", ["-N"], added)]:
            add(label, opts, data)
        add("intent-to-add modified paths", ["-N"], normal)
        add("stdin input", [], normal, True)
        add("stdin quiet", ["-q"], normal, True)
        # Whitespace actions must affect newly added lines, and ignore modes
        # must match context whitespace already present in the worktree.
        for action in ("nowarn", "warn", "fix", "error", "error-all"):
            add("whitespace action " + action, ["--whitespace=" + action], whitespace_patch)
        add("ignore space change in context", ["--ignore-space-change"], context_patch,
            setup=lambda repo: (repo / "a.txt").write_bytes(b"alpha     word\nbeta\ngamma\n"))
        add("ignore all whitespace in context", ["--ignore-whitespace"], context_patch,
            setup=lambda repo: (repo / "a.txt").write_bytes(b"alpha\tword\nbeta\ngamma\n"))
        add("context ignore space does not ignore text", ["--ignore-space-change"], context_patch,
            setup=lambda repo: (repo / "a.txt").write_bytes(b"alpine word\nbeta\ngamma\n"))
        add("quiet failed preimage", ["--quiet"], normal,
            setup=lambda repo: (repo / "a.txt").write_bytes(b"wrong preimage\n"))
        for action in ("warn", "fix", "error"):
            configured = env.copy()
            configured.update(GIT_CONFIG_COUNT="1", GIT_CONFIG_KEY_0="apply.whitespace",
                              GIT_CONFIG_VALUE_0=action)
            cases.append(("configured whitespace " + action, [], whitespace_patch, False,
                          configured, None))
        # Git 2.47.3 whitespace rule matrix. Each rule gets isolated input,
        # every action, and both core.whitespace and path gitattribute sources.
        ws_rules = {
            "trailing-space": b"alpha\nbeta \ngamma\n",
            "blank-at-eol": b"alpha\nbeta \ngamma\n",
            "space-before-tab": b"alpha\n \tbeta\ngamma\n",
            "indent-with-non-tab": b"alpha\n        beta\ngamma\n",
            "tab-in-indent": b"alpha\n\tbeta\ngamma\n",
            "blank-at-eof": b"alpha\nbeta\ngamma\n\n",
            "cr-at-eol": b"alpha\nbeta\r\ngamma\n",
            "tabwidth=4": b"alpha\n    beta\ngamma\n",
            "tabwidth=8": b"alpha\n        beta\ngamma\n",
        }
        ws_context_patch = patch_for(
            parent, env, "ws-context",
            {"a.txt": b"alpha \nBETA\ngamma\n"},
            base_edits={"a.txt": b"alpha \nbeta\ngamma\n"})
        ws_context_setup = lambda repo: (repo / "a.txt").write_bytes(
            b"alpha \nbeta\ngamma\n")
        many_ws_lines = b"alpha\n" + b"".join(
            f"bad-{i} \n".encode() for i in range(1, 9)) + b"gamma\n"
        many_ws_patch = patch_for(parent, env, "ws-many-errors", {"a.txt": many_ws_lines})
        add("whitespace error stops early", ["--whitespace=error"], many_ws_patch)
        add("whitespace error-all reports all", ["--whitespace=error-all"], many_ws_patch)
        for action in ("fix", "warn", "error", "error-all"):
            add("whitespace context " + action, ["--whitespace=" + action],
                ws_context_patch, setup=ws_context_setup)
        for rule, changed in ws_rules.items():
            data = patch_for(parent, env, "ws-" + rule.replace("=", "-"),
                             {"a.txt": changed})
            for action in ("nowarn", "warn", "fix", "error", "error-all"):
                opts = ["--whitespace=" + action]
                configured = env.copy()
                configured.update(GIT_CONFIG_COUNT="1", GIT_CONFIG_KEY_0="core.whitespace",
                                  GIT_CONFIG_VALUE_0=rule)
                cases.append((f"core whitespace {rule} {action}", opts, data, False,
                              configured, None))
                def attr_setup(repo, r=rule):
                    (repo / ".gitattributes").write_text(f"a.txt whitespace={r}\n")
                    git(repo, env, "add", ".gitattributes")
                cases.append((f"attribute whitespace {rule} {action}", opts, data, False,
                              None, attr_setup))
        # The fix mode's interaction with context is distinct from added-line
        # diagnostics. Include CRLF, blank-at-EOF, and each configurable tab width.
        for rule in ("trailing-space", "blank-at-eof", "space-before-tab",
                     "indent-with-non-tab", "tab-in-indent", "cr-at-eol",
                     "tabwidth=2", "tabwidth=3", "tabwidth=4", "tabwidth=8"):
            configured = env.copy()
            configured.update(GIT_CONFIG_COUNT="1", GIT_CONFIG_KEY_0="core.whitespace",
                              GIT_CONFIG_VALUE_0=rule)
            for action in ("fix", "warn", "error", "error-all"):
                opts = ["--whitespace=" + action]
                cases.append((f"whitespace diagnostic {rule} {action}", opts,
                              whitespace_patch, False, configured, None))
        # Damaged hunk counts and EOF handling: the flags should retain Git's
        # byte-for-byte diagnostics and resulting tree for LF and CRLF patches.
        for opts in (["--recount"], ["--inaccurate-eof"], ["--recount", "--inaccurate-eof"],
                     ["--unidiff-zero"], ["--recount", "--unidiff-zero"]):
            for data in (normal, whitespace_patch):
                damaged = data.replace(b"@@ -1,3 +1,3 @@", b"@@ -1,99 +1,99 @@", 1)
                add("damaged hunk " + " ".join(opts), opts, damaged)
            crlf = patch_for(parent, env, "crlf-" + "-".join(o.strip("-") for o in opts),
                             {"a.txt": b"alpha\r\nBETA\r\ngamma\r\n"})
            add("CRLF EOF " + " ".join(opts), opts, crlf)
        # Overlap behavior and unsafe path acceptance are checked on both
        # ordinary and three-way modes, including reject/error outcomes.
        for opts in (["--allow-overlap"], ["--allow-overlap", "--reject"],
                     ["--allow-overlap", "--3way"]):
            add("security/overlap " + " ".join(opts), opts, normal)
        overlap_patch = (b"diff --git a/a.txt b/a.txt\n--- a/a.txt\n+++ b/a.txt\n"
                         b"@@ -1,3 +1,3 @@\n alpha\n-beta\n+BETA\n gamma\n"
                         b"@@ -2,2 +2,2 @@\n beta\n-gamma\n+GAMMA\n")
        add("overlapping hunks allowed", ["--allow-overlap"], overlap_patch)
        unsafe_patch = (b"diff --git a/../apply-escape.txt b/../apply-escape.txt\n"
                        b"--- a/../apply-escape.txt\n+++ b/../apply-escape.txt\n"
                        b"@@ -1 +1 @@\n-before\n+after\n")
        add("unsafe traversal blocked", [], unsafe_patch)
        add("unsafe traversal enabled", ["--unsafe-paths"], unsafe_patch)
        add("unsafe traversal enabled with strip", ["--unsafe-paths", "-p1"], unsafe_patch)
        # Three-way merge drivers: union, binary and text attributes, plus
        # conflict marker sizing. Git config/attributes must reach the merge.
        for attr in ("merge=union", "-merge", "merge=binary", "merge", "merge=text",
                     "conflict-marker-size=9", "merge=union conflict-marker-size=12tail",
                     "conflict-marker-size=0", "conflict-marker-size=invalid"):
            def merge_setup(repo, value=attr):
                (repo / ".gitattributes").write_text(f"a.txt {value}\n")
                git(repo, env, "add", ".gitattributes")
                stage_partial_state(repo, "a.txt", b"alpha\nOURS\ngamma\n")
            for opts in (["--3way"], ["--3way", "--union"], ["--3way", "--ours"],
                         ["--3way", "--theirs"]):
                add(f"merge attribute {attr} " + " ".join(opts), opts, conflict_patch,
                    setup=merge_setup)
        add("fake ancestor changed files", ["--build-fake-ancestor=@@INDEX@@"], normal)
        add("fake ancestor mode-only fallback", ["--build-fake-ancestor=@@INDEX@@"], mode_change)
        add("fake ancestor added file omission", ["--build-fake-ancestor=@@INDEX@@"], added)
        add("fake ancestor reverse side", ["-R", "--build-fake-ancestor=@@INDEX@@"], normal)
        missing_oid = normal
        first_index = normal.find(b"index ")
        old_start = first_index + 6
        old_end = missing_oid.find(b"..", old_start)
        missing_oid = (missing_oid[:old_start] + b"0000000000000000000000000000000000000000" +
                       missing_oid[old_end:])
        add("fake ancestor missing blob", ["--build-fake-ancestor=@@INDEX@@"], missing_oid)
        # --reject applies matching hunks and writes Git's exact rejected patch
        # for failures. Exercise multiple files, multiple hunks, and all-fail.
        divergent = lambda repo: (repo / "a.txt").write_bytes(b"wrong\nbeta\ngamma\n")
        divergent_two = lambda repo: (repo / "a.txt").write_bytes(
            many_base.replace(b"line-01\n", b"wrong-one\n"))
        reject_specs = [
            ("reject matching hunk", partial, divergent, ["--reject"]),
            ("reject matching hunk quiet", partial, divergent, ["--reject", "--quiet"]),
            ("reject matching hunk verbose", partial, divergent, ["--reject", "--verbose"]),
            ("reject multi-file partial", normal, divergent),
            ("reject two hunks one failure", two_hunks, divergent_two, ["--reject"]),
            ("reject all fail", normal, lambda r: ((r / "a.txt").write_bytes(b"wrong\n"),
                                                     (r / "d/b.txt").write_bytes(b"wrong\n")), ["--reject"]),
            ("reject new and deleted", new_deleted, divergent, ["--reject"]),
            ("reject binary", normal, lambda r: (r / "binary.bin").write_bytes(b"bad\x00\n"), ["--reject"]),
            ("reject missing preimage", missing_preimage,
             lambda r: (r / "a.txt").unlink(), ["--reject"]),
            ("reject mode and text", mode_and_text,
             lambda r: (r / "keep.txt").write_bytes(b"wrong\n"), ["--reject"]),
        ]
        for row in reject_specs:
            label, data, setup, *options = row
            add(label, options[0] if options else ["--reject"], data, setup=setup)
        def reject_missing_then_good(repo):
            (repo / "a.txt").unlink()
        add("reject missing first then valid second", ["--reject"], normal,
            setup=reject_missing_then_good)
        def reject_existing_symlink(repo):
            target = repo / "reject-sentinel"
            target.write_bytes(b"keep target\n")
            (repo / "a.txt.rej").symlink_to(target.name)
            divergent(repo)
        add("reject replaces existing symlink without touching target", ["--reject"], partial,
            setup=reject_existing_symlink)
        def reject_existing_regular(repo):
            (repo / "a.txt.rej").write_bytes(b"stale reject\n")
            divergent(repo)
        add("reject replaces existing regular file", ["--reject"], partial,
            setup=reject_existing_regular)
        def reject_obstructed_by_directory(repo):
            (repo / "a.txt.rej").mkdir()
            (repo / "a.txt.rej" / "sentinel").write_bytes(b"keep\n")
            divergent(repo)
        add("reject output obstructed by directory", ["--reject"], partial,
            setup=reject_obstructed_by_directory)
        # --check and --cached must preserve the worktree or index as Git does,
        # including combinations that fail after checking one of several paths.
        for options in (["--check"], ["--check", "--reject"], ["--cached"],
                        ["--cached", "--check"], ["--cached", "--3way"]):
            add("index/check " + " ".join(options), options, normal,
                setup=divergent if "--3way" not in options else None)
        for options in (["--reject", "--check"], ["--reject", "--cached"],
                        ["--reject", "--stat"], ["--stat", "--reject"],
                        ["--reject", "--summary"]):
            add("reject combination " + " ".join(options), options, partial,
                setup=divergent)
        def staged_context_base(repo, worktree=None):
            base_content = b"alpha\nbeta\ngamma\n"
            stage_partial_state(repo, "a.txt", worktree or base_content)
        # Three-way mode uses the patch's embedded base blob; test clean,
        # conflicting, deleted/new paths, and explicit favor policies.
        for opts in (["--3way"], ["-3"], ["--3way", "--verbose"],
                     ["--3way", "--reject"], ["--3way", "--check"],
                     ["--3way", "--cached"], ["--3way", "--stat"]):
            add("threeway clean " + " ".join(opts), opts, conflict_patch,
                setup=None)
        for favor in ("--ours", "--theirs", "--union"):
            opts = ["--3way", favor]
            add("threeway favor " + " ".join(opts), opts, conflict_patch,
                setup=lambda r: staged_context_base(r, b"alpha\nOURS\ngamma\n"))
        for opts in (["--3way"], ["--3way", "--reject"], ["--3way", "--cached"],
                     ["-3", "--ours"], ["--3way", "--theirs"], ["--3way", "--union"]):
            add("threeway conflict " + " ".join(opts), opts, conflict_patch,
                setup=lambda r: staged_context_base(r, b"alpha\nOURS\ngamma\n"))
        for opts in (["--3way", "--check"], ["--3way", "--quiet"],
                     ["--3way", "--verbose"]):
            add("threeway staged conflict " + " ".join(opts), opts, conflict_patch,
                setup=lambda r: staged_context_base(r, b"alpha\nOURS\ngamma\n"))
        for opts in (["--3way", "--index"], ["--3way", "--index", "--ours"],
                     ["--3way", "--index", "--theirs"], ["--3way", "--index", "--union"]):
            add("threeway staged index " + " ".join(opts), opts, conflict_patch,
                setup=lambda r: staged_context_base(r, b"alpha\nOURS\ngamma\n"))
        for opts in (["--3way"], ["--3way", "--reject"], ["--3way", "--cached"],
                     ["--3way", "--ours"], ["--3way", "--theirs"], ["--3way", "--union"]):
            add("threeway add/delete " + " ".join(opts), opts, new_deleted)
        # --index updates both index and worktree, including reject partials.
        def stage_partial_state(repo, staged_path="a.txt", content=b"wrong\nbeta\ngamma\n"):
            target = repo / staged_path
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(content)
            git(repo, env, "add", "--", staged_path)
        add("reject index clean", ["--reject", "--index"], partial)
        add("reject index staged partial", ["--reject", "--index"], partial,
            setup=lambda r: stage_partial_state(r))
        add("reject index staged partial reverse path", ["--index", "--reject"], partial,
            setup=lambda r: stage_partial_state(r))
        # Binary three-way paths, with both clean and conflicting preimages.
        add("threeway binary clean", ["--3way"], binary_threeway)
        add("threeway binary staged divergence", ["--3way", "--cached"], binary_threeway,
            setup=lambda r: stage_partial_state(r, "binary.bin", b"staged\0binary\n"))
        for favor in ("--ours", "--theirs", "--union"):
            add("threeway binary conflict " + favor, ["--3way", favor], binary_threeway,
                setup=lambda r: stage_partial_state(r, "binary.bin", b"ours\0binary\n"))
        # Add/add paths distinguish staged entries from untracked collisions.
        add_add_patch = added
        add("threeway add/add staged", ["--3way"], add_add_patch,
            setup=lambda r: stage_partial_state(r, "new/deep.txt", b"staged content\n"))
        add("threeway add/add staged cached", ["--3way", "--cached"], add_add_patch,
            setup=lambda r: stage_partial_state(r, "new/deep.txt", b"staged content\n"))
        for favor in ("--ours", "--theirs", "--union"):
            add("threeway add/add favor " + favor, ["--3way", favor], add_add_patch,
                setup=lambda r: stage_partial_state(r, "new/deep.txt", b"staged content\n"))
        add("threeway add/add untracked", ["--3way"], add_add_patch,
            setup=lambda r: (r / "new").mkdir(parents=True, exist_ok=True) or
            (r / "new/deep.txt").write_bytes(b"untracked content\n"))
        # If the patch's recorded base object is absent, Git falls back to
        # ordinary application when possible and reports the failed preimage otherwise.
        add("threeway missing blob fallback applies", ["--3way"], missing_oid)
        add("threeway missing blob fallback fails", ["--3way"], missing_oid,
            setup=lambda r: stage_partial_state(r, "a.txt", b"wrong preimage\n"))
        # Three-way application consults index stages; a dirty worktree with a
        # clean index and a staged divergence are separate observable cases.
        def dirty_worktree(repo):
            (repo / "a.txt").write_bytes(b"alpha\nWORKTREE\ngamma\n")
        def dirty_index_and_worktree(repo):
            stage_partial_state(repo, "a.txt", b"alpha\nINDEX\ngamma\n")
            (repo / "a.txt").write_bytes(b"alpha\nWORKTREE\ngamma\n")
        add("threeway pre-index dirty worktree", ["--3way"], conflict_patch,
            setup=dirty_worktree)
        add("threeway staged and worktree divergence", ["--3way"], conflict_patch,
            setup=dirty_index_and_worktree)
        def staged_nonoverlap_text_merge(repo):
            base_blob = b"alpha word\nbeta\ngamma\n"
            rc, _, err = run(["git", "hash-object", "-w", "--stdin"], repo, env, base_blob)
            if rc:
                raise RuntimeError(f"fixture git hash-object: {rc} {err!r}")
            stage_partial_state(repo, "a.txt", base_blob + b"local append\n")
        add("threeway staged nonoverlap text merge", ["--3way"], context_patch,
            setup=staged_nonoverlap_text_merge)
        def staged_mode_conflict(repo):
            stage_partial_state(repo, "keep.txt", b"staged content\n")
            target = repo / "keep.txt"
            target.chmod(target.stat().st_mode | 0o111)
            git(repo, env, "add", "--", "keep.txt")
        add("threeway mode and content conflict", ["--3way"], mode_and_text,
            setup=staged_mode_conflict)
        # Favor flags without -3 and mutually combined favors must match Git's
        # option validation and precedence exactly.
        for favor in ("--ours", "--theirs", "--union"):
            add("plain favor " + favor, [favor], conflict_patch,
                setup=dirty_worktree)
        for opts in (("--3way", "--ours", "--theirs"),
                     ("--3way", "--ours", "--union"),
                     ("--3way", "--theirs", "--union"),
                     ("--3way", "--ours", "--theirs", "--union"),
                     ("--ours", "--theirs"), ("--ours", "--union"),
                     ("--theirs", "--union")):
            add("combined favors " + " ".join(opts), list(opts), conflict_patch,
                setup=dirty_worktree)
        # Git config probes and command line overrides for reject/3way/favor.
        for key, value in (("apply.reject", "true"), ("apply.reject", "false"),
                           ("apply.threeway", "true"), ("apply.threeway", "false"),
                           ("apply.whitespace", "nowarn"), ("apply.ignoreWhitespace", "change")):
            configured = env.copy()
            configured.update(GIT_CONFIG_COUNT="1", GIT_CONFIG_KEY_0=key,
                              GIT_CONFIG_VALUE_0=value)
            cases.append(("config " + key + "=" + value, [], partial, False, configured,
                          divergent))
        for key, value, opts in (("apply.reject", "false", ["--reject"]),
                                 ("apply.reject", "true", ["--no-reject"]),
                                 ("apply.threeway", "false", ["--3way"]),
                                 ("apply.threeway", "true", ["--no-3way"])):
            configured = env.copy()
            configured.update(GIT_CONFIG_COUNT="1", GIT_CONFIG_KEY_0=key,
                              GIT_CONFIG_VALUE_0=value)
            cases.append(("config override " + key + " " + " ".join(opts), opts,
                          conflict_patch, False, configured,
                          lambda r: staged_context_base(r, b"alpha\nOURS\ngamma\n")))
        for label, opts in [("mode change", []), ("mode summary", ["--summary"]),
                            ("mode stat", ["--stat"]), ("mode check", ["--check"]),
                            ("mode cached", ["--cached"])]:
            add(label, opts, mode_change)
        # Binary is accepted as a no-op and is still checked below.
        for x in [["--binary"], ["--binary", "--stat"], ["--stat", "--binary"]]:
            add("binary " + " ".join(x), x)
        # Verbosity and no-X forms, each checked for output and exact state.
        switches = [["-v"], ["--verbose"], ["-q"], ["--quiet"], ["--verbose", "--quiet"],
                    ["--quiet", "--verbose"], ["--no-verbose"], ["--no-quiet"], ["--no-stat"],
                    ["--no-check"], ["--no-index"], ["--no-cached"], ["--no-binary"]]
        for x in switches: add("switch " + " ".join(x), x)
        # Cross-option order cases increase meaningful combination coverage.
        combos = [["--include=a.txt", "--stat"], ["--stat", "--include=a.txt"],
                  ["--directory=x", "--stat"], ["--stat", "--directory=x"],
                  ["-p1", "--summary"], ["--summary", "-p1"], ["--binary", "--quiet"],
                  ["--quiet", "--binary"],
                  ["--include=a.txt", "--exclude=d/*", "--stat"],
                  ["--exclude=d/*", "--include=a.txt", "--stat"], ["--cached", "--stat"],
                  ["--stat", "--cached"], ["--check", "--verbose"], ["--verbose", "--check"],
                  ["--check", "--quiet"], ["--quiet", "--check"],
                  ["--binary", "--include=a.txt"], ["--include=a.txt", "--binary"],
                  ["--summary", "--numstat"], ["--numstat", "--summary"],
                  ["--allow-empty", "--stat"], ["--stat", "--allow-empty"],
                  ["--no-add", "--stat"], ["--stat", "--no-add"], ["--add", "--stat"],
                  ["--stat", "--add"], ["--include=d/*", "--quiet"],
                  ["--quiet", "--include=d/*"], ["--exclude=a.txt", "--verbose"],
                  ["--verbose", "--exclude=a.txt"], ["--directory=z", "--quiet"],
                  ["--quiet", "--directory=z"], ["-p0", "--stat"], ["--stat", "-p0"],
                  ["-p2", "--numstat"], ["--numstat", "-p2"], ["--no-stat", "--binary"],
                  ["--binary", "--no-stat"], ["--allow-empty", "--quiet"],
                  ["--quiet", "--allow-empty"], ["--include=*.txt", "--summary"],
                  ["--summary", "--include=*.txt"], ["--exclude=binary.bin", "--stat"],
                  ["--stat", "--exclude=binary.bin"], ["--check", "--include=a.txt"],
                  ["--include=a.txt", "--check"], ["--check", "--exclude=d/*"],
                  ["--exclude=d/*", "--check"], ["--cached", "--include=a.txt"],
                  ["--include=a.txt", "--cached"], ["--cached", "--exclude=d/*"],
                  ["--exclude=d/*", "--cached"], ["--allow-empty", "--include=missing"],
                  ["--include=missing", "--allow-empty"], ["--add", "--include=new/*"],
                  ["--include=new/*", "--add"], ["-N", "--stat"], ["--stat", "-N"],
                  ["--no-add", "--quiet"], ["--quiet", "--no-add"], ["--no-add", "--check"],
                  ["--check", "--no-add"], ["--add", "--quiet"], ["--quiet", "--add"],
                  ["--include=a.txt", "--numstat"], ["--numstat", "--include=a.txt"]]
        for i, x in enumerate(combos):
            add(f"combination {i:02d} " + " ".join(x), x,
                b"" if "--allow-empty" in x else
                (added if any(v in x for v in ("--add", "--no-add", "-N")) else normal))
        for label, opts, data, stdin, *extra in cases:
            case_env = extra[0] if extra else None
            setup = extra[1] if len(extra) > 1 else None
            compare(parent, env, label, opts, data, stdin, case_env, setup)
    total = passed + failed
    floor = 0 if MATCH else 236
    print(f"apply-options: {passed}/{total} exact comparisons; {failed} failures (minimum {floor})")
    if total < floor:
        print("FAIL: comparison count below requested 236")
        return 1
    return int(failed != 0)


if __name__ == "__main__":
    raise SystemExit(main())
