#!/usr/bin/env python3
"""Compare hand cases from the rebase, am, sequencer, commit and add synopses."""

import argparse
from collections import Counter
from dataclasses import dataclass
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import tempfile
import time

from rebase_test_normalize import rebase_normalizer


@dataclass
class Case:
    command: str
    name: str
    start: str
    steps: tuple
    stdin: bytes = b""
    sequence_editor: str = ""


def option_rows(command, start, lines, argument=""):
    """Each line is one command-line form from the synopsis or option list."""
    for line in lines.strip().splitlines():
        options = line.strip()
        suffix = f" {argument}" if argument else ""
        yield Case(command, options, start, (f"{command} {options}{suffix}",))


def hand_cases():
    yield from option_rows("rebase", "topic", """
--apply clean
--merge clean
-i clean
--interactive clean
--quiet clean
--verbose clean
--stat clean
--no-stat clean
--onto clean base
--onto clean...topic base
--keep-base clean
--root
--fork-point clean
--no-fork-point clean
--reapply-cherry-picks clean
--no-reapply-cherry-picks clean
--empty=drop clean
--empty=keep clean
--empty=stop clean
--no-keep-empty clean
--keep-empty clean
--ignore-date clean
--reset-author-date clean
--committer-date-is-author-date clean
--whitespace=fix clean
--whitespace=nowarn clean
--whitespace=error clean
--whitespace=huh clean
--ignore-whitespace clean
-C1 clean
-C 2 clean
--signoff clean
--exec true --exec 'echo second' clean
--no-exec clean
--exec false --reschedule-failed-exec clean
--exec false --no-reschedule-failed-exec clean
--update-refs clean
--no-update-refs clean
--autosquash clean
--no-autosquash clean
--autostash clean
--no-autostash clean
--no-verify clean
--verify clean
--force-rebase clean
--no-ff clean
--ff clean
--rerere-autoupdate clean
--no-rerere-autoupdate clean
--no-gpg-sign clean
--rebase-merges clean
--rebase-merges=rebase-cousins clean
--no-rebase-merges clean
-s recursive clean
--strategy=resolve clean
--strategy=resolve -Xindex-output=resolve.index clean
--strategy=resolve -Xindex-output=absent/resolve.index clean
--strategy=resolve -Xreset clean
--strategy=resolve -Xdebug-unpack clean
--strategy=subtree clean
-X ours main
-Xtheirs main
-Xsubtree=absent clean
-Xignore-space-at-eol main
--strategy-option patience main
-- clean topic
clean topic extra
--apply --merge clean
--apply --empty=keep clean
--ont
--sta clean
--option-not-known
-h
""")
    yield Case("rebase", "backend precedence before dirty worktree checks", "dirty",
               ("rebase --apply --keep-base --keep-empty clean",))
    yield Case("rebase", "backend precedence before missing upstream checks", "topic",
               ("config rebase.rebaseMerges true", "rebase --whitespace=fix"))
    yield Case("rebase", "backend precedence for conflicting empty controls", "topic",
               ("rebase --apply --no-keep-empty --keep-empty clean",
                "rebase --apply --keep-empty --no-keep-empty --empty=drop clean"))
    yield Case("rebase", "revision validation before whitespace", "topic",
               ("rebase --whitespace=bogus --root --keep-base",
                "rebase --whitespace=bogus --root --fork-point",
                "rebase --whitespace=bogus --onto=clean --keep-base"))
    yield Case("rebase", "whitespace validation before backend conflict", "topic",
               ("rebase --whitespace=bogus --merge clean",
                "rebase --apply --merge --whitespace=bogus clean"))
    for backend in ("apply", "merge"):
        yield Case("rebase", f"exec rescheduling with {backend} backend", "topic",
                   (f"-c rebase.backend={backend} rebase --reschedule-failed-exec clean",))
    yield Case("rebase", "exec rescheduling with an invalid upstream", "topic",
               ("rebase --reschedule-failed-exec absent-upstream",))
    for flag in ("", "-q"):
        yield Case("rebase", f"apply rewind refused {flag or 'normal'}", "apply-untracked",
                   (f"rebase --apply -n -f {flag} clean topic", "status --short"))
    for backend in ("apply", "merge"):
        for option in ("-f", "--whitespace=fix", "--whitespace=strip", "--whitespace=warn",
                       "-C1", "--ignore-date", "--committer-date-is-author-date", "--signoff",
                       "--exec=true", "--keep-base", "-f --keep-base", "-f --whitespace=warn",
                       "-f -C1", "--committer-date-is-author-date --whitespace=fix",
                       "--ignore-date --whitespace=strip"):
            yield Case("rebase", f"forced diagnostics {backend} {option}", "main",
                       (f"-c rebase.backend={backend} rebase {option} main",))
    for count in (3, 4, 5):
        yield Case("rebase", f"resolve diagnostics with {count} picks", f"resolve-list-{count}",
                   ("rebase -s resolve --rerere-autoupdate resolve-upstream",))
    yield Case("rebase", "edited todo abbreviations after conflict", "topic",
               ("rebase -i main", "+resolve", "rebase --edit-todo", "rebase --continue"))
    for line, omitted in ((1, "target"), (2, "fixup")):
        yield Case("rebase", f"missing todo entry {omitted}", "missing-todo",
                   ("-c rebase.missingCommitsCheck=error rebase -i --no-autosquash base",),
                   sequence_editor=f"sed -i {line}d")
    yield Case("rebase", "resolve temporary conflict labels", "resolve-list-3-conflict",
               ("rebase -s resolve resolve-upstream", "status --short", "rebase --abort"))
    for encoding in ("utf8", "raw", "latin1"):
        for graph in ("linear", "merges"):
            options = "--rebase-merges " if graph == "merges" else ""
            yield Case("rebase", f"todo bytes {encoding} {graph}", f"todo-{encoding}",
                       (f"rebase -i {options}--update-refs --autosquash --exec false main",
                        "rebase --edit-todo")
                       + ("rebase --continue",) * (3 if graph == "merges" else 2))
    for control in ("continue", "skip", "abort", "quit", "edit-todo", "show-current-patch"):
        yield Case("rebase", f"inactive --{control}", "topic", (f"rebase --{control}",))
    for backend in ("--apply", "--merge"):
        for ending in ("--abort", "--skip", "--quit"):
            yield Case("rebase", f"{backend} {ending}", "topic",
                       (f"rebase {backend} main", "rebase --show-current-patch", f"rebase {ending}"))
        yield Case("rebase", f"{backend} resolve", "topic",
                   (f"rebase {backend} main", "status --long", "+resolve", "rebase --continue"))

    yield Case("rebase", "quiet apply stop and continue", "topic",
               ("rebase --apply -q main", "status --long", "+resolve", "rebase --continue"))
    yield Case("rebase", "apply after root replay", "topic",
               ("rebase -v --ignore-whitespace --root -X ours", "rebase --apply main",
                "rebase --abort"))

    yield from option_rows("am", "base", """
-3
--no-3way
--quiet
--no-quiet
--signoff
--no-signoff
--utf8
--no-utf8
--keep
--keep-non-patch
--message-id
--no-message-id
--keep-cr
--no-keep-cr
--scissors
--no-scissors
--quoted-cr=nowarn
--quoted-cr=strip
--quoted-cr=warn
--whitespace=fix
--whitespace=warn
--whitespace=error
--ignore-whitespace
--ignore-space-change
--directory=missing
--exclude=one
--include=one
--exclude=two --include=one
--patch-format=mbox
--patch-format=mboxrd
--patch-format=stgit
--reject
--resolvemsg='custom resolution'
--no-verify
--verify
--committer-date-is-author-date
--ignore-date
--rerere-autoupdate
--no-rerere-autoupdate
--no-gpg-sign
--empty=stop
--empty=drop
--empty=keep
-C1
-C 2
-p1
-p 0
--
--patch-f=mbox
--no-keep
--no-reject
""", "../patch")
    yield from option_rows("am", "base", """
../patch ../patch2
../missing
../empty
../patch ../missing
--option-not-known
--patch-format
--directory
--show-current-patch
--show-current-patch=diff
--show-current-patch=raw
--retry
--allow-empty
--resolved
--continue
--skip
--abort
--quit
-h
""")
    yield Case("am", "empty stdin", "base", ("am",))
    yield Case("am", "interactive accept", "base", ("am -i ../patch",), b"y\n")
    yield Case("am", "interactive reject", "base", ("am --interactive ../patch",), b"n\n")
    yield Case("am", "empty mail", "base", ("am --empty=stop ../mail-empty", "am --allow-empty"))
    for ending in ("--continue", "--skip", "--abort", "--quit"):
        steps = ("am -3 ../patch", "am --show-current-patch=diff")
        if ending == "--continue":
            steps += ("+resolve",)
        yield Case("am", f"stopped {ending}", "main", steps + (f"am {ending}",))

    for command in ("cherry-pick", "revert"):
        start = "base" if command == "cherry-pick" else "topic"
        yield from option_rows(command, start, """
topic
topic~1
base..topic
topic~1 topic
topic --
--
-- topic
''
HEAD
HEAD~99
./one
topic:one
topic^{}
HEAD...topic
-no-such-switch
--option-not-known
--st=recursive topic
--s topic
--strategy
--mainline
--cleanup
--no-commit topic
--commit topic
--edit topic
--no-edit topic
--cleanup=strip topic
--cleanup=whitespace topic
--cleanup=verbatim topic
--cleanup=scissors topic
--cleanup=unknown topic
--signoff topic
--no-signoff topic
--mainline=1 combined
--mainline=2 combined
--mainline=1 combined topic
--mainline 0 topic
--mainline=4 combined
--rerere-autoupdate topic
--no-rerere-autoupdate topic
--strategy=recursive topic
--strategy=resolve topic
--strategy=ours topic
--strategy=octopus topic
--strategy=absent-test-strategy topic
--strategy-option=ours topic
-X ignore-space-change topic
--no-gpg-sign topic
--no-edit --signoff topic
--no-commit topic~1 topic
--continue
--skip
--abort
--quit
--continue topic
--abort --quit
--skip --no-commit
-h
""")
        if command == "cherry-pick":
            yield from option_rows(command, "base", """
-x topic
-r topic
--ff topic
--no-ff topic
--allow-empty empty-commit
--allow-empty-message topic
--keep-redundant-commits topic
--empty=drop topic
--empty=keep topic
--empty=stop topic
""")
        else:
            yield from option_rows(command, "topic", """
--reference topic
--no-reference topic
--reference --no-commit topic
--reference --signoff topic
""")
        yield Case(command, "missing revisions", start, (command,))

    yield from option_rows("commit", "staged", """
--short
--short --branch
--porcelain
--porcelain --branch
--long
--dry-run
--short -- one
--porcelain -- one 'file space'
--long -- one
--dry-run -- one 'file space'
--dry-run -- 'é.txt'
--short -- untracked
--short -- missing
--porcelain -- ''
--porcelain -z -- one
--porcelain --null -- one
--short --no-ahead-behind
--branch --ahead-behind --short
--untracked-files=no --short
--untracked-files=normal --short
--untracked-files=all --porcelain
--untracked-files=bad --short
--all -m all
--include -m include -- one
--only -m only -- one
--quiet -m quiet
--verbose -m verbose
--message=plain
--message=
--file=../message
--file=../missing/message
--author='Other <other@example.org>' -m author
--date='2001-09-09T01:46:40Z' -m date
--reedit-message=HEAD
--reuse-message=HEAD
--fixup=HEAD
--squash=HEAD -m squash
--reset-author -C HEAD
--trailer='Reviewed-by: A' -m trailer
--signoff -m signed
--template=../message
--edit -m edited
--cleanup=strip -m tidy
--cleanup=verbatim -m tidy
--cleanup=scissors -m tidy
--status -m status
--no-status -m status
--no-gpg-sign -m unsigned
--no-verify -m bypass
--verify -m checks
--amend --no-edit
--amend --no-post-rewrite --no-edit
--amend --post-rewrite --no-edit
--allow-empty -m empty
--allow-empty-message -m ''
--pathspec-from-file=../paths --dry-run
--pathspec-from-file=../paths-nul --pathspec-file-nul --dry-run
--pathspec-from-file=../empty --dry-run
--pathspec-from-file=../missing/paths --dry-run
--pathspec-from-file=../paths -- one
--por
--no
--option-not-known
--
-h
""")
    yield Case("commit", "interactive", "staged", ("commit --interactive -m interactive",), b"q\n")
    yield Case("commit", "patch", "staged", ("commit --patch -m patches",), b"q\n")

    yield from option_rows("add", "dirty", """
one
one 'file space'
'é.txt'
missing
one missing
one ignored
ignored
--
-- one
-- ''
.
-A
--all -- one
--no-all -- one
-u
--update -- one
--ignore-removal -- one
--no-ignore-removal -- one
--ignore-errors -- one missing
--ignore-errors -- one ignored
--ignore-missing --dry-run -- missing
--ignore-missing -- missing
--refresh
--refresh -- one
--renormalize -- one
--renormalize .
--sparse -- one
--no-sparse -- one
--force -- ignored
--no-force -- ignored
--intent-to-add -- untracked
--no-intent-to-add -- untracked
--chmod=+x -- one
--chmod=-x -- one
--chmod=x -- one
--chmod=+x -- missing
--dry-run .
--dry-run -- one
--verbose -- one
--dry-run --verbose -- one 'file space'
--pathspec-from-file=../paths
--pathspec-from-file=../paths-nul --pathspec-file-nul
--pathspec-from-file=../empty
--pathspec-from-file=../missing/paths
--pathspec-from-file=../paths -- one
--pathspec-file-nul one
--pathspec-from-file
--pathspec
--pat
--ig
--option-not-known
--f -- ignored
-F one
:(literal)one
':(exclude)one'
':(glob)*.txt'
:/
--sparse --dry-run -- .
--no-warn-embedded-repo -- one
--edit -- one
-h
""")
    yield Case("add", "missing pathspec", "dirty", ("add",))
    yield Case("add", "interactive", "dirty", ("add --interactive",), b"q\n")
    yield Case("add", "patch", "dirty", ("add --patch -- one",), b"q\n")
    yield Case("add", "stdin pathspec", "dirty", ("add --pathspec-from-file=-",), b"one\n")


def run(exe, args, repo, env, stdin=b""):
    result = subprocess.run([exe, *args], cwd=repo, env=env, input=stdin,
                            capture_output=True, timeout=25)
    return result.returncode, result.stdout, result.stderr


def git_ok(git, repo, env, *args):
    status, output, error = run(git, args, repo, env)
    if status:
        raise RuntimeError((args, status, output, error))
    return output


def fixture(git, root, env, object_format="sha1"):
    repo = root / "source"
    repo.mkdir()

    def git_set(*args):
        return git_ok(git, repo, env, *args)

    def write(name, data):
        (repo / name).write_text(data, encoding="utf-8")

    git_set("init", "-q", "-b", "main", "--object-format=" + object_format)
    for name, content in (("one", "original\n"), ("two", "neighbor\n"),
                          ("file space", "space\n"), ("é.txt", "accent\n"),
                          (".gitignore", "ignored\n")):
        write(name, content)
    git_set("add", "--all")
    git_set("commit", "-qm", "base")
    git_set("branch", "base")
    git_set("branch", "clean")
    git_set("switch", "-qc", "topic")
    write("one", "topic\n")
    git_set("commit", "-qam", "topic edits one")
    write("topic-file", "topic file\n")
    git_set("add", "topic-file")
    git_set("commit", "-qm", "add a file on topic")
    git_set("commit", "--allow-empty", "-qm", "empty")
    git_set("tag", "empty-commit")
    git_set("switch", "-q", "clean")
    write("clean-file", "clean upstream\n")
    git_set("add", "clean-file")
    git_set("commit", "-qm", "clean upstream")
    git_set("switch", "-q", "main")
    write("one", "upstream\n")
    git_set("commit", "-qam", "upstream edits one")
    git_set("switch", "-qc", "combined")
    git_set("merge", "-q", "--no-ff", "clean", "-m", "combined")
    git_set("switch", "-q", "main")
    (root / "patch").write_bytes(git_set("format-patch", "--stdout", "base..topic~1"))
    (root / "patch2").write_bytes(git_set("format-patch", "--stdout", "base..clean"))
    (root / "mail-empty").write_bytes(git_set("format-patch", "--always", "--stdout", "-1", "empty-commit"))
    (root / "empty").write_bytes(b"")
    (root / "message").write_text("a prepared message\n", encoding="utf-8")
    (root / "paths").write_text("one\nfile space\n", encoding="utf-8")
    (root / "paths-nul").write_bytes(b"one\0file space\0")
    return repo


def setup_todo(git, repo, env, encoding):
    def git_set(*args):
        return git_ok(git, repo, env, *args)

    def record(message):
        oid = git_set("rev-parse", "HEAD").strip().decode()
        header = git_set("cat-file", "commit", oid).split(b"\n\n", 1)[0]
        if encoding == "latin1":
            header += b"\nencoding ISO-8859-1"
        status, new, error = run(git, ["hash-object", "-t", "commit", "-w", "--stdin"],
                                 repo, env, header + b"\n\n" + message + b"\n")
        if status:
            raise RuntimeError(error)
        git_set("reset", "-q", "--hard", new.strip().decode())

    suffix = {"utf8": "é 雪 🎵".encode(), "latin1": b"caf\xe9", "raw": b"raw\xff \xc3\xa9"}[encoding]
    git_set("switch", "-qc", "todo-side", "base")
    (repo / "todo-side").write_text("side\n", encoding="utf-8")
    git_set("add", "todo-side")
    git_set("commit", "-qm", "side")
    record(b"side " + suffix)
    git_set("switch", "-qc", "todo-topic", "base")
    (repo / "todo-topic").write_text("topic\n", encoding="utf-8")
    git_set("add", "todo-topic")
    git_set("commit", "-qm", "topic")
    record(b"topic " + suffix)
    git_set("branch", "todo-update")
    (repo / "todo-topic").write_text("topic edit\n", encoding="utf-8")
    git_set("commit", "-qam", "topic edit")
    record(b"amend! topic " + suffix + b"\n\ntopic " + suffix)
    git_set("merge", "-q", "--no-ff", "-m", "merge", "todo-side")
    record(b"Merge " + suffix)
    if encoding == "latin1":
        git_set("config", "i18n.commitEncoding", "ISO-8859-1")


def setup_resolve_list(git, repo, env, count, conflict=False):
    def git_set(*args):
        return git_ok(git, repo, env, *args)

    paths = [repo / "resolve-a", repo / "resolve-b"]
    original = [f"{n}\n" for n in range(20)]
    git_set("switch", "-qc", "resolve-upstream", "base")
    for path in paths:
        path.write_text("".join(original))
    git_set("add", *[path.name for path in paths])
    git_set("commit", "-qm", "resolve base")
    git_set("branch", "resolve-topic")
    upstream = original.copy()
    upstream[1 if conflict else -1] = "upstream\n"
    for path in paths:
        path.write_text("".join(upstream))
    git_set("commit", "-qam", "resolve upstream")
    git_set("switch", "-q", "resolve-topic")
    for n in range(count):
        if n % 2:
            original[n] = f"topic {n}\n"
            for path in paths:
                path.write_text("".join(original))
        else:
            path = repo / f"new-{n}"
            path.write_text(f"topic {n}\n")
            git_set("add", path.name)
        git_set("commit", "-qam", f"pick {n}")


def setup(case, git, repo, env):
    if case.start == "missing-todo":
        git_ok(git, repo, env, "switch", "-qc", "missing-todo", "base")
        for subject in ("target", "fixup! target"):
            git_ok(git, repo, env, "commit", "--allow-empty", "-qm", subject)
        return
    if case.start.startswith("resolve-list-"):
        count = int(case.start.split("-")[2])
        setup_resolve_list(git, repo, env, count, case.start.endswith("-conflict"))
        return
    if case.start == "apply-untracked":
        git_ok(git, repo, env, "switch", "-q", "topic")
        (repo / "clean-file").write_text("untracked obstruction\n")
        return
    if case.start.startswith("todo-"):
        setup_todo(git, repo, env, case.start[5:])
        return
    branch = "main" if case.start in ("dirty", "staged") else case.start
    git_ok(git, repo, env, "switch", "-q", branch)
    if case.start in ("dirty", "staged"):
        (repo / "one").write_bytes(b"changed\r\n")
        (repo / "file space").write_bytes(b"new spaced content\n")
        (repo / "é.txt").write_bytes(b"new UTF-8 name content\n")
        (repo / "untracked").write_bytes(b"new untracked file\n")
        (repo / "ignored").write_bytes(b"ignored file\n")
        if case.start == "staged":
            git_ok(git, repo, env, "add", "two", "untracked")


def normalize(data, repo):
    return data.replace(os.fsencode(repo), b"<worktree>")


def snapshot(git, repo, env, *, bare=False, prefix=None):
    result = {"index entries": run(git, ["ls-files", "--stage", "-v"], repo, env)}
    for base, dirs, files in os.walk(repo):
        relative = Path(base).relative_to(repo)
        if relative == Path(".git") or (bare and relative == Path(".")):
            dirs[:] = [name for name in dirs if name not in ("objects", "hooks")]
            files = [name for name in files if name != "index"]
        elif relative.parts[:2] == (".git", "worktrees"):
            files = [name for name in files if name != "index"]
        for name in files:
            path = Path(base) / name
            if path.is_symlink():
                content = (os.fsencode(os.readlink(path)), "symlink")
            elif relative == Path(".") and name == "resolve.index":
                alt_env = dict(env, GIT_INDEX_FILE=str(path))
                content = run(git, ["ls-files", "--stage", "-v"], repo, alt_env)
            else:
                content = (normalize(path.read_bytes(), prefix or repo), path.stat().st_mode & 0o111)
            result[str(relative / name)] = content
    return result


def compare(case, git, ngit, source, env):
    if case.sequence_editor:
        env = dict(env, GIT_SEQUENCE_EDITOR=case.sequence_editor)
    repos = (source.with_name("g"), source.with_name("n"))
    for repo in repos:
        shutil.copytree(source, repo)
        setup(case, git, repo, env)
    try:
        for step, command in enumerate(case.steps, 1):
            if command == "+resolve":
                for repo in repos:
                    (repo / "one").write_bytes(b"resolved text\n")
                args = ["add", "one"]
            else:
                args = shlex.split(command)
            results = []
            start = int(time.time())
            for exe, repo in zip((git, ngit), repos):
                status, out, err = run(exe, args, repo, env, case.stdin)
                results.append((status, normalize(out, repo), normalize(err, repo)))
            states = [snapshot(git, repo, env) for repo in repos]
            if results[0] != results[1] or states[0] != states[1]:
                end = int(time.time())
                for i, repo in enumerate(repos):
                    canonicalize = rebase_normalizer(git, repo, env, start, end)
                    results[i] = canonicalize(results[i])
                    states[i] = {path: canonicalize(value) for path, value in states[i].items()}
            if results[0] != results[1] or states[0] != states[1]:
                changed = sorted(key for key in states[0].keys() | states[1].keys()
                                 if states[0].get(key) != states[1].get(key))
                fields = [name for i, name in enumerate(("exit", "stdout", "stderr"))
                          if results[0][i] != results[1][i]]
                print(f"FAIL {case.command}/{case.name} step {step} ({command})",
                      ", ".join(fields + changed))
                print("  Git ", tuple(repr(value)[:220] for value in results[0]))
                print("  ngit", tuple(repr(value)[:220] for value in results[1]))
                return False
    finally:
        for repo in repos:
            shutil.rmtree(repo)
    return True


def compare_layouts(git, ngit, root, env, command):
    commands = (
        ("rebase", "--apply", "clean"),
        ("am", "--empty=stop", "-"),
        ("am", "--empty=keep", "-"),
        ("am", "--empty=drop"),
        ("cherry-pick", "clean"),
        ("revert", "--no-edit", "HEAD"),
        ("commit", "--dry-run", "--porcelain", "--", "é file"),
        ("add", "--", "é file"),
    )
    passed = failed = 0
    for object_format in ("sha1", "sha256"):
        group = root / object_format
        group.mkdir()
        source = fixture(git, group, env, object_format)
        for layout in ("bare", "subdir", "linked"):
            for number, args in enumerate(commands):
                if command and args[0] != command:
                    continue
                results = []
                for name, exe in (("git", git), ("ngit", ngit)):
                    holder = group / f"{layout}-{number}-{name}"
                    holder.mkdir()
                    repo = holder / "repo"
                    if layout == "bare":
                        git_ok(git, holder, env, "clone", "-q", "--bare", str(source), "repo")
                        git_ok(git, repo, env, "symbolic-ref", "HEAD", "refs/heads/topic")
                        cwd = repo
                    else:
                        shutil.copytree(source, repo)
                        git_ok(git, repo, env, "switch", "-q", "topic")
                        worktree = repo
                        if layout == "linked":
                            worktree = holder / "linked"
                            git_ok(git, repo, env, "worktree", "add", "-qb", "review", str(worktree))
                        cwd = worktree / (".subdir" if layout == "linked" else "subdir")
                        cwd.mkdir()
                        (cwd / "é file").write_text("subdirectory file\n", encoding="utf-8")
                    stdin = None
                    if args[0] == "am":
                        stdin = (group / "patch2").read_bytes() if len(args) == 2 else b""
                        if layout != "bare" and args[1] == "--empty=keep":
                            (cwd / "-").write_bytes((group / "patch2").read_bytes())
                    status, out, err = run(exe, args, cwd, env, stdin)
                    states = snapshot(git, repo, env, bare=layout == "bare", prefix=holder)
                    if layout == "linked":
                        linked = snapshot(git, worktree, env, prefix=holder)
                        states.update(("linked/" + path, value) for path, value in linked.items())
                    results.append((status, normalize(out, holder), normalize(err, holder), states))
                if results[0] == results[1]:
                    passed += 1
                else:
                    failed += 1
                    print(f"FAIL {object_format}/{layout}/{' '.join(args)}")
                    git_result, ngit_result = results
                    if git_result[:3] != ngit_result[:3]:
                        print(f"  git {git_result[:3]!r}\n  ngit {ngit_result[:3]!r}")
                    git_state, ngit_state = git_result[3], ngit_result[3]
                    changed = sorted(path for path in git_state.keys() | ngit_state.keys()
                                     if git_state.get(path) != ngit_state.get(path))
                    if changed:
                        print(f"  files: {', '.join(changed)}")
    print(f"repository layouts: {passed} passed, {failed} differed")
    return failed


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ngit", type=lambda value: os.path.abspath(value))
    parser.add_argument("--command", choices=("rebase", "am", "cherry-pick", "revert", "commit", "add"))
    parser.add_argument("--match", default="")
    parser.add_argument("--layouts", action="store_true")
    args = parser.parse_args()
    git = shutil.which("git")
    if not git:
        parser.error("cannot find Git on PATH")

    cases = list(hand_cases())
    for command, count in Counter(case.command for case in cases).items():
        if count < 60:
            parser.error(f"{command} table has {count} cases, requires at least 60")
    cases = [case for case in cases if (not args.command or args.command == case.command)
             and args.match in case.name]
    if not cases:
        parser.error("no matching cases")

    outcomes = Counter()
    with tempfile.TemporaryDirectory(prefix="ngit-hand-") as temporary:
        root = Path(temporary)
        home = root / "home"
        home.mkdir()
        env = {name: value for name, value in os.environ.items() if not name.startswith("GIT_")}
        env.update(HOME=str(home), LC_ALL="C", TERM="dumb", TZ="UTC",
                   GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull,
                   GIT_AUTHOR_NAME="Hand Author", GIT_AUTHOR_EMAIL="a@example.org",
                   GIT_COMMITTER_NAME="Hand Committer", GIT_COMMITTER_EMAIL="c@example.org",
                   GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
                   GIT_EDITOR="true", GIT_SEQUENCE_EDITOR="true")
        if args.layouts:
            return bool(compare_layouts(git, args.ngit, root, env, args.command))
        source = fixture(git, root, env)
        for case in cases:
            try:
                matched = compare(case, git, args.ngit, source, env)
            except subprocess.TimeoutExpired:
                print(f"FAIL {case.command}/{case.name}: command timed out")
                matched = False
            outcomes[case.command, matched] += 1
    for command in dict.fromkeys(case.command for case in cases):
        print(f"{command}: {outcomes[command, True]} passed, {outcomes[command, False]} differed")
    return int(any(not matched for _, matched in outcomes))


if __name__ == "__main__":
    raise SystemExit(main())
