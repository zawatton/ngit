#!/usr/bin/env python3
"""Options of work-tree commands, compared with git line by line.

The table format and the comparisons are those of test/option-table.py,
whose code this file reuses.  Words given as arguments select the lines
containing them.
"""

import importlib.util
import os
import sys

_spec = importlib.util.spec_from_file_location(
    "option_table", os.path.join(os.path.dirname(os.path.abspath(__file__)), "option-table.py"))
ot = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(ot)
git, write, commit, lines = ot.git, ot.write, ot.commit, ot.lines
ot.TABLE.clear()


def tracked(d):
    write(d, "a", "1\n")
    write(d, "b", "2\n")
    write(d, "d/c", "3\n")
    write(d, "x", "#!/bin/sh\n")
    os.chmod(os.path.join(d, "x"), 0o755)
    write(d, ".gitignore", "*.ig\n")
    commit(d, "one")
    git(d, "branch", "side")
    write(d, "a", "1\n2\n")
    write(d, "d/e", "4\n")
    commit(d, "two")


def dirty(d):
    tracked(d)
    write(d, "s", "staged\n")
    git(d, "add", "s")
    write(d, "a", "1\n2\nm\n")
    os.remove(os.path.join(d, "b"))
    os.remove(os.path.join(d, "x"))
    write(d, "x", "#!/bin/sh\n")
    write(d, "new", "n\n")
    write(d, "d/new", "n\n")
    write(d, "y.ig", "i\n")


def conflicted(d):
    tracked(d)
    git(d, "checkout", "-q", "side")
    write(d, "a", "s\n")
    write(d, "d/c", "sc\n")
    commit(d, "side")
    git(d, "checkout", "-q", "main")
    write(d, "a", "t\n")
    write(d, "d/c", "tc\n")
    commit(d, "three")
    git(d, "merge", "side", check=False)
    write(d, "b", "m\n")
    write(d, "new", "n\n")


def sides(d):
    """Main and side differ; side tracks y.ig, which is untracked here."""
    write(d, ".gitignore", "*.ig\n")
    write(d, "a", "1\n")
    write(d, "d", "3\n")
    commit(d, "one")
    git(d, "checkout", "-q", "-b", "side")
    write(d, "a", "s\n")
    write(d, "y.ig", "i\n")
    git(d, "add", "-f", "a", "y.ig")
    git(d, "commit", "-q", "-m", "side")
    git(d, "checkout", "-q", "main")
    write(d, "a", "t\n")
    commit(d, "two")


ot.SETUPS = {"dirty": (dirty, ()), "dirty256": (dirty, ("--object-format=sha256",)),
             "tracked": (tracked, ()), "conflicted": (conflicted, ()), "sides": (sides, ())}

# `s' shows what the status and the intent-to-add bits are afterwards.
S = "; git status --porcelain --ignored; git ls-files --debug | grep flags"

# --pathspec-from-file and --pathspec-file-nul.
for cmd in ("g add", "g reset", "g rm -f"):
    lines("dirty", *(line % cmd for line in (
        "echo a | %s --pathspec-from-file=-",
        "printf 'a\\nb\\n' >../l; %s --pathspec-from-file ../l",
        "printf 'a\\r\\nd\\r\\n' | %s -r --pathspec-from-file=-" if cmd == "g rm -f"
        else "printf 'a\\r\\nb\\r\\n' | %s --pathspec-from-file=-",
        "printf '\"a\"\\n' | %s --pathspec-from-file=-",
        "printf 'a\\0b\\0' | %s --pathspec-from-file=- --pathspec-file-nul",
        "printf 'a\\n\\nb\\n' | %s --pathspec-from-file=-",
        "printf '\"a\\n' | %s --pathspec-from-file=-",
        "%s --pathspec-from-file=- </dev/null",
        "%s --pathspec-from-file=nowhere",
        "%s --pathspec-from-file",
        "%s --pathspec-file-nul a",
        "%s --pathspec-from-file=nowhere --no-pathspec-from-file a",
        "echo a | %s --pathspec-from-file=- --pathspec-file-nul --no-pathspec-file-nul",
        "echo nothing | %s --pathspec-from-file=-",
        "printf 'c\\n' >../l; cd d && %s --pathspec-from-file=../../l",
        "echo a | %s --pathspec-from-file=- b",
        "echo a >../l; %s --pathspec-from-file=nowhere --pathspec-from-file=../l",
    )))
lines("dirty256", "echo a | g add --pathspec-from-file=-" + S,
      "echo a | g reset --pathspec-from-file=-" + S)
lines("tracked", "g rm -r --pathspec-from-file=- </dev/null", "echo d | g rm -r --pathspec-from-file=-")

# reset --refresh, --no-refresh, -N.
lines("dirty", *("g reset " + a + S for a in (
    "-N", "-N HEAD~1", "--mixed -N side", "-N side -- a s", "--intent-to-add HEAD~1",
    "-N --no-intent-to-add HEAD~1", "-qN HEAD~1", "-N --hard", "-N --soft",
    "-N --merge", "-N --keep HEAD", "-N --hard -- a", "--refresh", "--no-refresh",
    "--no-refresh --refresh", "--refresh --no-refresh", "--no-refresh HEAD~1",
    "-q --no-quiet", "--no-quiet -q", "--quiet --no-quiet HEAD~1", "--no-refresh -- a",
    "--no-intent-to-add", "-N --no-refresh side")))
lines("dirty", "git add -A; g reset -N" + S, "git add -A; g reset -N -- new b" + S,
      "git checkout -q --detach; g reset -N HEAD~1; git reflog -2 --format=%gs" + S,
      "git add x.ig -f 2>/dev/null; git add -f y.ig; g reset -N" + S)
lines("dirty256", "g reset -N HEAD~1" + S, "g reset --no-refresh HEAD~1" + S)
lines("conflicted", *("g reset " + a + S for a in (
    "-N", "-N side", "--refresh", "--no-refresh", "-N -- a")))

# add --refresh, --ignore-missing, --ignore-removal.
lines("dirty", *("g add " + a + S for a in (
    "--refresh a", "--refresh .", "--refresh -v .", "--refresh -v d", "--refresh",
    "--refresh -A -v", "--refresh -u -v", "--refresh nothing", "--refresh new",
    "--refresh -n -v .", "--refresh -v a nothing", "-v --refresh --no-refresh .",
    "--no-refresh --refresh -v .", "--ignore-removal .", "--no-all .",
    "--ignore-removal -v .", "--ignore-removal", "--ignore-removal -A",
    "-A --ignore-removal", "--ignore-removal -u", "--no-ignore-removal",
    "--ignore-removal --no-ignore-removal .", "--no-ignore-removal --ignore-removal .",
    "--all --no-all b", "--no-all b", "-A -u", "--no-ignore-removal -u",
    "--ignore-missing a", "-n --ignore-missing nothing", "-n --ignore-missing nothing.ig a",
    "-n --ignore-missing y.ig", "--dry-run --ignore-missing --no-ignore-missing nothing",
    "--ignore-removal -n -v .")))
lines("dirty256", "g add --ignore-removal ." + S, "g add --refresh -v ." + S)
lines("conflicted", *("g add " + a + S for a in (
    "--refresh .", "--refresh -v .", "--refresh a", "--ignore-removal .",
    "--ignore-removal a")))
lines("conflicted", "rm a; g add --ignore-removal ." + S, "rm a; g add --no-all -v a" + S,
      "rm a; g add --refresh -v ." + S)
lines("tracked",
      "rm a; mkdir a; echo 1 >a/z; g add --ignore-removal ." + S,
      "rm -r d; echo 1 >d; g add --ignore-removal -v ." + S)

# checkout, switch and restore.
C = "g checkout "
M = "git merge -q side >/dev/null 2>&1; "
T = "; git status --porcelain --ignored; cat a y.ig 2>&1; git symbolic-ref -q HEAD"
lines("sides", *(M + c + T for c in (
    "g checkout -m a", "g checkout -m .", "echo x >a; g checkout -m a", "g checkout -m -- a d",
    "g checkout -q -m a", "g checkout --no-quiet -q --no-quiet -m a", "g checkout --ours a",
    "g checkout --theirs a d", "g checkout -2 .", "g checkout --theirs", "g checkout --ours",
    "g checkout --ours main", "g checkout -f a d", "g checkout a d", "g checkout -m --no-merge a",
    "g checkout --ours HEAD a", "g restore --ignore-unmerged .", "g restore .",
    "g restore --overlay --ignore-unmerged d a", "g restore --ignore-unmerged --source=HEAD .",
    "g restore --ours --overlay a", "g restore --theirs a")))
lines("sides", *(c + T for c in (
    "g checkout --overlay", "g checkout --no-overlay", "g checkout --ours -b z",
    "g checkout --overlay side", "g checkout --overlay side -- .",
    "g checkout --no-overlay side -- .", "g checkout --no-overlay --overlay side -- .",
    "g checkout --overlay --no-overlay side -- .", "g checkout --progress side",
    "g checkout --no-progress --progress main~1", "g checkout --overwrite-ignore side",
    "g switch --progress side", "echo mine >y.ig; g checkout side",
    "echo mine >y.ig; g checkout --no-overwrite-ignore side",
    "echo mine >y.ig; g switch --no-overwrite-ignore side",
    "echo mine >y.ig; g switch --no-overwrite-ignore --overwrite-ignore side",
    "echo mine >y.ig; g checkout --overwrite-ignore --no-overwrite-ignore side",
    "git worktree add -q ../w side; g checkout side 2>&1 | sed \"s,/[^ ']*/w',W',\"",
    "git worktree add -q ../w side; g checkout --ignore-other-worktrees side",
    "git worktree add -q ../w side; g switch --ignore-other-worktrees side",
    "git worktree add -q ../w side; g switch --ignore-other-worktrees --no-ignore-other-worktrees side 2>&1 | sed \"s,/[^ ']*/w',W',\"",
    "g checkout --ignore-other-worktrees -- a", "g checkout --ignore-skip-worktree-bits -- a",
    "g switch --no-create main", "g switch -c z --no-create", "g switch -C z --no-force-create main",
    "echo x >a; g switch --discard-changes --no-discard-changes side",
    "g checkout -q --no-quiet main", "g switch -q --no-quiet side",
    "g restore --no-staged a", "g restore --no-worktree a", "echo x >a; g restore -S --no-staged a",
    "echo x >a; git add a; g restore -S --no-worktree a", "echo x >a; g restore -S -W --no-staged a",
    "echo x >a; g restore --no-source a", "echo x >a; g restore -s side --no-source a",
    "g restore --overlay --source=main~1 .", "git checkout -q side; g restore --overlay -s main -SW .",
    "git checkout -q side; g restore --no-overlay -s main -SW .",
    # With --overlay only paths of the source match, not those of the index.
    "echo n >new; git add new; g restore --overlay --source=main new a",
    "echo n >new; echo m >new2; git add new new2; g restore -S --overlay --source=main new new2",
    "echo x >a; g restore --progress a", "echo x >a; g restore -q --no-quiet a",
)))
lines("dirty", *(c + "; git status --porcelain --ignored; git symbolic-ref -q HEAD" for c in (
    "echo a | g restore --pathspec-from-file=-", "echo a | g restore --pathspec-from-file=- b",
    "g restore --pathspec-from-file=- </dev/null", "echo a | g restore -S --pathspec-from-file=-",
    "printf 'a\\0b' | g restore --pathspec-from-file=- --pathspec-file-nul",
    "g restore --pathspec-file-nul a", "echo a | g checkout --pathspec-from-file=-",
    "echo a | g checkout HEAD~1 --pathspec-from-file=-",
    "echo a | g checkout --pathspec-from-file - HEAD",
    "g checkout --pathspec-from-file=- </dev/null", "g checkout HEAD --pathspec-from-file=- </dev/null",
    "g checkout side --pathspec-from-file=- </dev/null",
    "echo a | g checkout --detach --pathspec-from-file=-",
    "echo a | g checkout -b z --pathspec-from-file=-",
    "echo a | g checkout HEAD a --pathspec-from-file=-",
    "echo a | g checkout --pathspec-from-file=- a", "echo a | g checkout -- --pathspec-from-file=-",
    "g checkout --pathspec-file-nul a", "g checkout --pathspec-from-file=nowhere",
    "cd d && echo e | g checkout --pathspec-from-file=-",
    "cd d && echo e | g restore --pathspec-from-file=-",
    "cd d && echo ../a | g reset --pathspec-from-file=-",
    "cd d && echo new | g add --pathspec-from-file=-",
)))

# commit --reset-author, --branch, --status, --ahead-behind.
U = ("git config branch.main.remote .; git config branch.main.merge refs/heads/u; git branch u; "
     "git commit -qam upd; echo z >>a; git add a; ")
L = "; git log -3 --date=raw --format='%s|%an|%ae|%ad|%cn'; git status --porcelain"
lines("tracked", *(U + "g commit " + a + L for a in (
    "--short --branch", "--short --branch --no-ahead-behind", "--porcelain --branch --ahead-behind",
    "--dry-run --no-branch --short --branch", "--dry-run --branch --no-branch --short",
    "-m x --branch --ahead-behind", "-m x --no-status", "--no-status", "--status",
    "--no-status --status", "--short --no-short -m w", "--porcelain --no-porcelain -m w",
    "--long --no-long -m w", "--dry-run --no-dry-run -m w", "--reset-author -m y",
    "--reset-author --amend --no-edit", "--reset-author --amend --no-edit --date=2000-01-01T00:00:00",
    "--reset-author --author='Q <q@q>' --amend --no-edit",
    "--amend --reset-author --no-reset-author --no-edit", "--amend --reset-author -m z",
    "--amend --reset-author", "--amend --no-status", "-C HEAD --reset-author",
    "-c HEAD --reset-author --no-status")))
lines("tracked", U + "git config commit.status false; g commit" + L,
      U + "git config commit.status false; g commit --status" + L,
      U + "git commit -q --amend --author='Q <q@q>' --date='1500000000 +0100' --no-edit; "
      "g commit --amend --reset-author --no-edit" + L,
      U + "git checkout -q --detach; g commit --amend --reset-author --no-edit" + L)
lines("conflicted", "echo r >a; git add a d/c; g commit --no-status" + L,
      "echo r >a; git add a d/c; g commit --no-edit --no-status" + L,
      "git reset -q --hard; git cherry-pick side >/dev/null 2>&1; echo r >a; git add a d/c; "
      "g commit --reset-author --no-edit" + L,
      # The author of the picked commit wins over the one of -C.
      "git reset -q --hard; git checkout -q side; git commit -q --amend --no-edit --author='P <p@p>'; "
      "git checkout -q main; git commit -q --amend --no-edit --author='Q <q@q>'; "
      "git cherry-pick side >/dev/null 2>&1; echo r >a; git add a d/c; g commit -C HEAD" + L)
lines("tracked", U + "git commit -q --allow-empty -m other --author='Q <q@q>'; "
      "g commit --amend -C HEAD~1" + L)

# A negated option takes back the earlier one; the last one given wins.
lines("tracked", *(c + S for c in (
    "g rm -n --no-dry-run a", "g rm -f --no-force a", "g rm --no-force -f a",
    "g rm --cached --no-cached a", "g mv -n --no-dry-run a z", "g mv -v --no-verbose a z",
    "g add -nv --no-verbose .", "g add --no-patch --no-interactive .",
    "echo u >u; g clean -nf --no-force", "echo u >u; g clean -f -q --no-quiet",
    "g status -s --no-short", "g status -uno --no-untracked-files",
    "g status --porcelain --no-porcelain", "git branch s; g branch --with main",
    "git branch s; g branch --without=HEAD", "git tag t; g tag --with main",
    "g tag -m '--no-annotate' t1", "g ls-tree --abbrev=5 --no-abbrev HEAD",
    "g name-rev --name-only --no-name-only HEAD", "g blame --root --no-root a",
    "g commit --amend --no-edit; g reset --no-patch HEAD~0")))

# Found by the random test.
lines("tracked", *(c + S for c in (
    "g checkout -m", "git commit -qam x; g commit --amend --allow-empty --no-edit",
    "git commit -q --allow-empty -m e; g commit --amend --no-edit",
    "echo z >>a; git add a; git show HEAD:a >a; g checkout",
    "git branch s; g checkout -b s a", "git branch s; g checkout --detach -b s HEAD a",
    "g checkout -b n --pathspec-from-file=/dev/null",
    "g checkout --no-overlay HEAD a", "g switch -f -m main",
    "g restore --ignore-unmerged -m a", "g restore --no-worktree --source=nope a")))
lines("conflicted", "g restore -m --ignore-unmerged a" + S, "g commit --amend" + S)

# Review round: paths which replace a file or a directory, unmerged entries.
lines("tracked", *(c + S + "; git ls-tree -r HEAD" for c in (
    "rm a; mkdir a; echo n >a/z; git add -A; g commit -m m a/z",
    "rm -r d; echo n >d; git add -A; g commit -m m d",
    "git branch s; g checkout --theirs -b s", "git branch s; g checkout --detach -b s HEAD",
    "git branch s; g switch --detach -c s s", "g checkout -b n --orphan m",
    "g add --ignore-errors -u u", "g add --refresh -A nothing .",
    "git log --oneline -Sa --no-quiet; g log --oneline -Sa --no-quiet")))
lines("conflicted", "g rm -n -r ." + S, "g rm -n -f -r d" + S, "g checkout a nothing" + S)

# switch --discard-changes: an index-only path under untracked files is kept,
# a path in both the index and the target is written over whatever is there.
W = S + "; ls -R . | head -30"
for change in ("echo s >d/e; git add -A", "echo z >z; git add -A", "git rm -q d/e"):
    lines("tracked", *("git checkout -qb o; " + change + "; git commit -qm o; git checkout -q main; "
                       + state + "; g switch --discard-changes o" + W for state in (
        "echo m >n; git add n; rm n; mkdir n; echo u >n/u",
        "echo m >d/n; git add d/n; rm d/n; mkdir d/n; echo u >d/n/u",
        "rm d/e; mkdir d/e; echo u >d/e/u", "rm -r d; echo u >d")))

# switch -m: what git's `add -u' dropped is not written over untracked files.
lines("tracked", *("git checkout -qb o; echo z >z; echo 2 >a; git add -A; git commit -qm o; "
                   "git checkout -q main; echo dirty >>a; " + state + "; g switch -m o" + W
                   for state in ("rm -r d; echo u >d", "rm d/e; mkdir d/e; echo u >d/e/u",
                                 "rm d/c; mkdir d/c; echo u >d/c/u", ":")))

# A tree path replaces stage 0 entries in its way, never unmerged ones.
STAGES = ('h=$(echo x | git hash-object -w --stdin); printf "100644 $h 2\\t%s\\n100644 $h 3\\t%s\\n" '
          '| git update-index --index-info')
for head, unmerged in (("rm a; mkdir a; echo g >a/g", "a"), ("rm -r d; echo f >d", "d/g")):
    lines("tracked", *(head + "; git add -A; git commit -qm t; git rm -rq --cached " + head.split()[2].rstrip(";")
                       + "; " + STAGES % (unmerged, unmerged) + "; g " + c + S for c in (
        "checkout HEAD -- .", "restore -s HEAD -S .", "reset HEAD -- .")))

# Nested repositories without commits, ignored folders under tracked names,
# and wildcards next to ignored paths.
for c in ("g add --ignore-errors .", "g add --ignore-errors -v -- a c?d", "g add --ignore-removal --ignore-errors .",
          "g add ."):
    lines("tracked", 'echo u >a; git init -q "c d"; mkdir n; git init -q n/m; ' + c + S)
for c in ("g add x.ig", "g add --ignore-removal x.ig", "g add --ignore-removal '*.ig'", "g add -u x.ig"):
    lines("tracked", "echo 1 >x.ig; git add -f x.ig; git commit -qm i; rm x.ig; mkdir x.ig; echo z >x.ig/z; "
          + c + S)
for c in ("g add x.ig '*.ig'", "g add '*.ig' x.ig", "g add '*.ig'", "g add -n --ignore-missing '*.ig'",
          "g add -n --ignore-missing x.ig '*.ig'", "g add -n --ignore-missing 'd/*.ig' a",
          "g add -n --ignore-missing '*.zz'", "g add -n --ignore-missing y.ig 'zz*'",
          "g add -f -n '*.ig'"):
    lines("tracked", "echo 1 >x.ig; echo 1 >d/y.ig; " + c + S)

# The order in which git refuses checkout, switch and restore options.
for c in ("switch --no-track side", "switch --no-track", "checkout --no-track side", "checkout --no-track",
          "checkout -t origin/x", "checkout --orphan n -t", "switch --orphan n --no-track",
          "restore --ours -m --no-staged -- a", "restore --ours --ignore-unmerged -m --source=HEAD a",
          "restore --conflict=bad --theirs a", "restore --source=nope", "checkout --conflict=bad a",
          "checkout -b side -- d/c", "checkout -b side . d/c", "checkout --ours -B n HEAD a",
          "checkout --detach -l a", "checkout -l -- d/c", "checkout --orphan side HEAD a",
          "checkout --orphan bad..name . a", "checkout -b n -f -m HEAD a", "checkout -B n HEAD a",
          "checkout -f --overlay --conflict=diff3 side", "checkout --orphan side --no-overlay nope"):
    lines("tracked", "g " + c + S)

for c in ("switch --no-overwrite-ignore --discard-changes side", "switch --discard-changes side"):
    lines("sides", "g " + c + W)

if __name__ == "__main__":
    sys.exit(ot.main())
