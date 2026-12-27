#!/usr/bin/env python3
"""Options of the listing commands (and apply, gc), compared with git line by line.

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


def history(d):
    write(d, ".gitignore", "*.ig\n")
    write(d, "a", "one\ntwo\nthree\n")
    write(d, "d/x", "x 0\nx 1\nx 2\nx 3\n")
    write(d, "e/f", "f\n")
    commit(d, "Add files")
    git(d, "tag", "v1")
    git(d, "branch", "side")
    write(d, "a", "one\ntwo\nthree\nfour\n")
    commit(d, "Grow a")
    git(d, "tag", "-m", "note", "v2")
    git(d, "branch", "topic/one", "HEAD~1")
    git(d, "mv", "d/x", "moved")
    commit(d, "Move x")
    git(d, "update-ref", "refs/remotes/origin/main", "HEAD~1")


def dirty(d):
    history(d)
    git(d, "mv", "moved", "again")
    write(d, "a", "one\nTWO\nthree\nfour\n")
    write(d, "u", "u\n")
    write(d, "n/m", "m\n")
    write(d, "y.ig", "i\n")
    os.remove(os.path.join(d, "e/f"))
    write(d, "e/f/g", "g\n")


def conflicted(d):
    history(d)
    git(d, "checkout", "-q", "side")
    write(d, "a", "side\n")
    commit(d, "Side")
    git(d, "checkout", "-q", "main")
    git(d, "merge", "side", check=False)
    write(d, "a", "resolved\n")
    git(d, "add", "a")


ot.SETUPS = {"history": (history, ()), "history256": (history, ("--object-format=sha256",)),
             "dirty": (dirty, ()), "dirty256": (dirty, ("--object-format=sha256",)),
             "conflicted": (conflicted, ())}

lines("history", *("g branch " + a for a in (
    "-v --abbrev=11", "-v --abbrev=0", "-v --abbrev", "-v --no-abbrev", "-a --sort=-committerdate",
    "--sort=refname --sort=authorname", "--sort=version:refname -a -v", "--sort=-HEAD",
    "--sort=upstream -vv", "--sort=nope", "--no-sort --sort=-refname",
    "--create-reflog n; git reflog show n", "--set-upstream n", "--set-upstream-to=nope",
    "--sort=numparent -v", "--sort=worktreepath")))
lines("history256", "g branch -v --abbrev=9 --sort=-objectname", "g tag --sort=-taggerdate -n")
lines("history", *("g tag " + a for a in (
    "--sort=-creatordate", "--sort=*objectname", "--sort=objecttype -n", "--sort=-version:refname -i",
    "--sort=authorname --sort=subject", "--sort=nope", "--create-reflog n HEAD~1; git reflog show n",
    "--no-edit -a -m msg n", "-a n v2", "-f -a -m m v1 v2", "--abbrev=4")))

lines("dirty", *("g ls-files " + a for a in (
    "--killed", "-k -t", "-o --directory", "-o --empty-directory --directory",
    "-o --directory --no-empty-directory", "--resolve-undo", "--exclude=u -o", "-o --exclude-from=.gitignore",
    "-o --exclude-per-directory=.gitignore", "--error-unmatch a nope", "--with-tree=HEAD~1",
    "--with-tree=HEAD -s", "--with-tree=nope", "--abbrev -s", "--abbrev=9 -s", "-s --deduplicate",
    "-c -m --deduplicate", "-c -m a .", "-c -m --error-unmatch a .", "-i -s --with-tree=HEAD",
    "-i -c --exclude=a", "--debug a | grep flags", "-z -t -o -k")))
lines("conflicted", "g ls-files --resolve-undo", "g ls-files -m --deduplicate --resolve-undo",
      "g ls-files -u --abbrev=7")
lines("dirty256", "g ls-files -s --abbrev=10 --with-tree=HEAD", "g ls-files -k -o")

lines("history", *("g blame " + a for a in (
    "--root -- moved", "--show-name --show-number --show-email -- moved", "-efn -- a", "-l -- a",
    "-t -- a", "-b -- a", "-b -l -- a", "-c -- a", "-c -l -b -- a", "--abbrev=11 -- a",
    "--no-abbrev -b -- a", "--date=short -- a", "--date=rfc -c -- a", "--date=format:%Y -- a",
    "--date=iso-strict -- moved", "--date=nope a", "--date", "--incremental -- moved",
    "--incremental -l HEAD~1 -- a", "--minimal -- a", "--progress -- a", "--progress -p -- a",
    "--contents=a -s -- a", "--contents=nope a", "-L /zz/ a", "-L /two/,/two/ a",
    "--show-stats --no-show-stats -- a")))
lines("history", "git config blame.date short; g blame a", "git config blame.blankboundary true; g blame a",
      "git config blame.showemail true; g blame a", "git config blame.showemail true; g blame --no-show-email a",
      "git config blame.showroot true; g blame --no-root a", "g blame --root --no-root a")
lines("history256", "g blame -l -b -- moved", "g blame -c -- a")
lines("dirty", "g blame -s -- again", "g blame -s -- a", "g blame -s --minimal HEAD -- a")

for c in ("g name-rev --refs=v* HEAD~1", "g name-rev --refs=refs/heads/* --exclude=main HEAD",
          "g name-rev --exclude=v1 --tags HEAD~2", "g name-rev --undefined --refs=nope HEAD",
          "g name-rev --no-undefined --refs=nope HEAD", "g name-rev --always --refs=nope HEAD",
          "g name-rev --peel-tag v2", "g name-rev --peel-tag --name-only v2 HEAD"):
    lines("history", c)

lines("dirty", *("g status " + a for a in (
    "--column", "--column=row,dense", "--no-column -s", "--column=nope", "--find-renames",
    "--find-renames=20 -s", "--find-renames=100% --porcelain", "-M90% -s", "--no-renames -M -s",
    "-uno --no-untracked-files", "--ignored --no-ignored -s")))
lines("conflicted", "g status --column -s")
lines("dirty", "g clean -n --quiet", "g clean -f --quiet; git status --porcelain --ignored",
      "g clean -fdx --quiet --no-quiet", "g clean -f -x -e u")

R = "; git for-each-ref; git fsck >/dev/null 2>&1; echo $?; git count-objects -v | grep '^count'"
for a in ("--cruft", "--no-cruft", "--cruft --max-cruft-size=1m", "--aggressive", "--no-detach",
          "--force", "--keep-largest-pack", "--prune=now --cruft"):
    lines("history", "g gc -q " + a + R)

P = "printf -- '--- a/a\\n+++ b/a\\n@@ -1 +1 @@\\n-one\\n+1\\n@@ -3 +3 @@\\n-zzz\\n+3\\n' >../p; "
for a in ("--reject", "--reject -q", "--reject --check", "--reject --cached", "--reject --3way"):
    lines("history", P + "g apply " + a + " ../p; cat a a.rej; git status --porcelain")

if __name__ == "__main__":
    sys.exit(ot.main())
