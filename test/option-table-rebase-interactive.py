#!/usr/bin/env python3
"""One line per command, stop and option of `rebase -i', compared with git.

The machinery is option-table.py's: each line runs a shell script in two
copies of a seed repository.  Words given as arguments select lines.
"""

import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location("option_table", os.path.join(HERE, "option-table.py"))
table = importlib.util.module_from_spec(spec)
spec.loader.exec_module(table)

# `t SED-SCRIPT ARGS' rebases with a sequence editor editing the list.
table.PRELUDE += r'''
t() { e=$1; shift; GIT_SEQUENCE_EDITOR="sed -i -e '$e'" g rebase -i "$@"; }
show() { GIT_SEQUENCE_EDITOR='sh -c '\''cat "$0"; exit 1'\''' g rebase -i "$@"; }
'''


def todo(d):
    for i in range(1, 6):
        table.write(d, "f%d" % i, "%d\n" % i)
        table.commit(d, "c%d" % i)
    table.git(d, "branch", "side", "HEAD~2")
    table.write(d, "f1", "1\nx\n")
    table.commit(d, "fixup! c4")
    table.write(d, "f1", "1\nx\ny\n")
    table.commit(d, "squash! c3")
    table.git(d, "commit", "-q", "--allow-empty", "-m", "empty")


table.SETUPS["todo"] = (todo, ())
table.TABLE[:] = []
table.lines(
    "todo",
    "show HEAD~5",
    "show --autosquash HEAD~6",
    "show --update-refs HEAD~6",
    "show --exec true HEAD~3",
    "show --no-keep-empty HEAD~3",
    "show --keep-base HEAD~3",
    "show --onto HEAD~4 HEAD~2",
    "g config rebase.abbreviateCommands true; show HEAD~3",
    "g config rebase.instructionFormat '%an %s'; show HEAD~3",
    "g config core.commentChar ';'; show HEAD~3",
    "g config rebase.autosquash true; show HEAD~6",
    "g config sequence.editor false; g rebase -i HEAD~3",
    "t '' HEAD~3",
    "t d HEAD~3",
    "t '1s/pick/reword/' HEAD~3",
    "t '1s/pick/edit/' HEAD~3; g status; g rebase --continue",
    "t '1s/pick/edit/' HEAD~3; g commit --amend -qm new; g rebase --continue",
    "t '1s/pick/edit/' HEAD~3; echo z >>f1; git add f1; g rebase --continue",
    "t '1s/pick/edit/' HEAD~3; g rebase --skip",
    "t '1s/pick/edit/' HEAD~3; g rebase --abort",
    "t '1s/pick/edit/' HEAD~3; g rebase --quit",
    "t '1s/pick/edit/' HEAD~3; g rebase --show-current-patch",
    "t '1s/pick/edit/' HEAD~3; GIT_SEQUENCE_EDITOR='sed -i 1d' g rebase --edit-todo; g rebase --continue",
    "t '1s/pick/edit/' HEAD~3; git rebase --continue >/dev/null 2>&1; g status",
    "t '2s/pick/squash/' HEAD~5",
    "t '2s/pick/fixup/' HEAD~5",
    "t '2s/pick/fixup -C/' HEAD~5",
    "t '2s/pick/fixup -c/' HEAD~5",
    "t '2s/pick/fixup/;3s/pick/squash/;4s/pick/fixup/' HEAD~5",
    "t '2s/pick/drop/' HEAD~5",
    "t '2d' HEAD~5",
    "t '1anoop' HEAD~3",
    "t '1abreak' HEAD~3; g status; g rebase --continue",
    "t '1aexec true' HEAD~3",
    "t '1aexec false' HEAD~3; g rebase --continue",
    "t '1aexec false' --reschedule-failed-exec HEAD~3; g rebase --continue",
    "t '1aexec echo z >>f2' HEAD~3; g checkout f2; g rebase --continue",
    "t '1s/pick/squash/' HEAD~3; g rebase --continue; g rebase --abort",
    "t '1s/pick/bad/' HEAD~3; g rebase --abort",
    "t 's/^pick [0-9a-f]*/pick zzzz/' HEAD~3; g rebase --abort",
    "g config rebase.missingCommitsCheck warn; t 2d HEAD~3",
    "g config rebase.missingCommitsCheck error; t 2d HEAD~3; g rebase --continue; g rebase --abort",
    "g config rebase.missingCommitsCheck error; t 2d HEAD~3; GIT_SEQUENCE_EDITOR=true g rebase --edit-todo",
    "t '' --autosquash HEAD~6",
    "t '' --update-refs HEAD~6",
    "t '' --signoff HEAD~3",
    "t '' --no-ff HEAD~3",
    "t '' -q HEAD~3",
    "echo d >>f5; t '' --autostash HEAD~3",
    "t 1d HEAD~5; g reflog -4",
    "printf '#!/bin/sh\\ncat >>.git/hooklog\\n' >.git/hooks/post-rewrite; chmod +x .git/hooks/post-rewrite; t '2s/pick/fixup/' HEAD~4; cat .git/hooklog",
    "g rebase --edit-todo",
    "g rebase --show-current-patch",
    # A file in the way puts the command back on the list.
    "t '1abreak' HEAD~5; echo U >f5; g rebase --continue; g status; rm f5; g rebase --continue",
    "t '1abreak;2s/pick/reword/' HEAD~5; echo U >f5; g rebase --continue; rm f5; g rebase --continue",
    "t '1abreak;2s/pick/edit/' HEAD~5; echo U >f5; g rebase --continue; rm f5; g rebase --continue",
    "t '1abreak;2s/pick/squash/' HEAD~5; echo U >f5; g rebase --continue; rm f5; g rebase --continue",
    "t '1abreak;2s/pick/fixup/' HEAD~5; echo U >f5; g rebase --continue; rm f5; g rebase --continue",
    "g rebase --no-ff --exec 'test -e .git/d || { echo U >f5; touch .git/d; }' HEAD~5; rm -f f5; g rebase --continue",
    "t '1ibreak' HEAD~5; echo U >f4; g rebase --abort; g rebase --skip; rm f4; g rebase --abort",
    # A branch another worktree is using stays where it is.
    "g worktree add -q .git/wt side; t '' --no-ff --update-refs HEAD~5; g log --format=%s side",
)

def merges(d):
    table.write(d, "o", "o\n")
    table.commit(d, "base")
    table.git(d, "branch", "base")
    table.git(d, "checkout", "-q", "-b", "side")
    table.write(d, "s", "s\n")
    table.commit(d, "s")
    table.git(d, "checkout", "-q", "main")
    table.write(d, "m", "m\n")
    table.commit(d, "m")
    table.git(d, "merge", "-q", "--no-edit", "side")
    table.write(d, "t", "t\n")
    table.commit(d, "t")


table.SETUPS["merges"] = (merges, ())
table.lines(
    "merges",
    "show -r base",
    "show --rebase-merges=rebase-cousins base",
    "show -r --root",
    "show --root",
    "g config rebase.rebaseMerges true; show base",
    "g config rebase.rebaseMerges true; show --no-rebase-merges base",
    "g rebase -r --force-rebase base",
    "g rebase -r -q --force-rebase base",
    "g rebase --rebase-merges --root --force-rebase",
    "g rebase --root --force-rebase",
    "t 's/^merge -C/merge -c/' -r base",
    "GIT_EDITOR=true t 's/^merge -C [0-9a-f]*/merge/' -r --force-rebase base",
    "t '/^label side/abreak' -r --force-rebase base; g rebase --continue",
    "t '/^label side/abreak' -r --force-rebase base; echo U >s; g rebase --continue; g status; g rebase --abort",
    "t 's/^merge /break\\nmerge /' -r --force-rebase base; echo U >s; g rebase --continue; rm s; g rebase --continue",
    "t 's/^merge /break\\nmerge /' -r --force-rebase base; g rebase --quit; g for-each-ref refs/rewritten",
    "t '1ilabel ' -r base",
    "t '1ireset nowhere' -r base",
    "g rebase -r --force-rebase --update-refs base",
)

if __name__ == "__main__":
    sys.exit(table.main())
