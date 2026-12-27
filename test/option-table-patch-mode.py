#!/usr/bin/env python3
"""One line per command, key and kind of change of patch mode, compared with git.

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

# `p KEYS ARGS' answers the prompts of ARGS with KEYS; `s' shows the result.
table.PRELUDE += r'''
p() { k=$1; shift; printf "$k" | g "$@"; }
s() { g status --porcelain; g diff --cached; g diff; g stash list; g log --format=%s -3; }
'''


def numbers(*changed):
    return "".join("%s\n" % ("x%d" % i if i in changed else i) for i in range(1, 31))


def patch(d):
    table.write(d, "f", numbers())
    table.write(d, "mode", "m\n")
    table.write(d, "gone", "g\n")
    table.write(d, "bin", "a\0b\n")
    table.write(d, "nonl", "one\ntwo")
    table.commit(d, "base")
    table.write(d, "f", numbers(2, 5, 25))
    os.chmod(os.path.join(d, "mode"), 0o755)
    os.remove(os.path.join(d, "gone"))
    table.write(d, "bin", "a\0c\n")
    table.write(d, "nonl", "one\nTWO")
    table.write(d, "new", "n1\nn2\n")
    table.write(d, "ita", "i1\n")
    table.git(d, "add", "-N", "ita")
    table.write(d, "untracked", "u\n")


def staged(d):
    patch(d)
    table.git(d, "add", "f", "mode", "gone", "new")
    table.write(d, "f", numbers(2, 5, 15, 25))


table.SETUPS["patch"] = (patch, ())
table.SETUPS["staged"] = (staged, ())
# add -i, commit --interactive and clean -i are refused (see docs), so no
# line here can agree with git.
table.TABLE[:] = []

KEYS = ["y\\ny\\ny\\ny\\ny\\ny\\ny\\ny\\n", "n\\ny\\nn\\ny\\nn\\ny\\n", "a\\nd\\na\\nd\\na\\n",
        "q\\n", "", "y\\n"]
table.lines("patch", *["p '%s' add -p; s" % k for k in KEYS])
table.lines("patch", *["p '%s' add -p f; s" % k for k in [
    "j\\ny\\nk\\ny\\nq\\n", "J\\nJ\\ny\\nK\\ny\\nq\\n", "g\\n3\\ny\\nq\\n", "g3\\ny\\nq\\n",
    "g9\\nq\\n", "/x25\\ny\\nq\\n", "/\\nx5\\ny\\nq\\n", "/nomatch\\nq\\n", "/[\\nq\\n",
    "s\\ny\\nn\\ny\\n", "s\\nn\\ny\\nn\\n", "p\\nP\\nq\\n", "?\\nq\\n", "x\\nzz\\n\\nq\\n",
    "Y\\nN\\nq\\n", "s\\nK\\ns\\ny"]])
table.lines(
    "patch",
    "p 'n\\nn\\ny\\n' add -p -- mode gone new ita",
    "p 'y\\ny\\n' add -p bin; s",
    "p 'y\\ny\\n' add -p nonl; s",
    "p 'y\\n' add -p untracked; s",
    "p 'y\\n' add -p nomatch; s",
    "p 'y\\ny\\n' add --patch ita gone; s",
    "p 'e\\n' add -p f; s",
    "GIT_EDITOR=false; export GIT_EDITOR; p 'e\\nq\\n' add -p f; s",
    "g config core.editor true; p 'e\\nq\\n' add -p f; s",
    "g config interactive.singleKey true; p 'y\\nn\\n' add -p f; s",
    "g config diff.context 0; p 'y\\nn\\ny\\n' add -p f; s",
    "g config diff.suppressBlankEmpty true; p 'y\\nn\\n' add -p f; s",
    "g config interactive.diffFilter 'sed s/^/X/'; g config color.ui always; p 'y\\nn\\n' add -p f; s",
    "g config interactive.diffFilter 'head -1'; g config color.ui always; p 'y\\n' add -p f; s",
    "g config color.ui always; p '?\\ny\\nq\\n' add -p f; s",
    "printf 'y\\r\\nn\\r\\n' | g add -p f; s",
)
for command in ("checkout -p", "checkout -p HEAD", "restore -p", "restore -p --source=HEAD",
                "stash push -p", "stash -p", "stash save -p", "commit -p -mm"):
    table.lines("patch", *["p '%s' %s; s" % (k, command) for k in KEYS])
for command in ("reset -p", "reset -p HEAD", "restore -p --staged", "checkout -p HEAD",
                "restore -p --staged --worktree --source=HEAD", "stash push -p", "commit -p -mm"):
    table.lines("staged", *["p '%s' %s; s" % (k, command) for k in KEYS])
table.lines(
    "staged",
    "p 'y\\ny\\n' reset -p HEAD -- f; s",
    "p 'y\\ny\\n' stash push -p --no-keep-index; s",
    "p 'y\\ny\\n' stash push -p --keep-index; s",
    "p 'y\\ny\\n' stash push -p --staged; s",
    "p 'y\\ny\\n' stash push -p -u; s",
    "p 'y\\ny\\n' stash push -p -a; s",
    "p 'y\\n' stash push -p -m note -- f; s",
    "p 'n\\nn\\nn\\nn\\n' stash push -p -q; s",
    "p 'y\\n' stash push -p nomatch; s",
    "p 'y\\n' stash save -p some words; s",
    "p 'y\\n' commit -p -a -mm; s",
    "p 'y\\n' commit -p -i -mm f; s",
    "p 'n\\nn\\nn\\nn\\n' commit -p; s",
    "p 'y\\ny\\n' commit -p -mm f; s",
    "p 'y\\ny\\n' commit -p --dry-run -mm; s",
)

if __name__ == "__main__":
    sys.exit(table.main())
