#!/usr/bin/env python3
"""One line per command, prompt and option of the interactive menus, compared with git.

`add -i', `commit --interactive' and `clean -i' read the keys of each line.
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

# `k KEYS ARGS' runs a command with KEYS (a printf format) as its input.
table.PRELUDE += r'''
k() { keys=$1; shift; printf "$keys" | g "$@"; }
'''


def menu(d):
    os.makedirs(os.path.join(d, "d"))
    for name in ("a", "b", "d/c"):
        table.write(d, name, "1\n2\n3\n")
    table.write(d, ".gitignore", "*.o\nig/\n")
    table.commit(d, "one")
    table.write(d, "a", "1\nx\n3\n")
    table.git(d, "add", "a")
    table.write(d, "a", "1\nx\ny\n")
    table.write(d, "b", "0\n1\n2\n3\n")
    table.write(d, "d/c", "1\n2\n")
    for name in ("u1", "u2", "d/u3", "x.o"):
        table.write(d, name, "new\n")
    for name in ("ig", "nd"):
        os.makedirs(os.path.join(d, name))
        table.write(d, name + "/f", "new\n")


table.SETUPS["menu"] = (menu, ())
table.TABLE[:] = []
add = ["k '%s' add -i" % keys for keys in (
    "", "q\\n", "h\\n", "?\\n\\n", "s\\n", "1\\n", "u\\n1\\n\\nq\\n", "u\\n*\\n", "u\\n1-2\\n\\n",
    "u\\n2-\\n\\n", "u\\n-1\\n*\\n-2\\n\\n", "u\\n1,3\\n\\n", "u\\nb\\n\\n", "u\\n?\\n\\n",
    "u\\n9\\n\\n", "u\\n1\\n", "r\\n1\\n\\n", "r\\n*\\n", "a\\n1\\n\\n", "a\\n*\\n", "a\\n",
    "p\\n1\\n\\ny\\nn\\nq\\n", "p\\n*\\ny\\n", "p\\n\\n", "d\\n1\\n\\n", "d\\n*\\n",
    "up\\n1\\n\\n", "zz\\n9\\n1-2\\n\\n", "*\\n", "u\\r\\n1\\r\\n\\r\\nq\\r\\n")]
table.lines(
    "menu",
    *add,
    "k 'u\\n*\\n' add --interactive b d",
    "k 's\\n' add -i nomatch",
    "cd d; k 's\\nu\\n*\\n' add -i",
    "g config interactive.diffFilter 'sed s/^/:/'; k 'p\\n1\\n\\nq\\n' add -i",
    "g config color.interactive always; k 's\\nh\\nu\\n9\\n' add -i",
    "g add -A; g commit -qm all; k 's\\nu\\nr\\na\\np\\nd\\n' add -i",
    "g update-ref -d HEAD; k 's\\nr\\n1\\n\\nq\\n' add -i",
    "g add -N u1; k 's\\nu\\n*\\nq\\n' add -i",
    "k 'u\\n1\\n\\nq\\n' commit --interactive -mm; g log --format=%s",
    "k 'q\\n' commit --interactive -mm; g status --porcelain",
    "k 'u\\n*\\nq\\n' commit --interactive -mm b; g status --porcelain",
    "k '' commit --interactive -mm; g status --porcelain",
)
clean = ["k '%s' clean -i" % keys for keys in (
    "", "q\\n", "h\\n", "?\\nq\\n", " ?\\nq\\n", "c\\n", "1\\n", "zz\\n7\\n1 2\\n\\nq\\n",
    "f\\nu*\\n\\nc\\n", "f\\nu* !u1\\n\\nc\\n", "f\\nu1\\r\\n\\nc\\n", "f\\n\\r\\n\\nq\\n",
    "f\\n*\\n", "f\\nzz\\n\\nq\\n", "f\\n", "s\\n1\\n\\nc\\n", "s\\n*\\n\\nc\\n",
    "s\\n-1\\n\\nq\\n", "s\\n1-2 3\\n\\nc\\n", "s\\n?\\n ?\\n\\nq\\n", "s\\n1\\n",
    "s\\n \\n1\\n\\nc\\n", "a\\ny\\nn\\nyes\\n", "a\\ny\\r\\ny\\r\\n", "a\\n y\\ny \\n",
    "a\\nq\\ny\\nn\\n", "clean\\n")]
table.lines(
    "menu",
    *clean,
    "k 'c\\n' clean -i -d",
    "k 'c\\n' clean -i -x -d",
    "k 'c\\n' clean -i -X -d",
    "k 'c\\n' clean -i -n",
    "k 'c\\n' clean -i -q",
    "k 'c\\n' clean -i -f -d",
    "k 'c\\n' clean -i -e 'u*' -d",
    "k 'c\\n' clean -i -d u1 nd",
    "cd d; k 'c\\n' clean -i",
    "k 'c\\n' clean -i nomatch",
    "g config clean.requireForce false; k 'q\\n' clean --interactive",
    "g config column.ui row; k 'q\\n' clean -i -d",
    "COLUMNS=20; export COLUMNS; k 's\\nq\\n\\nq\\n' clean -i -d",
    "g init -q sub; k 'c\\n' clean -i -d",
    "g init -q sub; k 'c\\n' clean -i -d -ff",
    "ln -s ../.. out; k 'c\\n' clean -i -d; ls ../.. >/dev/null",
    "g config color.interactive always; k 'h\\nf\\nzz\\n\\ns\\n9\\n\\nq\\n' clean -i",
    "g clean -q -f -d -x; k '' clean -i",
)

if __name__ == "__main__":
    sys.exit(table.main())
