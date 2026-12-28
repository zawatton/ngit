#!/usr/bin/env python3
"""Options of cherry, whatchanged, show-branch and clean, compared with git.

The table format and the comparisons are those of test/option-table.py,
whose code this file reuses.  Words given as arguments select the lines
containing them; selecting no line fails.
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


def graph(d):
    write(d, "a", "1\n2\n3\n")
    commit(d, "base")
    git(d, "branch", "side")
    git(d, "branch", "up")
    write(d, "m", "m\n")
    commit(d, "main one")
    git(d, "checkout", "-q", "side")
    write(d, "s", "s\n")
    commit(d, "side one é")
    write(d, "a", "1\n2\n3s\n")
    commit(d, "side two")
    git(d, "commit", "-q", "--allow-empty", "-m", "side empty")
    git(d, "tag", "v1")
    git(d, "checkout", "-q", "-b", "o1", "main")
    write(d, "o1", "1\n")
    commit(d, "octo one")
    git(d, "checkout", "-q", "-b", "o2", "main")
    write(d, "o2", "2\n")
    commit(d, "octo two")
    git(d, "checkout", "-q", "main")
    git(d, "cherry-pick", "side~2")
    git(d, "merge", "-q", "--no-edit", "o1", "o2")
    git(d, "checkout", "-q", "--orphan", "lone")
    commit(d, "lone root")
    git(d, "checkout", "-q", "main")
    git(d, "update-ref", "refs/remotes/origin/main", "HEAD~1")
    git(d, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/main")
    git(d, "branch", "--set-upstream-to=side", "main")


def ignored(d):
    write(d, ".gitignore", "*.o\nign/\n")
    write(d, "ro/keep", "k\n")
    write(d, "tr/t", "t\n")
    commit(d, "base")
    for path in ("ud/a.o", "ud/keep", "ud/v/b.o", "ud/m/c.o", "ud/m/k", "ign/z",
                 "tr/x.o", "top.o", "only/a.o", "e/ign/z"):
        write(d, path, "x\n")
    os.mkdir(os.path.join(d, "ud", "empty"))
    git(d, "init", "-q", "nest/x")
    write(d, "nest/q.o", "q\n")
    git(d, "init", "-q", "only/n")
    git(d, "init", "-q", "bare-ish/n")
    write(d, "ro/a", "a\n")


ot.SETUPS = {"graph": (graph, ()), "graph256": (graph, ("--object-format=sha256",)),
             "ignored": (ignored, ())}

for a in ("", "-v", "--abbrev=6 -v", "--no-abbrev", "-v side", "-v side main~1", "side main base",
          "main side", "lone", "nothing", "a b c d", "-h", "--bogus", "-vq", "--verb o1"):
    lines("graph", "g cherry " + a)
lines("graph", "git checkout -q --detach; g cherry", "git checkout -q --detach; g cherry side",
      "git checkout -q o1; g cherry", "g -c core.abbrev=12 cherry -v side")

for a in ("", "-p", "--stat", "-m", "-c", "--cc", "-2", "--format=%h %s", "--root -p",
          "--no-merges", "--merges -m", "side..main", "-- a", "--since=2000-01-01", "-h",
          "--bogus", "--reverse --oneline", "--pretty=fuller"):
    lines("graph", "g whatchanged " + a)
lines("graph", "g -c log.showRoot=false whatchanged", "g -c log.abbrevCommit=true whatchanged")

for a in ("", "-a", "-r", "--current side", "--topics main side", "--sparse", "--more=2",
          "--more=-1 side", "--list", "--merge-base main side o1", "--merge-base main lone",
          "--independent main side o1 o2", "--no-name", "--sha1-name", "--topo-order",
          "--date-order", "--color", "--no-color", "--color=bogus", "'s*'", "'nothing*'",
          "nothing", "origin main", "main~1 main^2", "-g", "-g3 side", "-g2,1 main",
          "--reflog=3,2000-01-01 main", "-g v1", "-g HEAD", "-g main side", "--reflog=40",
          "-g --current", "--more=1 --independent", "-ar", "-az", "--no", "--al", "-h", "--bogus"):
    lines("graph", "g show-branch " + a)
lines("graph", "g -c showBranch.default=side -c showBranch.default=o1 show-branch",
      "g -c color.showBranch=always show-branch", "g -c color.showBranch=bogus show-branch",
      "git checkout -q --detach; g show-branch", "git checkout -q --detach; g show-branch -g",
      "git checkout -q --orphan new; g show-branch")
lines("graph", "git commit-graph write --reachable; g cherry -v side", "git commit-graph write --reachable; "
      "g show-branch -a", "git commit-graph write --reachable; g whatchanged -3")
lines("graph256", "g show-branch -a", "g cherry -v side", "g whatchanged -p -2")

for a in ("-nX", "-ndX", "-nffX", "-nffdX", "-fX", "-fdX", "-ffdX", "-nX ud", "-nX -e ud",
          "-n", "-nd", "-nffd", "-fd", "-ffd", "-ffdx"):
    lines("ignored", "g clean %s; find . -name .git -prune -o -print | sort" % a)
# The work tree is made writable again so that it can be compared.
for a in ("-f", "-fd", "-fdq", "-fdx", "-f ro", "-nfd"):
    lines("ignored", "mkdir -p tr/ro2 ud/ro3; echo >tr/ro2/c; echo >ud/ro3/d; "
          "chmod a-w ro tr/ro2 ud/ro3; g clean %s 2>&1; chmod -R u+w ro tr ud 2>/dev/null; "
          "find . -name .git -prune -o -print | sort" % a)
for a in ("-fd", "-nd"):
    lines("ignored", "mkdir locked; chmod a-rwx locked ud/v; g clean %s 2>&1; "
          "chmod -f u+rwx locked ud/v; find . -name .git -prune -o -print | sort" % a)


# What is and is not a repository, pathspecs walking into folders, ignored
# folders with tracked content.
_keep = "; find . -name .git -prune -o -print | sort"
for setup, a in (
        ("mkdir -p bad/n; echo x >bad/n/f; echo 'gitdir: nowhere' >bad/n/.git", "-fd"),
        ("mkdir -p bad; echo x >bad/f; echo 'gitdir: nowhere' >bad/.git", "-ffd"),
        ("git init -q ud/x.o; echo '*.o' >>.git/info/exclude", "-fd"),
        ("git init -q ud/sub.git", "-ffd -- ud '*.zz'"),
        ("git init -q ud/sub.git; echo x >ud/sub.git/f", "-ffd -- ud/sub.git '*.zz'"),
        ("mkdir -p w/e; echo x >w/a; echo x >w/e/b", "-nd -- w '*.zz'"),
        ("mkdir -p k/e; echo x >k/t; git add -f k/t; echo x >k/u; echo x >k/e/g; "
         "echo k/ >>.git/info/exclude", "-fdX"),
        ("mkdir -p k; echo x >k/t; git add -f k/t; echo k/ >>.git/info/exclude",\
         "-fd -- k/nope/"),
):
    lines("ignored", "%s; g clean %s 2>&1; chmod -Rf u+rwx k%s" % (setup, a, _keep))


def main():
    words = sys.argv[1:]
    if words and not any(any(w in s + " | " + c for w in words) for s, c in ot.TABLE):
        print("option-table-show-branch: no line matches")
        return 1
    return ot.main()


if __name__ == "__main__":
    sys.exit(main())
