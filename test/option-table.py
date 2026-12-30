#!/usr/bin/env python3
"""Options of history and work-tree commands, compared with git line by line.

Each table line is "SETUP | SCRIPT".  SCRIPT is shell run in a copy of the
SETUP repository; `g ...' is git in one copy and ngit in the other, and
`resolve' settles the conflicted file f.  Output, exit codes, refs, reflogs,
index, work tree and state files must agree.  Words given as arguments
select the lines containing them.
"""

import concurrent.futures
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from gitpair import ENV, NGIT, git, normalize, snapshot, write  # noqa: E402

PRELUDE = r'''
g() { "$TOOL" "$@"; echo "rc=$?"; }
resolve() { printf 'resolved\n' >f && git add f; }
'''

# The editor records what it was shown and marks the first line.
EDITOR = '#!/bin/sh\ncat "$1" >>.git/edlog\nsed -i "1s/^/edited: /" "$1"\n'

TABLE = []


def lines(setup, *scripts):
    TABLE.extend((setup, script) for script in scripts)


def commit(d, msg, *args):
    git(d, "add", "-A")
    git(d, "commit", "-q", "-m", msg, *args)


def picks(d):
    write(d, "f", "1\n2\n3\n")
    commit(d, "base")
    git(d, "branch", "side")
    write(d, "g", "x\n")
    commit(d, "mainadd")
    git(d, "checkout", "-q", "side")
    write(d, "f", "1\n2\n3s\n")
    commit(d, "sidechg")
    git(d, "commit", "-q", "--allow-empty", "-m", "emptyone")
    write(d, "g", "x\n")
    commit(d, "dup")
    write(d, "f", "1m\n2\n3s\n")
    commit(d, "conf")
    git(d, "checkout", "-q", "-b", "text", "main~1")
    write(d, "z", "z\n")
    git(d, "add", "z")
    git(d, "commit", "-q", "--cleanup=verbatim", "-m",
        "subj  \n\n\n# cmt\nbody \n\n# ------------------------ >8 ------------------------\nafter\n\n")
    git(d, "checkout", "-q", "main")
    write(d, "f", "1x\n2\n3\n")
    commit(d, "mainchg")


def branches(d):
    write(d, "f", "1\n2\n3\n")
    commit(d, "base")
    git(d, "checkout", "-q", "-b", "topic")
    write(d, "t1", "t1\n")
    commit(d, "t1")
    write(d, "f", "1\n2\n3t\n")
    commit(d, "t2")
    write(d, "t3", "t3\n")
    commit(d, "t3")
    git(d, "branch", "behind", "main")
    git(d, "checkout", "-q", "-b", "clean", "main")
    write(d, "m", "m\n")
    commit(d, "m1")
    git(d, "checkout", "-q", "main")
    write(d, "f", "1\n2\n3m\n")
    write(d, "m", "m\n")
    commit(d, "m1")
    git(d, "checkout", "-q", "topic")
    git(d, "remote", "add", "origin", ".")


def renames(d):
    write(d, "a", "".join("%d\n" % i for i in range(1, 21)))
    commit(d, "base")
    git(d, "checkout", "-q", "-b", "side")
    write(d, "a", "".join("x\n" if i == 3 else "%d\n" % i for i in range(1, 21)))
    commit(d, "edit")
    git(d, "checkout", "-q", "main")
    git(d, "mv", "a", "b")
    write(d, "b", "".join("y\n" if i in (15, 16) else "%d\n" % i for i in range(1, 21)))
    commit(d, "move")


def spaces(d):
    write(d, "f", "a b\nc\nd\n")
    commit(d, "base")
    git(d, "checkout", "-q", "-b", "side")
    write(d, "f", "a  b\nc\nd\n")
    commit(d, "space")
    git(d, "checkout", "-q", "main")
    write(d, "f", "a b\t\nc\nd\n")
    commit(d, "tab")


def upstream(d):
    """main holds part of c1 and a copy of c2; side also has an empty commit."""
    write(d, "a", "a\n")
    commit(d, "base")
    git(d, "checkout", "-q", "-b", "side")
    write(d, "x", "x\n")
    commit(d, "c1")
    write(d, "y", "y\n")
    commit(d, "c2")
    git(d, "commit", "-q", "--allow-empty", "-m", "c3")
    write(d, "w", "w\n")
    commit(d, "c4")
    git(d, "checkout", "-q", "main")
    write(d, "x", "x\n")
    write(d, "q", "q\n")
    commit(d, "m1")
    git(d, "cherry-pick", "side~2")
    git(d, "checkout", "-q", "side")


def merges(d):
    write(d, "f", "1\n2\n3\n")
    write(d, "o", "o\n")
    commit(d, "base")
    git(d, "checkout", "-q", "-b", "side")
    write(d, "f", "1s\n2\n3\n")
    write(d, "ign", "theirs\n")
    commit(d, "side")
    git(d, "checkout", "-q", "-b", "ff", "main")
    write(d, "ign", "x\n")
    commit(d, "ffc")
    git(d, "checkout", "-q", "-b", "behind", "main")
    git(d, "checkout", "-q", "--orphan", "other")
    git(d, "rm", "-qrf", ".")
    write(d, "z", "z\n")
    write(d, "f", "9\n")
    commit(d, "orph")
    git(d, "checkout", "-q", "main")
    write(d, "f", "1m\n2\n3\n")
    commit(d, "mainc")
    write(d, ".git/info/exclude", "ign\n")
    git(d, "config", "pull.rebase", "false")


SETUPS = {"branches": (branches, ()), "branches256": (branches, ("--object-format=sha256",)),
          "merges": (merges, ()), "merges256": (merges, ("--object-format=sha256",)),
          "picks": (picks, ()), "picks256": (picks, ("--object-format=sha256",)),
          "renames": (renames, ()), "spaces": (spaces, ()),
          "upstream": (upstream, ()), "upstream256": (upstream, ("--object-format=sha256",))}

# cherry-pick and revert
lines("picks",
      "g cherry-pick side~2",
      "g cherry-pick side~2; g cherry-pick --skip",
      "g cherry-pick side~2; g cherry-pick --abort",
      "g cherry-pick --allow-empty side~2",
      "g cherry-pick --no-allow-empty side~2",
      "g cherry-pick side~1",
      "g cherry-pick --keep-redundant-commits side~1",
      "g cherry-pick --empty=drop side~1",
      "g cherry-pick --empty drop side~1",
      "g cherry-pick --empty=keep side~1",
      "g cherry-pick --empty=keep side~2",
      "g cherry-pick --empty=drop side~2",
      "g cherry-pick --empty=drop --allow-empty side~2",
      "g cherry-pick --keep-redundant-commits --empty=drop side~1",
      "g cherry-pick --empty=keep --empty=stop side~1",
      "g cherry-pick --empty=bogus side",
      "g cherry-pick --empty= side",
      "g cherry-pick --empty=drop side~3 side~1 side; resolve; g cherry-pick --continue",
      "g cherry-pick --empty=keep side~3..side; resolve; g cherry-pick --continue",
      "g cherry-pick --keep-redundant-commits --allow-empty-message side~3..side; cat .git/sequencer/opts; g cherry-pick --abort",
      "g cherry-pick -n --empty=keep side~3 side",
      "g checkout -q side~4; g cherry-pick --ff side~3",
      "g checkout -q side~4; g cherry-pick --ff side~3 side~2 side~1; git reflog -4",
      "g checkout -q -b t side~4; g cherry-pick --ff side~3; git reflog -2",
      "g checkout -q side~4; echo dirty >>f; g cherry-pick --ff side~3",
      "g cherry-pick --ff side~3",
      "g cherry-pick --ff --no-ff side~3",
      "g cherry-pick --ff side~4..side; cat .git/sequencer/opts; g cherry-pick --abort",
      "g cherry-pick --ff -x side~3; g cherry-pick --ff -s side~3; g cherry-pick --ff -e side~3; g cherry-pick --ff -n side~3; g cherry-pick --ff -n -x -s side~3",
      "g cherry-pick --cleanup=default text",
      "g cherry-pick --cleanup=strip -x text",
      "g cherry-pick --cleanup whitespace text",
      "g cherry-pick --cleanup=scissors text",
      "g cherry-pick --cleanup=verbatim -s text",
      "g -c commit.cleanup=strip cherry-pick text",
      "g cherry-pick --cleanup=strip --no-cleanup text",
      "g cherry-pick --cleanup=bogus side",
      "g cherry-pick --cleanup=scissors side; g cherry-pick --abort",
      "g cherry-pick --cleanup=scissors side; resolve; g cherry-pick --continue",
      "g cherry-pick -e side~3",
      "g cherry-pick --edit -x -s text",
      "g cherry-pick -e --cleanup=verbatim text",
      "g cherry-pick -e --allow-empty side~2",
      "GIT_EDITOR=false g cherry-pick -e side~3; g cherry-pick --abort",
      "g cherry-pick -e side; resolve; g cherry-pick --continue",
      "g cherry-pick side; resolve; g cherry-pick --continue -e",
      "g cherry-pick -e side side~3; cat .git/sequencer/opts; resolve; g cherry-pick --continue",
      "g cherry-pick -e side side~3; resolve; g cherry-pick --continue --no-edit",
      "g cherry-pick --no-edit side side~3; cat .git/sequencer/opts; resolve; g cherry-pick --continue",
      "g cherry-pick -X ours side",
      "g cherry-pick -Xtheirs side",
      "g cherry-pick --strategy-option=theirs side",
      "g cherry-pick --strategy-option ours --no-strategy-option side; g cherry-pick --abort",
      "g cherry-pick -X bogus side; g cherry-pick --abort",
      "g cherry-pick --strategy=recursive -X patience side; g cherry-pick --abort",
      "g cherry-pick --strategy ort -X theirs side~3..side",
      "g cherry-pick -X ours side~4..side; cat .git/sequencer/opts",
      "g cherry-pick --strategy=ort --rerere-autoupdate side side~3; cat .git/sequencer/opts; g cherry-pick --skip",
      "g cherry-pick --commit -n --commit side~3",
      "g cherry-pick -m 1 --no-mainline side~3",
      "g cherry-pick --no-gpg-sign --no-strategy side~3",
      "g cherry-pick --continue --ff; g cherry-pick --continue --strategy=ort -X ours; g cherry-pick --skip --empty=drop",
      "g cherry-pick --continue --keep-redundant-commits; g cherry-pick --quit --ff; g cherry-pick --continue -x --ff",
      "g cherry-pick --strategy",
      "g cherry-pick --empty",
      "g revert --no-edit HEAD",
      "g revert -e HEAD",
      "g revert --edit HEAD~1",
      "g revert --reference HEAD",
      "g revert --reference -s HEAD",
      "g revert -e --reference HEAD",
      "g revert --reference -n HEAD; cat .git/MERGE_MSG",
      "g -c revert.reference=true revert HEAD",
      "g -c revert.reference=true revert --no-reference HEAD",
      "g revert --cleanup=verbatim HEAD",
      "g revert --cleanup=strip -s HEAD",
      "g revert --cleanup=bogus HEAD",
      "g revert --strategy=ort -X theirs HEAD~1",
      "g revert --reference HEAD~1 HEAD; cat .git/sequencer/opts; g revert --abort",
      "g checkout -q side; g revert --reference HEAD~4 HEAD~3; resolve; g revert --continue",
      "g checkout -q side; g revert --no-edit -Xours --cleanup=strip -s HEAD~4 HEAD~3; cat .git/sequencer/opts; g revert --skip",
      "g checkout -q side; g revert -e HEAD~4 HEAD~3; resolve; g revert --continue",
      "g revert --commit --no-mainline --no-gpg-sign HEAD",
      "g cherry-pick --no-mainline; g cherry-pick -s; g revert --reference")
lines("picks256",
      "g cherry-pick --empty=drop side~3 side~1",
      "g cherry-pick --allow-empty -x side~2",
      "g revert --reference HEAD")
lines("renames",
      "g merge-base main side; g cherry-pick -X find-renames=100% side",
      "g cherry-pick -X rename-threshold=99 side; g cherry-pick --abort",
      "g cherry-pick -X find-renames=20% side",
      "g cherry-pick -X no-renames side")
lines("spaces",
      "g cherry-pick side; g cherry-pick --abort",
      "g cherry-pick -X ignore-space-change side",
      "g cherry-pick -Xignore-all-space side",
      "g cherry-pick -X ignore-space-at-eol side; g cherry-pick --abort")

# merge and pull
lines("merges",
      "g merge -X ours side",
      "g merge -Xtheirs side",
      "g merge --strategy-option=theirs side",
      "g merge --strategy-option theirs --no-strategy-option side; g merge --abort",
      "g merge -X ours -X theirs side",
      "g merge -X bogus side",
      "g merge -X ours --no-edit --strategy=recursive -X patience -X diff-algorithm=histogram side",
      "g merge -s ort -X ignore-space-change side; g merge --abort",
      "g merge -s ours -X bogus side",
      "g merge -X ours ff",
      "g merge -X ours --squash side",
      "g merge -X ours --squash --no-squash side",
      "g merge -X ours --no-commit side; GIT_AUTHOR_NAME=\"C O Mitter\" GIT_AUTHOR_EMAIL=c@example.com g merge --continue",
      "g merge --no-commit --allow-unrelated-histories -X ours other; git commit -q --no-edit",
      "g merge -v side; g merge --abort",
      "g merge --verbose -X ours side",
      "g merge -q -v -X ours side",
      "g merge -v -q -X ours side",
      "g merge -q --stat -X ours side",
      "g merge --summary -X ours side",
      "g merge --no-summary -X ours side",
      "g merge --progress --no-verify --verify -X ours side",
      "g merge other",
      "g merge --allow-unrelated-histories other; resolve; GIT_AUTHOR_NAME=\"C O Mitter\" GIT_AUTHOR_EMAIL=c@example.com g merge --continue",
      "g merge --allow-unrelated-histories -X theirs other",
      "g -c merge.conflictStyle=diff3 merge --allow-unrelated-histories other",
      "g merge --allow-unrelated-histories --no-allow-unrelated-histories other",
      "g merge --allow-unrelated-histories --squash other",
      "echo mine >ign; g merge -X ours --no-overwrite-ignore side",
      "echo mine >ign; g merge ff",
      "g reset -q --hard main~1; echo mine >ign; g merge ff",
      "g reset -q --hard main~1; echo mine >ign; g merge --no-overwrite-ignore ff",
      "g reset -q --hard main~1; echo mine >ign; g merge --no-overwrite-ignore --overwrite-ignore ff",
      "g pull --squash -X ours . side",
      "g pull --no-commit -X ours . side; g pull . side",
      "g pull -X theirs . side",
      "g pull --strategy-option=ours . side",
      "g pull -X bogus . side",
      "g pull --verbose -X ours . side",
      "g pull -q -v -X ours . side",
      "g pull --log --signoff -X ours . side",
      "g pull --summary --no-verify -X ours . side",
      "g pull --no-summary -X ours . side",
      "g pull -n -X ours . side",
      "g pull -s ours . side",
      "g pull --strategy=ort . side; g merge --abort",
      "g pull -s bogus . side",
      "g pull . other",
      "g pull --allow-unrelated-histories -X ours . other",
      "g pull --verify --progress --no-squash --commit -X ours . side",
      "g pull --edit --cleanup=verbatim -X ours . side",
      "g pull --cleanup scissors . side; g merge --abort",
      "g pull --squash --no-ff . side",
      "g pull --squash --commit . side",
      "g pull --log=1 --no-signoff --no-edit -X ours . side")
lines("merges",
      "g replay --onto main main~1..main",
      "g replay --advance main main~1..side",
      "g replay --contained --onto main main~1..side",
      "g replay --no-contained --onto main main~1..side",
      "g replay --no-advance main main~1..side",
      "g replay --no-onto main main~1..side",
      "g replay --onto main -- main~1..main",
      "g replay --onto main main^..main side^..side",
      "g replay --bad-option main~1..side",
      "g replay --ad main main~1..side",
      "g replay --onto",
      "g replay")
lines("merges256",
      "g merge -X theirs side",
      "g merge --allow-unrelated-histories -X ours other",
      "g pull --squash -X ours . side",
      "g replay --onto main main~1..main",
      "g replay --advance main main~1..side",
      "g replay --contained --onto main main~1..side",
      "g replay --no-contained --onto main main~1..side",
      "g replay --no-advance main main~1..side",
      "g replay --no-onto main main~1..side",
      "g replay --onto main -- main~1..main",
      "g replay --onto main main^..main side^..side",
      "g replay --bad-option main~1..side",
      "g replay --ad main main~1..side",
      "g replay --onto",
      "g replay")

# rebase
later = 'export GIT_COMMITTER_DATE="1700000500 +0100"; '
lines("branches",
      *[later + script for script in (
          "g rebase -v clean", "g rebase --stat clean", "g rebase --verbose --no-stat clean",
          "g -c rebase.stat=true rebase clean", "g -c rebase.stat=true rebase -n clean",
          "g rebase --stat -q clean", "g rebase -q --stat clean", "g rebase -v -q clean",
          "g rebase -f HEAD~1", "g rebase --no-ff clean",
          "g rebase --no-ff main~1", "g rebase --signoff HEAD~1", "g rebase --signoff clean",
          "g rebase --committer-date-is-author-date clean", "g rebase --committer-date-is-author-date --signoff HEAD~2",
          "g rebase --keep-base main", "g rebase -f --keep-base main", "g rebase --keep-base -v clean",
          "g rebase --keep-base --onto clean main", "g rebase -m clean", "g rebase --merge clean",
          "g rebase -v topic behind", "g rebase --stat topic behind", "g rebase --signoff topic behind",
          "g rebase -X ours main", "g rebase -Xtheirs main", "g rebase --strategy-option=ours -v main",
          "g rebase -s recursive main; cat .git/rebase-merge/strategy; g rebase --abort",
          "g rebase --strategy ort --signoff main; cat .git/rebase-merge/signoff .git/rebase-merge/strategy; resolve; GIT_EDITOR=true g rebase --continue",
          "g rebase -X patience -X ignore-space-at-eol --ignore-whitespace main; cat .git/rebase-merge/strategy_opts; g rebase --abort",
          "g rebase --committer-date-is-author-date --signoff main; ls .git/rebase-merge; resolve; GIT_EDITOR=true g rebase --continue",
          "g rebase --committer-date-is-author-date main; g rebase --skip",
          "g rebase -v --signoff main; resolve; GIT_EDITOR=true g rebase --continue",
          "g rebase -X bogus main; g rebase --abort",
          "g rebase -f main; resolve; GIT_EDITOR=true g rebase --continue",
          "g rebase --continue --signoff",
          "g pull --rebase --signoff . clean", "g pull --rebase -X ours -v . main",
          "g pull --rebase -X theirs --stat . main", "g pull --rebase --no-stat --no-verify . clean")])
lines("branches",
      "g rebase --reset-author-date clean", "g rebase --ignore-date HEAD~1",
      "g rebase --reset-author-date --committer-date-is-author-date clean",
      "g rebase --ignore-date main; resolve; GIT_EDITOR=true g rebase --continue")
lines("branches256",
      later + "g rebase --signoff --committer-date-is-author-date clean",
      later + "g rebase -X theirs -v main")

S = "; ls .git/rebase-merge; cat .git/rebase-merge/msgnum .git/rebase-merge/end .git/REBASE_HEAD"
K = "; g rebase --continue"
lines("upstream",
      *["g rebase %s main" % o for o in (
          "", "--empty=keep", "--empty=drop", "--keep-empty", "--no-keep-empty", "--reapply-cherry-picks",
          "--no-reapply-cherry-picks", "--empty=bad", "--keep-base", "--reapply-cherry-picks --empty=keep",
          "--no-keep-empty --empty=keep -x true", "-x true", "--exec=true --exec 'echo two'", "-xtrue")],
      "g rebase --empty=stop main" + S + K,
      "g rebase --empty=stop main; g rebase --skip",
      "g rebase --empty ask main; g rebase --abort",
      "g rebase --empty=stop main; git commit -q --allow-empty -m kept" + K,
      "g rebase --empty=stop main; g rebase --quit",
      "g rebase -x false main" + S + K + "; g rebase --skip; g rebase --abort",
      "g rebase -q -x false main; g status" + K + K + K,
      "g rebase -x false main; echo d >>a" + K + "; g rebase --skip; g rebase --abort",
      "g rebase -x false main; echo d >>a; git add a" + K + "; g rebase --abort",
      "g rebase -x false main; git commit -q --amend -m am" + K + "; g rebase --abort",
      "g rebase -x 'echo d >>a' main" + S + "; git checkout -q a" + K,
      "g rebase -x 'echo n >new; git add new; false' main; g rebase --abort",
      "g rebase -x nosuchcmd main; g rebase --abort",
      "g rebase -x '' main", "g rebase --continue -x true",
      "g rebase -x 'echo ran' HEAD~1", "g rebase -x 'echo ran' HEAD", "g rebase -x 'echo ran' side~3",
      "g rebase -q -x false HEAD~2" + S + "; g rebase --abort",
      "g rebase -x 'git log --format=%s -1; pwd' main",
      "mkdir sub && cd sub && g rebase -x 'echo $GIT_PREFIX $GIT_DIR; pwd' main",
      "g rebase -x 'exit 127' main; g rebase --abort",
      "g rebase --autostash -x 'test -f q' main",
      "g rebase -f -x true main", "g rebase --signoff -x false main; resolve" + K + "; g rebase --abort",
      "g rebase -x true --onto main HEAD~2", "g rebase -x true --keep-base main")
lines("upstream256", "g rebase -x false --empty=stop main" + S + K + "; g rebase --abort",
      "g rebase --no-keep-empty main")
lines("branches",
      "g rebase -x 'test ! -f t2' clean topic" + K + "; g rebase --abort",
      "g rebase -x false main; resolve; GIT_EDITOR=true g rebase --continue; g rebase --abort",
      "g rebase -x true main; resolve; GIT_EDITOR=cat g rebase --continue")
lines("picks",
      "g checkout -q --detach; g rebase main; g rebase --abort")

# a merge of an annotated tag records the tag object in MERGE_HEAD
T = "git tag -a -m 'tag msg' t side; g merge t; cat .git/MERGE_HEAD; "
for setup in ("picks", "picks256"):
    lines(setup, T + "g status; g rev-parse MERGE_HEAD", T + "resolve; g commit --no-edit",
          T + "resolve; GIT_EDITOR=cat g merge --continue", T + "g merge --abort", T + "g merge --quit",
          T + "g diff", T + "g blame -s f", T + "g log --oneline HEAD...MERGE_HEAD",
          "git tag -a -m 'tag msg' t side; g merge --no-commit -X ours t; cat .git/MERGE_HEAD; g commit --no-edit")

# usage text, people lines of --log --edit, and states after a stop
lines("picks", "g pull --bogus", "g pull -m x . side", "g pull --overwrite-ignore . side",
      "g pull --multiple . side", "g merge --edit --log side", "g merge --edit --log --no-ff side",
      "git tag -a -m t tside side; g merge --edit --log tside",
      "git tag -a -m t tside side; g merge --no-commit --edit --log tside; cat .git/MERGE_MSG",
      "g merge --no-commit --edit side; cat .git/MERGE_MSG", "g merge --edit side; cat .git/MERGE_MSG; g merge --abort",
      "git checkout -q --detach; g cherry-pick side~1; g cherry-pick --abort",
      "git checkout -q --detach; g merge side; g merge --abort",
      "echo dirty >>f; g cherry-pick side~1 side; ls .git/sequencer",
      "g cherry-pick -e --empty=stop side~1 HEAD; resolve; g cherry-pick --continue",
      "g cherry-pick --no-commit --empty=drop HEAD; ls .git", "g cherry-pick --no-commit --empty=drop side~1 side~1; git status",
      "g cherry-pick -n --empty=drop side~1 HEAD; git status")
lines("upstream", "g rebase --empty=drop -X theirs main; ls .git",
      "g rebase -f -x false main; g rebase --abort")

STATE_FILES = ("CHERRY_PICK_HEAD", "REVERT_HEAD", "MERGE_MSG", "COMMIT_EDITMSG", "SQUASH_MSG",
               "edlog", "sequencer/head", "sequencer/todo", "sequencer/opts",
               "sequencer/abort-safety", "rebase-merge/signoff", "rebase-merge/strategy",
               "rebase-merge/strategy_opts", "rebase-merge/verbose", "rebase-merge/quiet",
               "rebase-merge/cdate_is_adate", "rebase-merge/ignore_date", "rebase-merge/message",
               "rebase-merge/done", "rebase-merge/git-rebase-todo", "rebase-merge/msgnum", "rebase-merge/end",
               "rebase-merge/author-script", "rebase-merge/stopped-sha", "rebase-merge/keep_redundant_commits",
               "rebase-merge/drop_redundant_commits")


CLOCK = ("--reset-author-date", "--ignore-date", "--reset-author ")


def clocked(d):
    """Observe D without the commit names a date taken from the clock decides."""
    log = subprocess.run(["git", "log", "--format=%an <%ae>|%cn %ct|%s|%b|%T"], cwd=d,
                         capture_output=True).stdout
    # git and ngit may run in different seconds: a committer date of today is "now".
    log = re.sub(rb"(?m) (\d+)\|", lambda m: b" now|" if abs(time.time() - int(m[1])) < 300
                 else m[0], log)
    age = subprocess.run(["git", "log", "-1", "--format=%at"], cwd=d, capture_output=True).stdout
    out = observe(d)
    return {"log": log, "author date is now": abs(time.time() - int(age or 0)) < 300,
            "index": out["index"], "worktree": out["worktree"], "status": out["status"]}


def observe(d):
    out = snapshot(d)
    gitdir = os.path.join(d, ".git")
    for name in STATE_FILES:
        path = os.path.join(gitdir, name)
        if os.path.exists(path):
            with open(path, "rb") as f:
                out[name] = normalize(f.read(), d)
    for base, _dirs, files in os.walk(os.path.join(gitdir, "logs")):
        for name in files:
            path = os.path.join(base, name)
            with open(path, "rb") as f:
                out["log " + os.path.relpath(path, gitdir)] = f.read()
    out["operation"] = sorted(n for n in os.listdir(gitdir)
                              if n.startswith(("rebase", "sequencer")))
    return out


def one(tmp, seeds, editor, index, setup, script):
    results = []
    for tool in ("git", NGIT):
        d = os.path.join(tmp, "%d-%d" % (index, len(results)), "r")
        shutil.copytree(seeds[setup], d, symlinks=True)
        env = dict(ENV, TOOL=tool, GIT_EDITOR=editor)
        p = subprocess.run(["sh", "-c", PRELUDE + script], cwd=d, env=env,
                           stdin=subprocess.DEVNULL, capture_output=True, timeout=60)
        output = [normalize(p.stdout, d), normalize(p.stderr, d)]
        if any(word in script for word in CLOCK):
            seen = clocked(d)
            output = [re.sub(rb"\b[0-9a-f]{7,64}\b", b"HEX", text) for text in output]
        else:
            seen = observe(d)
        results.append(dict(seen, stdout=output[0], stderr=output[1]))
        shutil.rmtree(os.path.dirname(d))
    want, got = results
    return [k for k in sorted(set(want) | set(got)) if want.get(k) != got.get(k)], want, got


def main():
    words = sys.argv[1:]
    chosen = [(s, c) for s, c in TABLE if not words or any(w in s + " | " + c for w in words)]
    failed = 0
    with tempfile.TemporaryDirectory(prefix="option-table-") as tmp:
        editor = os.path.join(tmp, "editor")
        write(tmp, "editor", EDITOR)
        os.chmod(editor, 0o755)
        seeds = {}
        for name in {s for s, _ in chosen}:
            build, init = SETUPS[name]
            seeds[name] = os.path.join(tmp, "seed-" + name)
            os.mkdir(seeds[name])
            git(seeds[name], "init", "-q", "-b", "main", *init)
            build(seeds[name])
        with concurrent.futures.ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool:
            jobs = [pool.submit(one, tmp, seeds, editor, i, s, c) for i, (s, c) in enumerate(chosen)]
            for (setup, script), job in zip(chosen, jobs):
                keys, want, got = job.result()
                if not keys:
                    continue
                failed += 1
                print("FAIL %s | %s: %s" % (setup, script, " ".join(keys)))
                if words:
                    for key in keys[:3]:
                        print("  git  %s\n  ngit %s" % (str(want.get(key))[:400], str(got.get(key))[:400]))
    print("option-table: %d lines, %d passed, %d failed" % (len(chosen), len(chosen) - failed, failed))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
