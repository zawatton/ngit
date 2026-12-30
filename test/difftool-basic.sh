#!/bin/sh
set -u
NGIT=${1:?ngit executable required}
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
"$GIT" init -q
printf old > old.txt
printf new > new.txt
"$GIT" config diff.tool probe
"$GIT" config difftool.probe.cmd 'printf "LOCAL="; cat "$LOCAL"; printf "|REMOTE="; cat "$REMOTE"; printf "\n"'
"$GIT" config diff.guitool probe-gui
"$GIT" config difftool.probe-gui.cmd 'printf "GUI:LOCAL="; cat "$LOCAL"; printf "|REMOTE="; cat "$REMOTE"; printf "\n"'
"$NGIT" difftool --no-prompt --no-index --tool=probe old.txt new.txt >ngit.out 2>ngit.err
ngit_status=$?
"$GIT" difftool --no-prompt --no-index --tool=probe old.txt new.txt >git.out 2>git.err
git_status=$?
cmp ngit.out git.out
cmp ngit.err git.err
test "$ngit_status" -eq "$git_status"
test "$ngit_status" -eq 1
"$NGIT" difftool --gui --no-prompt --no-index old.txt new.txt >ngit-gui.out 2>ngit-gui.err
ngit_status=$?
"$GIT" difftool --gui --no-prompt --no-index old.txt new.txt >git-gui.out 2>git-gui.err
git_status=$?
cmp ngit-gui.out git-gui.out
cmp ngit-gui.err git-gui.err
test "$ngit_status" -eq "$git_status"
test "$ngit_status" -eq 1
printf base > tracked.txt
"$GIT" add tracked.txt
printf work > tracked.txt
"$NGIT" difftool --no-prompt --tool=probe >ngit-worktree.out 2>ngit-worktree.err
ngit_status=$?
"$GIT" difftool --no-prompt --tool=probe >git-worktree.out 2>git-worktree.err
git_status=$?
cmp ngit-worktree.out git-worktree.out
cmp ngit-worktree.err git-worktree.err
test "$ngit_status" -eq "$git_status"
test "$ngit_status" -eq 0
printf 'difftool basic: status=%s stdout=%s bytes stderr=%s bytes\n' \
  "$ngit_status" "$(wc -c <ngit.out)" "$(wc -c <ngit.err)"
