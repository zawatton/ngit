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
cmp ngit.out git.out || exit 1
cmp ngit.err git.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 1 || exit 1
"$NGIT" difftool --gui --no-prompt --no-index old.txt new.txt >ngit-gui.out 2>ngit-gui.err
ngit_status=$?
"$GIT" difftool --gui --no-prompt --no-index old.txt new.txt >git-gui.out 2>git-gui.err
git_status=$?
cmp ngit-gui.out git-gui.out || exit 1
cmp ngit-gui.err git-gui.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 1 || exit 1
printf 'y\n' | "$NGIT" difftool --no-index --tool=probe old.txt new.txt >ngit-yes.out 2>ngit-yes.err
ngit_status=$?
printf 'y\n' | "$GIT" difftool --no-index --tool=probe old.txt new.txt >git-yes.out 2>git-yes.err
git_status=$?
cmp ngit-yes.out git-yes.out || exit 1
cmp ngit-yes.err git-yes.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
printf 'n\n' | "$NGIT" difftool --no-index --tool=probe old.txt new.txt >ngit-no.out 2>ngit-no.err
ngit_status=$?
printf 'n\n' | "$GIT" difftool --no-index --tool=probe old.txt new.txt >git-no.out 2>git-no.err
git_status=$?
cmp ngit-no.out git-no.out || exit 1
cmp ngit-no.err git-no.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 1 || exit 1
"$GIT" config difftool.probe.cmd 'printf "tool\n"; exit 2'
"$NGIT" difftool --no-prompt --no-index --trust-exit-code --tool=probe old.txt new.txt >ngit-trust.out 2>ngit-trust.err
ngit_status=$?
"$GIT" difftool --no-prompt --no-index --trust-exit-code --tool=probe old.txt new.txt >git-trust.out 2>git-trust.err
git_status=$?
cmp ngit-trust.out git-trust.out || exit 1
cmp ngit-trust.err git-trust.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 128 || exit 1
printf base > tracked.txt
"$GIT" add tracked.txt
printf work > tracked.txt
"$NGIT" difftool --no-prompt --tool=probe >ngit-worktree.out 2>ngit-worktree.err
ngit_status=$?
"$GIT" difftool --no-prompt --tool=probe >git-worktree.out 2>git-worktree.err
git_status=$?
cmp ngit-worktree.out git-worktree.out || exit 1
cmp ngit-worktree.err git-worktree.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 0 || exit 1
"$GIT" config difftool.probe.cmd 'printf "LOCAL="; cat "$LOCAL"; printf "|REMOTE="; cat "$REMOTE"; printf "\n"'
printf one > rev.txt
"$GIT" add rev.txt
python3 /tmp/reap.py "$GIT" -c user.name=Test -c user.email=test@example.invalid commit -qm one
printf two > rev.txt
"$GIT" add rev.txt
python3 /tmp/reap.py "$GIT" -c user.name=Test -c user.email=test@example.invalid commit -qm two
"$NGIT" difftool --no-prompt --tool=probe HEAD~1 HEAD -- rev.txt >ngit-revs.out 2>ngit-revs.err
ngit_status=$?
"$GIT" difftool --no-prompt --tool=probe HEAD~1 HEAD -- rev.txt >git-revs.out 2>git-revs.err
git_status=$?
cmp ngit-revs.out git-revs.out || exit 1
cmp ngit-revs.err git-revs.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 0 || exit 1
printf 'difftool basic: status=%s stdout=%s bytes stderr=%s bytes\n' \
  "$ngit_status" "$(wc -c <ngit.out)" "$(wc -c <ngit.err)"
