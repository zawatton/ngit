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
"$NGIT" difftool -y --no-index --tool=probe old.txt new.txt >ngit.out 2>ngit.err
ngit_status=$?
"$GIT" difftool -y --no-index --tool=probe old.txt new.txt >git.out 2>git.err
git_status=$?
cmp ngit.out git.out || exit 1
cmp ngit.err git.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 1 || exit 1
"$NGIT" difftool --no-tool-help -y --no-index --tool=probe old.txt new.txt >ngit-no-help.out 2>ngit-no-help.err
ngit_status=$?
"$GIT" difftool --no-tool-help -y --no-index --tool=probe old.txt new.txt >git-no-help.out 2>git-no-help.err
git_status=$?
cmp ngit-no-help.out git-no-help.out || exit 1
cmp ngit-no-help.err git-no-help.err || exit 1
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
"$NGIT" difftool --no-index --no-prompt --tool=probe -- missing.txt old.txt >ngit-missing.out 2>ngit-missing.err
ngit_status=$?
"$GIT" difftool --no-index --no-prompt --tool=probe -- missing.txt old.txt >git-missing.out 2>git-missing.err
git_status=$?
cmp ngit-missing.out git-missing.out || exit 1
cmp ngit-missing.err git-missing.err || exit 1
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
mkdir standin-bin
cat >standin-bin/standin <<'EOF'
#!/bin/sh
printf '%s' "$#"
for argument do printf ' <%s>' "${argument##*/}"; done
printf '\n'
EOF
chmod +x standin-bin/standin
"$GIT" config difftool.meld.path "$PWD/standin-bin/standin"
"$NGIT" difftool --no-prompt --tool=meld >ngit-builtin.out 2>ngit-builtin.err
ngit_status=$?
"$GIT" difftool --no-prompt --tool=meld >git-builtin.out 2>git-builtin.err
git_status=$?
cmp ngit-builtin.out git-builtin.out || exit 1
cmp ngit-builtin.err git-builtin.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 0 || exit 1
cat >extcmd-standin <<'EOF'
#!/bin/sh
printf '%s' "$#"
for argument do printf ' <%s>' "${argument##*/}"; done
printf '\n'
EOF
chmod +x extcmd-standin
"$NGIT" difftool --no-index -y --extcmd "$PWD/extcmd-standin" old.txt new.txt >ngit-extcmd-noindex.out 2>ngit-extcmd-noindex.err
ngit_status=$?
"$GIT" difftool --no-index -y --extcmd "$PWD/extcmd-standin" old.txt new.txt >git-extcmd-noindex.out 2>git-extcmd-noindex.err
git_status=$?
cmp ngit-extcmd-noindex.out git-extcmd-noindex.out || exit 1
cmp ngit-extcmd-noindex.err git-extcmd-noindex.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 1 || exit 1
"$NGIT" difftool -y --extcmd "$PWD/extcmd-standin" >ngit-extcmd-worktree.out 2>ngit-extcmd-worktree.err
ngit_status=$?
"$GIT" difftool -y --extcmd "$PWD/extcmd-standin" >git-extcmd-worktree.out 2>git-extcmd-worktree.err
git_status=$?
cmp ngit-extcmd-worktree.out git-extcmd-worktree.out || exit 1
cmp ngit-extcmd-worktree.err git-extcmd-worktree.err || exit 1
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
mkdir dir-ngit dir-git
for directory in dir-ngit dir-git; do
  (cd "$directory" || exit 1
   "$GIT" init -q
   printf base > f
   "$GIT" add f
   "$GIT" config diff.tool probe
   "$GIT" config difftool.probe.cmd 'if [ -L "$REMOTE/f" ]; then printf LINK:; else printf COPY:; fi; printf "L="; cat "$LOCAL/f"; printf "|R="; cat "$REMOTE/f"; printf "\n"; printf edited > "$REMOTE/f"')
done
cp dir-ngit/.git/index dir-git/.git/index
printf work > dir-ngit/f
printf work > dir-git/f
(cd dir-ngit && "$NGIT" difftool --dir-diff --no-symlinks --no-prompt --tool=probe >../ngit-dir.out 2>../ngit-dir.err)
ngit_status=$?
(cd dir-git && "$GIT" difftool --dir-diff --no-symlinks --no-prompt --tool=probe >../git-dir.out 2>../git-dir.err)
git_status=$?
cmp ngit-dir.out git-dir.out || exit 1
cmp ngit-dir.err git-dir.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 0 || exit 1
test "$(cat dir-ngit/f)" = edited || exit 1
test "$(cat dir-git/f)" = edited || exit 1
(cd dir-ngit && "$NGIT" difftool --dir-diff --symlinks --no-prompt --tool=probe >../ngit-link.out 2>../ngit-link.err)
ngit_status=$?
(cd dir-git && "$GIT" difftool --dir-diff --symlinks --no-prompt --tool=probe >../git-link.out 2>../git-link.err)
git_status=$?
cmp ngit-link.out git-link.out || exit 1
cmp ngit-link.err git-link.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 0 || exit 1
cat >dir-extcmd-standin <<'EOF'
#!/bin/sh
printf '%s\n' "$#"
EOF
chmod +x dir-extcmd-standin
(cd dir-ngit && "$NGIT" difftool --dir-diff --no-prompt --extcmd="$PWD/../dir-extcmd-standin" >../ngit-dir-extcmd.out 2>../ngit-dir-extcmd.err)
ngit_status=$?
(cd dir-git && "$GIT" difftool --dir-diff --no-prompt --extcmd="$PWD/../dir-extcmd-standin" >../git-dir-extcmd.out 2>../git-dir-extcmd.err)
git_status=$?
cmp ngit-dir-extcmd.out git-dir-extcmd.out || exit 1
cmp ngit-dir-extcmd.err git-dir-extcmd.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
test "$ngit_status" -eq 0 || exit 1
printf 'difftool basic: status=%s stdout=%s bytes stderr=%s bytes\n' \
  "$ngit_status" "$(wc -c <ngit.out)" "$(wc -c <ngit.err)"
