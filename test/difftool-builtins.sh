#!/bin/sh
set -u
NGIT=${1:?ngit executable required}
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
mkdir standins
for program in araxis bcompare CodeCompare DeltaWalker diffmerge diffuse ecmerge emacs ExamDiff.com guiffy gvim kdiff3 kompare meld nvim opendiff p4merge smerge tkdiff vim code WinMergeU.exe xxdiff; do
  cat >"standins/$program" <<'EOF'
#!/bin/sh
printf '%s' "${0##*/}"
for argument do printf ' <%s>' "${argument##*/}"; done
printf '\n'
EOF
  chmod +x "standins/$program"
done
PATH="$PWD/standins:$PATH"
export PATH
printf left >left
printf right >right
"$NGIT" difftool --tool-help >ngit-help.out 2>ngit-help.err
ngit_status=$?
"$GIT" difftool --tool-help >git-help.out 2>git-help.err
git_status=$?
cmp ngit-help.out git-help.out || exit 1
cmp ngit-help.err git-help.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
for tool in bc bc3 bc4 codecompare diffuse ecmerge emerge examdiff guiffy gvimdiff kompare meld nvimdiff opendiff p4merge smerge tkdiff vimdiff vscode winmerge xxdiff; do
  "$NGIT" difftool --no-index --no-prompt --tool "$tool" left right >ngit.out 2>ngit.err
  ngit_status=$?
  "$GIT" difftool --no-index --no-prompt --tool "$tool" left right >git.out 2>git.err
  git_status=$?
  cmp ngit.out git.out || { echo "tool $tool stdout differs" >&2; exit 1; }
  cmp ngit.err git.err || { echo "tool $tool stderr differs" >&2; exit 1; }
  test "$ngit_status" -eq "$git_status" || { echo "tool $tool status differs" >&2; exit 1; }
done
printf 'difftool builtins: tool-help plus 21 stand-ins passed\n'
