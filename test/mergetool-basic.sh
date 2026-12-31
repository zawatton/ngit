#!/bin/sh
set -u
NGIT=${1:?ngit executable required}
GIT=$(command -v git)
cd "$(mktemp -d)" || exit 1
cat >standin <<'EOF'
#!/bin/sh
printf '%s\n' "$#"
printf resolved >"$4"
EOF
chmod +x standin
mkdir tool-bin
for program in araxis bcompare CodeCompare.exe DeltaWalker diffmerge diffuse ecmerge emacs ExamDiff.com guiffy gvim kdiff3 meld nvim opendiff p4merge smerge tkdiff TortoiseMerge.exe vim code WinMergeU.exe xxdiff; do
  cat >"tool-bin/$program" <<'EOF'
#!/bin/sh
printf 'argc=%s\n' "$#"
for argument do
  case "$argument" in
    -mergeoutput=*) printf '<-mergeoutput=MERGED>\n' ;;
    -merged=*) printf '<-merged=MERGED>\n' ;;
    --result=*) printf '<--result=MERGED>\n' ;;
    --to=*) printf '<--to=MERGED>\n' ;;
    -o:*) printf '<-o:MERGED>\n' ;;
    *)
      case "${argument##*/}" in
        *LOCAL_*) printf '<LOCAL>\n' ;;
        *BASE_*) printf '<BASE>\n' ;;
        *REMOTE_*) printf '<REMOTE>\n' ;;
        f) printf '<MERGED>\n' ;;
        *) printf '<%s>\n' "$argument" ;;
      esac ;;
  esac
done
EOF
  chmod +x "tool-bin/$program"
done
cp tool-bin/vim tool-bin/custom-vim
PATH="$PWD/tool-bin:$PATH"
export PATH
"$NGIT" mergetool --tool-help >ngit-help.out 2>ngit-help.err
ngit_status=$?
"$GIT" mergetool --tool-help >git-help.out 2>git-help.err
git_status=$?
cmp ngit-help.out git-help.out || exit 1
cmp ngit-help.err git-help.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
python3 /tmp/reap.py "$GIT" init -q
python3 /tmp/reap.py "$GIT" config user.name Test
python3 /tmp/reap.py "$GIT" config user.email test@example.invalid
printf base >f
python3 /tmp/reap.py "$GIT" add f
python3 /tmp/reap.py "$GIT" commit -qm base
python3 /tmp/reap.py "$GIT" checkout -qb side
printf side >f
python3 /tmp/reap.py "$GIT" commit -qam side
python3 /tmp/reap.py "$GIT" checkout -q master
printf main >f
python3 /tmp/reap.py "$GIT" commit -qam main
python3 /tmp/reap.py "$GIT" merge side >/dev/null 2>&1
merge_status=$?
test "$merge_status" -eq 1 || exit 1
for tool in bc bc3 bc4 diffmerge diffuse ecmerge emerge examdiff guiffy meld nvimdiff nvimdiff1 nvimdiff2 nvimdiff3 opendiff p4merge smerge tkdiff vimdiff vimdiff1 vimdiff2 vimdiff3 gvimdiff gvimdiff1 gvimdiff2 gvimdiff3 vscode winmerge xxdiff; do
  mkdir "ngit-$tool" "git-$tool"
  for directory in "ngit-$tool" "git-$tool"; do
    cp -R .git "$directory/.git"
    cp f "$directory/f"
    (cd "$directory" || exit 1
     python3 /tmp/reap.py "$GIT" config "mergetool.$tool.trustExitCode" true
     if test "$tool" = vimdiff; then
       python3 /tmp/reap.py "$GIT" config mergetool.vimdiff.path "$PWD/../tool-bin/custom-vim"
     fi)
  done
  (cd "ngit-$tool" && "$NGIT" mergetool -y --tool="$tool" >"../ngit-$tool.out" 2>"../ngit-$tool.err")
  ngit_status=$?
  (cd "git-$tool" && "$GIT" mergetool -y --tool="$tool" >"../git-$tool.out" 2>"../git-$tool.err")
  git_status=$?
  cmp "ngit-$tool.out" "git-$tool.out" || { echo "tool $tool stdout differs" >&2; exit 1; }
  cmp "ngit-$tool.err" "git-$tool.err" || { echo "tool $tool stderr differs" >&2; exit 1; }
  test "$ngit_status" -eq "$git_status" || { echo "tool $tool status differs" >&2; exit 1; }
done
mkdir ngit-repo git-repo
cp -R .git ngit-repo/.git
cp -R .git git-repo/.git
cp f ngit-repo/f
cp f git-repo/f
for directory in ngit-repo git-repo; do
  (cd "$directory" || exit 1
   python3 /tmp/reap.py "$GIT" config merge.tool probe
   command="$PWD/../standin \"\$LOCAL\" \"\$BASE\" \"\$REMOTE\" \"\$MERGED\""
   python3 /tmp/reap.py "$GIT" config mergetool.probe.cmd "$command"
   python3 /tmp/reap.py "$GIT" config mergetool.probe.trustExitCode true)
done
(cd ngit-repo && "$NGIT" mergetool -y --tool=probe >../ngit.out 2>../ngit.err)
ngit_status=$?
(cd git-repo && "$GIT" mergetool -y --tool=probe >../git.out 2>../git.err)
git_status=$?
cmp ngit.out git.out || exit 1
cmp ngit.err git.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
cmp ngit-repo/f git-repo/f || exit 1
cmp ngit-repo/f.orig git-repo/f.orig || exit 1
for temporary in ngit-repo/f_LOCAL_* ngit-repo/f_BASE_* ngit-repo/f_REMOTE_*; do
  test ! -e "$temporary" || exit 1
done
python3 /tmp/reap.py "$GIT" -C ngit-repo ls-files -s >ngit-index.out
python3 /tmp/reap.py "$GIT" -C git-repo ls-files -s >git-index.out
cmp ngit-index.out git-index.out || exit 1
mkdir ngit-prompt git-prompt
cp -R .git ngit-prompt/.git
cp -R .git git-prompt/.git
cp f ngit-prompt/f
cp f git-prompt/f
for directory in ngit-prompt git-prompt; do
  (cd "$directory" || exit 1
   python3 /tmp/reap.py "$GIT" config merge.tool probe
   command="true"
   python3 /tmp/reap.py "$GIT" config mergetool.probe.cmd "$command")
done
(cd ngit-prompt && printf 'n\n' | "$NGIT" mergetool >../ngit-prompt.out 2>../ngit-prompt.err)
ngit_status=$?
(cd git-prompt && printf 'n\n' | "$GIT" mergetool >../git-prompt.out 2>../git-prompt.err)
git_status=$?
cmp ngit-prompt.out git-prompt.out || exit 1
cmp ngit-prompt.err git-prompt.err || exit 1
test "$ngit_status" -eq "$git_status" || exit 1
check_deleted_conflict() {
  direction=$1
  answer=$2
  seed="$PWD/deleted-$direction"
  mkdir "$seed"
  (cd "$seed" || exit 1
   python3 /tmp/reap.py "$GIT" init -q -b main
   python3 /tmp/reap.py "$GIT" config user.name Test
   python3 /tmp/reap.py "$GIT" config user.email test@example.invalid
   printf base >f
   python3 /tmp/reap.py "$GIT" add f
   python3 /tmp/reap.py "$GIT" commit -qm base
   python3 /tmp/reap.py "$GIT" checkout -qb side
   printf side >f
   python3 /tmp/reap.py "$GIT" commit -qam side
   python3 /tmp/reap.py "$GIT" checkout -q main
   if test "$direction" = remote; then
     printf main >f
     python3 /tmp/reap.py "$GIT" commit -qam main
   else
     python3 /tmp/reap.py "$GIT" rm -q f
     python3 /tmp/reap.py "$GIT" commit -qm main
   fi
   python3 /tmp/reap.py "$GIT" merge side >/dev/null 2>&1 || :)
  for directory in ngit git; do
    mkdir "$seed/$directory"
    cp -R "$seed/.git" "$seed/$directory/.git"
    test ! -e "$seed/f" || cp "$seed/f" "$seed/$directory/f"
    (cd "$seed/$directory" || exit 1
     python3 /tmp/reap.py "$GIT" config merge.tool probe
     python3 /tmp/reap.py "$GIT" config mergetool.probe.cmd true
     python3 /tmp/reap.py "$GIT" config mergetool.probe.trustExitCode true)
  done
  (cd "$seed/ngit" && printf '%s\n' "$answer" | "$NGIT" mergetool -y --tool=probe >"$seed/ngit.out" 2>"$seed/ngit.err")
  nstatus=$?
  (cd "$seed/git" && printf '%s\n' "$answer" | "$GIT" mergetool -y --tool=probe >"$seed/git.out" 2>"$seed/git.err")
  gstatus=$?
  cmp "$seed/ngit.out" "$seed/git.out" || exit 1
  cmp "$seed/ngit.err" "$seed/git.err" || exit 1
  test "$nstatus" -eq "$gstatus" || exit 1
  python3 /tmp/reap.py "$GIT" -C "$seed/ngit" ls-files -s >"$seed/ngit.index"
  python3 /tmp/reap.py "$GIT" -C "$seed/git" ls-files -s >"$seed/git.index"
  cmp "$seed/ngit.index" "$seed/git.index" || exit 1
  if test -e "$seed/ngit/f"; then cmp "$seed/ngit/f" "$seed/git/f" || exit 1; else test ! -e "$seed/git/f" || exit 1; fi
}
check_deleted_conflict remote m
check_deleted_conflict local d
check_symlink_conflict() {
  answer=$1
  seed="$PWD/symlink-$answer"
  mkdir "$seed"
  (cd "$seed" || exit 1
   python3 /tmp/reap.py "$GIT" init -q -b main
   python3 /tmp/reap.py "$GIT" config user.name Test
   python3 /tmp/reap.py "$GIT" config user.email test@example.invalid
   ln -s base f
   python3 /tmp/reap.py "$GIT" add f
   python3 /tmp/reap.py "$GIT" commit -qm base
   python3 /tmp/reap.py "$GIT" checkout -qb side
   rm f; ln -s side f
   python3 /tmp/reap.py "$GIT" add f
   python3 /tmp/reap.py "$GIT" commit -qm side
   python3 /tmp/reap.py "$GIT" checkout -q main
   rm f; ln -s main f
   python3 /tmp/reap.py "$GIT" add f
   python3 /tmp/reap.py "$GIT" commit -qm main
   python3 /tmp/reap.py "$GIT" merge side >/dev/null 2>&1 || :)
  for directory in ngit git; do
    mkdir "$seed/$directory"
    cp -R "$seed/.git" "$seed/$directory/.git"
    cp -P "$seed/f" "$seed/$directory/f"
    (cd "$seed/$directory" || exit 1
     python3 /tmp/reap.py "$GIT" config merge.tool probe
     python3 /tmp/reap.py "$GIT" config mergetool.probe.cmd true
     python3 /tmp/reap.py "$GIT" config mergetool.probe.trustExitCode true)
  done
  (cd "$seed/ngit" && printf '%s\n' "$answer" | "$NGIT" mergetool -y --tool=probe >"$seed/ngit.out" 2>"$seed/ngit.err")
  nstatus=$?
  (cd "$seed/git" && printf '%s\n' "$answer" | "$GIT" mergetool -y --tool=probe >"$seed/git.out" 2>"$seed/git.err")
  gstatus=$?
  cmp "$seed/ngit.out" "$seed/git.out" || exit 1
  cmp "$seed/ngit.err" "$seed/git.err" || exit 1
  test "$nstatus" -eq "$gstatus" || exit 1
  test "$(readlink "$seed/ngit/f")" = "$(readlink "$seed/git/f")" || exit 1
  python3 /tmp/reap.py "$GIT" -C "$seed/ngit" ls-files -s >"$seed/ngit.index"
  python3 /tmp/reap.py "$GIT" -C "$seed/git" ls-files -s >"$seed/git.index"
  cmp "$seed/ngit.index" "$seed/git.index" || exit 1
}
check_symlink_conflict l
check_symlink_conflict r
printf 'mergetool basic: status=%s stdout=%s bytes stderr=%s bytes\n' \
  "$ngit_status" "$(wc -c <ngit.out)" "$(wc -c <ngit.err)"
