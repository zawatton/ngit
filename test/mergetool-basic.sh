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
exit 0
EOF
  chmod +x "tool-bin/$program"
done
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
printf 'mergetool basic: status=%s stdout=%s bytes stderr=%s bytes\n' \
  "$ngit_status" "$(wc -c <ngit.out)" "$(wc -c <ngit.err)"
