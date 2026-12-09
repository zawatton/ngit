#!/bin/sh
# Git falls back to the index for a .gitattributes file missing from the
# work tree only in commands that load the index (diff against the index
# or work tree, check-attr).  log, show, format-patch and diff between
# two commits do not, so a staged-only `*.txt binary' must not make
# their patches binary.
# Each command runs with the attribute file present and then deleted.
# Usage: sh test/diff-attr-index.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"

git init -q -b main "$out/r" && cd "$out/r" || exit 1
mkdir d
echo '*.txt binary' > d/.gitattributes
echo a > d/a.txt
git add . && git commit -qm 1 || exit 1
echo b >> d/a.txt && git commit -qam 2 || exit 1
echo c >> d/a.txt && git add d/a.txt && echo e >> d/a.txt

pass=0 fail=0
for state in present deleted; do
  [ $state = deleted ] && rm d/.gitattributes
  for args in "show --format=" "log -p -1 --format=" "diff HEAD~1 HEAD" \
      "diff HEAD~1..HEAD" "diff --numstat HEAD~1 HEAD" "show --numstat --format=" \
      "log --stat -1 --format=" "format-patch -1 --stdout" "diff HEAD~1" "diff" "diff --cached" \
      "diff --cached HEAD~1" "check-attr diff -- d/a.txt"; do
    # shellcheck disable=SC2086
    git $args > "$out/g" 2>&1; gs=$?
    # shellcheck disable=SC2086
    "$ngit" $args > "$out/n" 2>&1; ns=$?
    if [ $gs = $ns ] && cmp -s "$out/g" "$out/n"; then
      pass=$((pass + 1))
    else
      fail=$((fail + 1)); echo "FAIL ($state): $args"
      diff "$out/g" "$out/n" | head -6
    fi
  done
done
# Negative control: the deleted-file case must really differ between the
# two kinds of command, or the test would not see a regression.
if git show --format= | grep -q Binary || ! git diff --cached | grep -q Binary; then
  fail=$((fail + 1)); echo "FAIL: control (git's fallback behaviour changed)"
fi
echo "diff-attr-index: $pass passed, $fail failed"
[ $fail = 0 ]
