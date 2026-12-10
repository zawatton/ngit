#!/bin/sh
# diff must read A..B and A...B as git does (revision.c handle_dotdot,
# builtin/diff.c symdiff_prepare).
# - A..B diffs A to B; A...B diffs the merge base to B.  An empty side is
#   HEAD; ".." alone is no range.
# - Several merge bases: a warning names the first, which is used.  No
#   merge base dies.  A side that is no commit is reported and the
#   expression is invalid; an unknown side makes the argument unknown.
# - An unknown name is a bad revision when "--" is given or it starts
#   with "^".
# - A...B with another revision, a second A...B or --cached is usage.
# Usage: sh test/diff-symmetric.sh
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
echo a > f && git add f && git commit -qm root || exit 1
git branch side
echo b >> f && git commit -qam two || exit 1
git checkout -q side
echo s > g && git add g && git commit -qm side || exit 1
git checkout -q main
# A criss-cross pair, x1 and x2, has two merge bases.
git checkout -q -b x1 main && git checkout -q -b x2 side || exit 1
git checkout -q x1 && git merge -q --no-edit -m m1 side || exit 1
git checkout -q x2 && git merge -q --no-edit -m m2 main || exit 1
git checkout -q x1 && echo x1 > h && git add h && git commit -qm x1c || exit 1
git checkout -q x2 && echo x2 > i && git add i && git commit -qm x2c || exit 1
git checkout -q --orphan lone && git rm -qrf . && echo l > l && git add l &&
  git commit -qm lone || exit 1
git checkout -q main
git tag -a -m t tagged side
echo wt >> f
fail=0 pass=0
check() {
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ $gr = $nr ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -4; diff "$out/ge" "$out/ne" | head -4
  fi
}
ulimit -v 8388608
for a in main...side side...main ...side side... ... main..side side..main \
         ..side side.. x1...x2 x2...x1 x1..x2 main...lone ...lone \
         nosuch...main main...nosuch nosuch..main main..nosuch \
         'main^{tree}...side' 'main...side^{tree}' 'main^{tree}...side^{tree}' \
         'main^{tree}..side^{tree}' main...tagged tagged...main \
         'side...main~1' 'HEAD~1...side' 'main@{0}...side'; do
  check diff "$a"
  check diff --stat "$a"
  check diff --name-status "$a" -- g
done
check diff main...side main
check diff main side...main
check diff main...side side...main
check diff --cached main...side
check diff main...side -- f
check diff --stat x1...x2 -- h i
# Unknown names: "bad revision" with "--" or a leading "^".
for a in nosuch ^nosuch ^nosuch~1 HEAD:nosuch; do
  check diff "$a"
  check diff "$a" -- f
done
echo "diff-symmetric: $pass passed, $fail failed"
[ $fail = 0 ]
