#!/bin/sh
# diff must read ^X, X^!, X^-N and X^@ ends as git does (revision.c,
# builtin/diff.c).
# - One end diffs it against the work tree (or the index with --cached),
#   excluded or not.  Two ends diff the first to the second, swapped
#   when the second is excluded; a leading "^" on X^! or X^-N flips
#   which ends are excluded.
# - A range, A..B or A...B, with any other revision is usage, as is
#   --cached with two ends (after A...B's merge base is checked).
# Three or more ends (a combined diff) and blob ends are not covered.
# Usage: sh test/diff-exclude.sh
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
for a in '^main~1' ^side ^tagged '^side^{tree}' ^HEAD '^main^!' '^main^-1' \
         '^main^@' '^x1^@' ^ ^^main '^main~1..main' 'main..^side' \
         '^HEAD:nosuch' '^HEAD@{99999}' '^main~99' '^main@{99999}'; do
  check diff "$a"
  check diff --stat "$a"
  check diff --cached --name-status "$a"
done
for p in 'main~1 main' 'side main' 'main side' 'x1 x2' 'main~1^{tree} main'; do
  set -- $p
  check diff "^$1" "$2"
  check diff "$2" "^$1"
  check diff --stat "^$1" "^$2"
  check diff --name-status "$1" "^$2"
  check diff "^$1" "$2" -- f
  check diff --cached "^$1" "$2"
done
for p in "^x1 x2^@" "x2^@ ^x1" "^lone main" "^main~1 main^@" "x1^@ ^side"; do
  check diff --name-status $p
done
# A range stands alone.
for p in "main..side x1" "x1 main..side" "main..side ^x1" "^x1 main..side" \
         "main..side x1^!" "main..side x1..x2" "main..side main..side" \
         "main...side ^x1" "^x1 x1...x2" "main..side lone^@" "--cached main..side" \
         "--cached main...lone" "--cached x1...x2" "--cached main...side"; do
  check diff $p
done
echo "diff-exclude: $pass passed, $fail failed"
[ $fail = 0 ]
