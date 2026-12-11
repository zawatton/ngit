#!/bin/sh
# diff must take paths without "--" as git's setup_revisions does.
# - The first argument that is no revision starts the paths: it and every
#   later argument must look like a pathspec or exist (verify_filename),
#   or diff dies: an option there must come first, a later argument is
#   no such path, and the first is a misspelt or unknown name.
# - Without "--", a revision (X, ^X, the X of X^!) that also names a path
#   is ambiguous (verify_non_filename); A..B and X^@ are not checked.
# A blob end (X:path) is not covered.
# - With "--", or with a leading "^", a non-revision is a bad revision.
# Runs from the top level and from subdirectories.
# Usage: sh test/diff-paths.sh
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
mkdir -p d/e
for n in 1 2; do
  echo $n > f; echo $n > g; echo $n > d/x; echo $n > d/e/y; echo $n > 'a..b'
  echo $n > side; echo $n > 'w*'
  git add -A && git commit -qm c$n || exit 1
  [ $n = 1 ] && git branch side
done
echo 3 > f; echo 3 > d/x; echo 3 > d/e/y; echo 3 > 'w*'; echo 3 > 'a..b'
echo s > g && git add g || exit 1
fail=0 pass=0
check() {
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ $gr = $nr ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL ($PWD) $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -4; diff "$out/ge" "$out/ne" | head -4
  fi
}
ulimit -v 8388608
for dir in . d d/e; do
  cd "$out/r/$dir" || exit 1
  for p in f 'f g' d . .. '../f' 'x' 'e' 'e/y' '*' 'd/*' '*.c' '\*' 'w\*' \
           ':!f' ':/d' ':/' ':(exclude)f' 'a..b' '../a..b' \
           'f nosuch' 'nosuch f' 'nosuch' 'f --stat' 'f main' 'f main~1' \
           'main:nosuch f' 'nosuch:f g' 'f -- g' '^nosuch f' \
           'side' '^side' 'side^!' 'side^@' 'side^-1' 'side..main' 'side...main' \
           'main~1 f' 'main~1 main d' 'main~1..main f' '^main~1 main f' \
           'main...main~1 f' 'main~1 -- f' 'nosuch..main f' 'side -- f'; do
    check diff $p
    check diff --name-status --cached $p
  done
done
echo "diff-paths: $pass passed, $fail failed"
[ $fail = 0 ]
