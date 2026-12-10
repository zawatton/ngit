#!/bin/sh
# format-patch must pick the commits git picks: merges are skipped
# (max_parents = 1), side branches are walked, not only first parents,
# the walk is in commit-date order (not topological), -N keeps the newest
# N, and "format-patch X" means X..HEAD only without -N, when X puts a
# single object in pending; bad revisions and an unborn HEAD fail as in git.
# Usage: sh test/format-patch-select.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
git init -q -b main "$out/r" && cd "$out/r" || exit 1
# Commit dates are set out of order so that date order and topological
# order disagree.
ci() {
  echo "$1" >> "$2" && git add "$2" &&
  GIT_AUTHOR_DATE="$3 +0000" GIT_COMMITTER_DATE="$3 +0000" git commit -qm "$1" || exit 1
}
mg() {
  GIT_AUTHOR_DATE="$2 +0000" GIT_COMMITTER_DATE="$2 +0000" git merge -q --no-ff -m "merge $1" "$1" || exit 1
}
ci base f 1700000000
ci m1 f 1700000100
git checkout -q -b side
ci s1 g 1700000050
ci s2 g 1700000400
git checkout -q main
ci m2 f 1700000300
mg side 1700000500
ci m3 f 1700000200
git checkout -q -b side2 HEAD~1
ci t1 h 1700000600
git checkout -q main
ci m4 f 1700000700
mg side2 1700000800
ci m5 f 1700000900
git tag mid HEAD~3
fail=0 pass=0
check() {
  git format-patch --stdout "$@" > "$out/git" 2>&1; echo "rc=$?" >> "$out/git"
  "$ngit" format-patch --stdout "$@" > "$out/ngit" 2>&1; echo "rc=$?" >> "$out/ngit"
  if cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL format-patch $*"
    diff "$out/git" "$out/ngit" | grep '^[<>] Subject' | head -6
  fi
}
ulimit -v 8388608
for n in 1 2 3 4 5 6 8 20; do check -$n; done
check -3 mid
check -5 side
check -2 mid~1..main
check -4 main~4..main
check mid
check side
check main~5..main
check mid..side2
# One pending object is X..HEAD: a root X^! or ^X too; X^! with a parent
# is walked as is.  Errors name the revision as given.
check "$(git rev-list --max-parents=0 HEAD)^!"
check mid^!
check ^mid
check nosuch
check -1 nosuch
check nosuch..main
check nosuch^!
git init -q -b main "$out/empty"
cd "$out/empty" || exit 1
check -1
echo "format-patch-select: $pass passed, $fail failed"
[ $fail = 0 ]
