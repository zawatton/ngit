#!/bin/sh
# rev-parse and diff must read X^!, X^@ and X^-N as git does, and
# rev-parse A..B and A...B (try_difference).
# - rev-parse (try_parent_shorthands) prints them at once, even under
#   --verify, which counts only ordinary revisions; --short implies
#   --verify.
# - diff takes X^-N and X^! as parent..X, and X^@ as the parents.
# - A bad N, or a missing parent, makes the argument an unknown name
#   ("ambiguous argument", with git's hint lines).
# - rev-parse A..B is B and ^A, A...B is B, A and ^ each merge base; an
#   empty side is HEAD.  Ranges print at once and are not counted by
#   --verify.  --abbrev-ref shortens ref names, prints nothing for other
#   names, and leaves merge bases as hex.  A non-commit side of A...B is
#   reported, then the argument is read as an ordinary name.
# Usage: sh test/rev-shorthand.sh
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
echo b >> f && git commit -qam two || exit 1
git checkout -q -b side
echo s > g && git add g && git commit -qm side || exit 1
git checkout -q main
echo c >> f && git commit -qam three || exit 1
git merge -q --no-ff -m merge side || exit 1
echo d >> f && git commit -qam four || exit 1
echo wt >> f
root_commit=$(git rev-list --max-parents=0 HEAD)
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
for r in HEAD~1^- HEAD~1^-1 HEAD~1^-2 HEAD~1^-3 HEAD~1^-0 HEAD~1^-x \
         HEAD~1^! HEAD~1^@ HEAD^- HEAD^! "$root_commit^@" "$root_commit^-" \
         "$root_commit^!" nosuch^- nosuch; do
  check rev-parse "$r"
done
check rev-parse HEAD HEAD~1^- HEAD
check rev-parse --short=10 HEAD~1^!
check rev-parse --verify HEAD~1^-
check rev-parse --verify HEAD HEAD~1^@
check rev-parse --verify HEAD
check rev-parse --verify HEAD HEAD
check rev-parse --verify nosuch
check rev-parse --verify -q nosuch
check rev-parse --short HEAD
check rev-parse --short HEAD HEAD
check rev-parse 1234567890123456789012345678901234567890
check rev-parse --verify 1234567890123456789012345678901234567890
check rev-parse --abbrev-ref HEAD
check rev-parse --verify --abbrev-ref HEAD
check rev-parse --short --abbrev-ref HEAD
check rev-parse --verify --abbrev-ref HEAD HEAD
for r in main^! main^@ main^- HEAD~1^! side^-; do
  check rev-parse --abbrev-ref "$r"
done
# A missing path keeps its own message.
check rev-parse HEAD:nosuch
check rev-parse --verify HEAD:nosuch
check diff HEAD:nosuch
for r in HEAD~1^- HEAD~1^-2 HEAD~1^-3 HEAD~1^-0 HEAD^- HEAD^! HEAD^@ \
         "$root_commit^!" "$root_commit^-" nosuch^- nosuch; do
  check diff --stat "$r"
done
check diff HEAD~1^-2 -- g
check diff --name-status HEAD~1^@
git tag -a -m t v1 HEAD~1 || exit 1
for r in main..side main...side side...main ..side side.. side... ...side \
         ... v1..side v1...side v1...v1 main..side^ HEAD^{tree}..side \
         HEAD^{tree}...side side^{tree}...HEAD^{tree} main:f..side \
         main:f...side main..nosuch nosuch..main ^main..side main....side \
         a..b..c HEAD~1^!..side \
         1234567890123456789012345678901234567890..HEAD \
         1234567890123456789012345678901234567890...HEAD \
         HEAD...1234567890123456789012345678901234567890; do
  check rev-parse "$r"
done
check rev-parse HEAD main..side HEAD
check rev-parse --verify HEAD main..side
check rev-parse --verify main..side
check rev-parse --verify -q main..side
check rev-parse --verify v1^{tree}...side
check rev-parse --short main..side
check rev-parse --short=12 main...side
for r in main..side main...side HEAD..side HEAD~1...side v1..side \
         main^{tree}..side HEAD~1 v1 nosuch main:nosuch; do
  check rev-parse --abbrev-ref "$r"
done
check rev-parse --abbrev-ref HEAD HEAD~1 side
check rev-parse --verify --abbrev-ref main..side
check rev-parse --verify --abbrev-ref HEAD~1
check rev-parse --verify --abbrev-ref nosuch
check rev-parse --verify -q --abbrev-ref nosuch
check rev-parse --short --abbrev-ref main...side
git checkout -q --detach HEAD || exit 1
check rev-parse --abbrev-ref HEAD..side
check rev-parse --abbrev-ref HEAD
git checkout -q main || exit 1
# Criss-cross merges: A...B has two merge bases, newest first.
git stash -q || exit 1
git checkout -q -b x1 "$root_commit" && echo 1 > x && git add x &&
  GIT_COMMITTER_DATE="1700000100 +0000" git commit -qm x1 || exit 1
git checkout -q -b x2 "$root_commit" && echo 2 > y && git add y &&
  GIT_COMMITTER_DATE="1700000200 +0000" git commit -qm x2 || exit 1
GIT_COMMITTER_DATE="1700000300 +0000" git merge -q -m m2 x1 || exit 1
git checkout -q x1 &&
  GIT_COMMITTER_DATE="1700000400 +0000" git merge -q -m m1 x2~1 || exit 1
check rev-parse x1...x2
check rev-parse x2...x1
check rev-parse --short x1...x2
git checkout -q main || exit 1
echo "rev-shorthand: $pass passed, $fail failed"
[ $fail = 0 ]
