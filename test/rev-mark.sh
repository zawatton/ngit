#!/bin/sh
# Revision names with @{-N} and X@{upstream} must resolve as git does
# (interpret_branch_name).
# - @{-N} is the Nth "checkout: moving from X to Y" in HEAD's reflog,
#   newest first, giving X (a branch, or an object name after a detached
#   HEAD); too few checkouts make an unknown name.
# - X@{u} / X@{upstream} (any case; X empty or HEAD for the current
#   branch) is the remote-tracking ref of branch.X.merge, or branch.X.merge
#   itself for remote ".".  git dies with "no upstream configured", "no
#   such branch", "HEAD does not point to a branch" or "not stored as a
#   remote-tracking branch"; rev-parse -q turns these into an unknown name,
#   except inside a range.
# - rev-parse --abbrev-ref prints the short upstream or prior branch, and
#   nothing for an object name or a name with a suffix.
# - Other commands: checkout/switch @{-N} attach to that branch, merge
#   titles @{-N} and X@{u} by the branch they name, a start point X@{u}
#   sets up tracking, and log/diff/cat-file/X^! report upstream errors.
# Usage: sh test/rev-mark.sh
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
git init -q -b main "$out/up" && cd "$out/up" || exit 1
echo a > f && git add f && git commit -qm a && echo b >> f && git commit -qam b || exit 1
git clone -q "$out/up" "$out/r" && cd "$out/r" || exit 1
echo c >> f && git commit -qam c || exit 1
# The upstream moves on, so merging @{u} makes a merge commit.
(cd "$out/up" && echo u > u && git add u && git commit -qm u) && git fetch -q || exit 1
git checkout -q -b side HEAD~1 && echo s > g && git add g && git commit -qm s || exit 1
git checkout -q main && git checkout -q -b loc && git checkout -q main || exit 1
git checkout -q --detach HEAD~1 && git checkout -q main || exit 1
git branch -q nou
git branch -q dot && git config branch.dot.remote . && git config branch.dot.merge refs/heads/side
git branch -q gone && git config branch.gone.remote origin && git config branch.gone.merge refs/heads/nosuch
git branch -q nor && git config branch.nor.remote nope && git config branch.nor.merge refs/heads/main
git config branch.half.merge refs/heads/main && git branch -q half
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
for r in @{-1} @{-2} @{-3} @{-4} @{-5} @{-6} @{-0} @{-x} @{-1}~1 \
         @{-2}^{tree} @{-3}:f @{u} @{U} @{upstream} @{UpStream} @{u}~1 \
         main@{u} HEAD@{u} side@{u} nou@{u} dot@{u} gone@{u} nor@{u} \
         half@{u} nosuch@{u} @{-1}@{u} @{-2}@{u} @{-3}@{u} @{u}@{u} \
         main@{-1} @{u}..HEAD HEAD...@{u} nosuch@{u}..HEAD @{-3}..@{-2}; do
  check rev-parse "$r"
  check rev-parse --abbrev-ref "$r"
done
for o in "--verify" "--verify -q" "-q" "--short"; do
  for r in @{-2} @{-9} @{u} nosuch@{u} side@{u} gone@{u} nosuch@{u}..HEAD; do
    # shellcheck disable=SC2086
    check rev-parse $o "$r"
  done
done
check log --oneline @{u}..
check log --oneline ..@{-3}
check diff --stat @{u}
for c in "log side@{u}" "log nosuch@{u}" "diff side@{u}" "diff nosuch@{u}" \
         "cat-file -t side@{u}" "cat-file -e side@{u}" "show @{-9}" \
         "rev-parse @{u}^!" "rev-parse @{-2}^-" "rev-parse -q side@{u}^!"; do
  # shellcheck disable=SC2086
  check $c
done
# State-changing commands run in two copies; the result is compared too.
checkw() {
  for t in git ngit; do
    rm -rf "$out/w-$t"; cp -a "$out/r" "$out/w-$t"
    if [ $t = git ]; then (cd "$out/w-$t" && git "$@") > "$out/o-$t" 2> "$out/e-$t"
    else (cd "$out/w-$t" && "$ngit" "$@") > "$out/o-$t" 2> "$out/e-$t"; fi
    echo "rc=$?" >> "$out/o-$t"
    (cd "$out/w-$t" && { git symbolic-ref -q HEAD || echo detached; git log -1 --format='%H %s'
      git config --get-regexp '^branch\.'; git reflog -2 --format=%gs; git diff; }) >> "$out/o-$t" 2>&1
  done
  if cmp -s "$out/o-git" "$out/o-ngit" && cmp -s "$out/e-git" "$out/e-ngit"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $*"
    diff "$out/o-git" "$out/o-ngit" | head -4; diff "$out/e-git" "$out/e-ngit" | head -4
  fi
}
checkw checkout @{-1}
checkw checkout @{-2}
checkw checkout @{u}
checkw switch @{-1}
checkw switch @{-9}
checkw merge --no-edit @{-1}
checkw merge --no-edit @{u}
checkw merge --no-edit --log @{-3}
checkw merge --no-edit side@{u}
checkw merge --no-edit dot@{u}
checkw branch new @{u}
checkw branch -u @{u}
checkw checkout -q -b new @{u}
checkw reset -q @{u}
git checkout -q --detach || exit 1
check rev-parse @{u}
check rev-parse --abbrev-ref @{u}
check rev-parse -q @{u}
check rev-parse main@{u}
echo "rev-mark: $pass passed, $fail failed"
[ $fail = 0 ]
