#!/bin/sh
# log computes the diffs of a batch of commits in forked workers, a few
# consecutive commits each (ngit--log-precompute).  Its output must be
# byte-identical to git and to a serial run over a history of 70 commits
# with a root commit, a merge, renames, deletions and files edited in
# consecutive commits, in every diff format log offers and with the
# options that keep the computation in order (--graph, --boundary,
# --follow, --reverse, merge diffs).  A missing commit, tree or blob
# object fails as in a serial run.
# Usage: sh test/log-parallel.sh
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
seq 1 3000 > big.txt
i=0
while [ $i -lt 6 ]; do seq 1 $((i * 30 + 10)) > "f$i.txt"; i=$((i + 1)); done
GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000" \
  git add . && git commit -qm root || exit 1
n=1
while [ $n -le 70 ]; do
  sed -i "s/^$((n * 7))\$/edit $n/" big.txt
  echo "line $n" >> "f$((n % 6)).txt"
  [ $((n % 9)) = 0 ] && seq 1 $n > "new$n.txt"
  [ $n = 30 ] && git mv f5.txt renamed.txt
  [ $n = 40 ] && git rm -qf new9.txt
  [ -f renamed.txt ] && echo "r $n" >> renamed.txt
  git add -A
  export GIT_AUTHOR_DATE="$((1700000000 + n * 60)) +0000"
  export GIT_COMMITTER_DATE="$GIT_AUTHOR_DATE"
  git commit -qm "c$n" || exit 1
  if [ $n = 50 ]; then
    git checkout -qb side HEAD~3 && echo side > side.txt && git add -A &&
      git commit -qm side && git checkout -q main &&
      git merge -q --no-edit side || exit 1
  fi
  n=$((n + 1))
done

pass=0 fail=0 ran=0
for args in "log -p" "log --stat" "log -p --stat" "log --numstat --shortstat" "log --oneline --stat" \
    "log -p -M --summary" "log -p -m" "log --cc -p" "log -p --first-parent" "log --stat -- big.txt" \
    "log -p -20" "log --graph --stat" "log --boundary --stat HEAD~10..HEAD" "log --reverse --stat" \
    "log --follow -p -- renamed.txt" "log --name-status -p -10"; do
  # shellcheck disable=SC2086
  git $args > "$out/g" 2>&1; gs=$?
  for mode in force auto 0; do
    rm -f "$out/log"
    # shellcheck disable=SC2086
    NGIT_DIFF_PARALLEL=$mode NGIT_DIFF_PARALLEL_LOG="$out/log" "$ngit" $args > "$out/n" 2>&1; ns=$?
    if [ $gs = $ns ] && cmp -s "$out/g" "$out/n"; then
      pass=$((pass + 1))
    else
      fail=$((fail + 1)); echo "FAIL ($mode): $args"; diff "$out/g" "$out/n" | head -6
    fi
    if grep -q '^fallback' "$out/log" 2>/dev/null; then
      fail=$((fail + 1)); echo "FAIL: workers fell back to serial ($mode): $args"
    fi
    [ $mode = force ] && grep -q '^ok' "$out/log" 2>/dev/null && ran=$((ran + 1))
  done
done
# A missing object 20 commits back (walked and diffed ahead of time) must
# fail where a serial run does: same output before it, message and exit.
for kind in commit tree blob; do
  rm -rf "$out/b" && cp -r "$out/r" "$out/b" || exit 1
  case $kind in
    commit) id=$(git rev-parse HEAD~20) ;;
    tree) id=$(git rev-parse 'HEAD~20^{tree}') ;;
    blob) id=$(git rev-parse HEAD~20:big.txt) ;;
  esac
  rm -f "$out/b/.git/objects/$(echo "$id" | cut -c1-2)/$(echo "$id" | cut -c3-)"
  for args in "log -p" "log --stat"; do
    # shellcheck disable=SC2086
    (cd "$out/b" && NGIT_DIFF_PARALLEL=0 "$ngit" $args > "$out/s.out" 2> "$out/s.err"); ss=$?
    for mode in force auto; do
      # shellcheck disable=SC2086
      (cd "$out/b" && NGIT_DIFF_PARALLEL=$mode "$ngit" $args > "$out/p.out" 2> "$out/p.err"); ps=$?
      if [ $ss != 0 ] && [ $ss = $ps ] && cmp -s "$out/s.out" "$out/p.out" && cmp -s "$out/s.err" "$out/p.err"; then
        pass=$((pass + 1))
      else
        fail=$((fail + 1)); echo "FAIL missing $kind ($mode): $args: status $ss/$ps"
        diff "$out/s.err" "$out/p.err" | head -4
      fi
    done
  done
done
# Commit batches ran in workers for the plain formats at least.
if [ $ran -lt 10 ]; then
  fail=$((fail + 1)); echo "FAIL: workers ran for only $ran commands"
fi
echo "log-parallel: $pass passed, $fail failed"
[ $fail = 0 ]
