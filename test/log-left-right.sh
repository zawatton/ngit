#!/bin/sh
# Exact Git 2.47.3 comparisons for symmetric-range cherry and side output.
set -eu
ulimit -v 8388608
: "${TMPDIR:?set TMPDIR to a writable directory}"
tmp_root=$(CDPATH= cd -- "$TMPDIR" && pwd)
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
if git -C "$tmp_root" rev-parse --git-dir >/dev/null 2>&1; then
  echo 'TMPDIR must be outside the repository' >&2
  exit 2
fi
out=$(mktemp -d "$tmp_root/ngit-left-right.XXXXXX")
repo=$out/repo
keep=${NGIT_TEST_KEEP_OUTPUT:-0}
cleanup() {
  if [ "$keep" = 1 ]; then
    printf 'retained output: %s\n' "$out"
  else
    rm -rf "$out"
  fi
}
trap cleanup EXIT HUP INT TERM
mkdir -p "$repo"
TMPDIR=$tmp_root sh "$root/tools/build-elc.sh"
export GIT_CONFIG_NOSYSTEM=1
export LC_ALL=C GIT_CONFIG_GLOBAL=/dev/null
export GIT_AUTHOR_NAME='Log Fixture' GIT_AUTHOR_EMAIL=log@example.test
export GIT_COMMITTER_NAME='Log Fixture' GIT_COMMITTER_EMAIL=log@example.test

commit() {
  msg=$1 committer_date=$2 author_date=${3:-$2}
  git add -A
  GIT_AUTHOR_DATE="$author_date +0900" GIT_COMMITTER_DATE="$committer_date +0900" \
    git commit -q --allow-empty -m "$msg"
}
git init -q -b common "$repo"
cd "$repo"
seq 1 40 > context.txt
commit root '2026-01-01T01:00:00' '2020-01-01T01:00:00'
for n in $(seq 1 22); do
  printf 'shared %02d\n' "$n" > "common-$n.txt"
  commit "common $n" "2026-01-$((n + 1))T01:00:00" "2020-02-$((n + 1))T01:00:00"
done
git branch main
git branch side

# Main records an addition whose exact patch will be cherry-picked and
# reworded on side, a two-file patch, an empty commit, and a branch merge.
git checkout -q main
printf 'same patch\n' > cherry.txt
printf 'patch A\n' > cherry-a.txt
commit 'main patch A' '2026-03-01T01:00:00' '2040-03-01T01:00:00'
cherry_a=$(git rev-parse HEAD)
printf 'patch B\n' > cherry-b.txt
commit 'main patch B' '2026-03-02T01:00:00' '2040-03-02T01:00:00'
cherry_b=$(git rev-parse HEAD)
printf 'left one\n' > first.txt
printf 'left two\n' > second.txt
commit 'two file patch' '2026-03-03T01:00:00' '2040-03-03T01:00:00'
commit 'main empty' '2026-03-03T01:00:00' '2020-03-03T01:00:00'
git checkout -qb main-topic main
printf 'main topic\n' > main-topic.txt
commit 'main topic' '2026-03-04T01:00:00' '2040-03-04T01:00:00'
git checkout -q main
printf 'main direct\n' > main-direct.txt
commit 'main direct' '2026-03-05T01:00:00' '2040-03-05T01:00:00'
GIT_AUTHOR_DATE='2040-03-06T01:00:00 +0900' GIT_COMMITTER_DATE='2026-03-06T01:00:00 +0900' \
  git merge -q --no-ff -m 'main merge' main-topic

# Side uses a real cherry-pick with a different committer date, then amends
# the message while retaining its patch. It also has one half of the two-file
# patch, an empty commit, a side topic merge, and an unrelated patch.
git checkout -q side
GIT_COMMITTER_DATE='2026-03-07T02:00:00 +0900' git cherry-pick "$cherry_a" >/dev/null
GIT_COMMITTER_DATE='2026-03-08T02:00:00 +0900' git cherry-pick "$cherry_b" >/dev/null
GIT_AUTHOR_DATE='2010-03-08T01:00:00 +0900' GIT_COMMITTER_DATE='2026-03-08T02:30:00 +0900' \
  git commit --amend -q --allow-empty -m 'side reword, same patch'
printf 'left one\n' > first.txt
commit 'one file half' '2026-03-09T02:00:00' '2010-03-09T01:00:00'
commit 'side empty' '2026-03-10T02:00:00' '2010-03-10T01:00:00'
printf 'side direct\n' > side-direct.txt
commit 'side direct' '2026-03-11T02:00:00' '2010-03-11T01:00:00'
git checkout -qb side-topic side
printf 'side topic\n' > side-topic.txt
commit 'side topic' '2026-03-12T02:00:00' '2010-03-12T01:00:00'
git checkout -q side
GIT_AUTHOR_DATE='2010-03-13T01:00:00 +0900' GIT_COMMITTER_DATE='2026-03-13T02:00:00 +0900' \
  git merge -q --no-ff -m 'side merge' side-topic

cases=0
passed=0
failed=0
compare() {
  name=$1 command=$2; shift 2
  cases=$((cases + 1))
  case_dir=$out/case-$cases
  mkdir -p "$case_dir"
  set +e
  git -C "$repo" "$command" "$@" >"$case_dir/git.out" 2>"$case_dir/git.err"
  grc=$?
  "$root/bin/ngit" -C "$repo" "$command" "$@" >"$case_dir/ngit.out" 2>"$case_dir/ngit.err"
  nrc=$?
  set -e
  if [ "$grc" -eq "$nrc" ] && cmp -s "$case_dir/git.out" "$case_dir/ngit.out" \
      && cmp -s "$case_dir/git.err" "$case_dir/ngit.err"; then
    passed=$((passed + 1))
  else
    failed=$((failed + 1))
    printf 'FAIL %s: %s %s (Git %s, ngit %s)\n' "$name" "$command" "$*" "$grc" "$nrc" >&2
    diff -u "$case_dir/git.out" "$case_dir/ngit.out" >&2 || :
    diff -u "$case_dir/git.err" "$case_dir/ngit.err" >&2 || :
  fi
}

# Core 6 x 4 x 4 = 96 cases, both range directions plus two-sided walks.
for range in 'main...side' 'side...main' 'main..side' 'side..main' 'HEAD...side' 'side...HEAD'; do
  for cherry in '' '--cherry-mark' '--cherry-pick' '--cherry'; do
    for view in '' '--left-right' '--left-only' '--right-only'; do
      compare "range-$range-$cherry-$view" log $cherry $view "$range"
    done
  done
done

for range in 'main...side' 'side...main'; do
  compare "default-$range" log --left-right --cherry-mark "$range"
  compare "oneline-$range" log --oneline --cherry-mark --left-right "$range"
  compare "pretty-$range" log '--format=%m %h %s' --cherry-pick --left-right "$range"
  compare "boundary-$range" log --boundary --max-count=8 --cherry-mark --left-right "$range"
  compare "reverse-$range" log --reverse --cherry-mark --left-right "$range"
  compare "graph-$range" log --graph --oneline --cherry-mark "$range"
  compare "date-order-$range" log --date-order --cherry-pick --left-right "$range"
  compare "author-date-order-$range" log --author-date-order --cherry-mark --left-right "$range"
  compare "topo-order-$range" log --topo-order --left-right --cherry-mark "$range"
  compare "no-merges-$range" rev-list --no-merges --left-right --cherry-mark "$range"
  compare "limit-$range" rev-list -n 3 --left-right --cherry-pick "$range"
  compare "graph-boundary-$range" rev-list --graph --boundary --left-right "$range"
  compare "count-boundary-$range" rev-list --count --left-right --cherry-mark --boundary "$range"
  compare "partial-path-$range" log --left-right --cherry-pick "$range" -- first.txt
  compare "path-$range" log --left-right --cherry-mark "$range" -- cherry.txt
done
compare show show --format='%m %h %s' main
compare show-stat show --stat --oneline main
compare show-sides show -s --oneline --left-right --author-date-order 'main...side'
compare option-order-a log --left-right --right-only --cherry-mark 'main...side'
compare option-order-b log --right-only --cherry-mark --left-right 'main...side'
compare option-error log --left-only --right-only 'main...side'

printf 'RESULT cases=%d passed=%d failed=%d\n' "$cases" "$passed" "$failed"
[ "$failed" -eq 0 ]
