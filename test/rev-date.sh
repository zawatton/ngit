#!/bin/sh
# X@{date} must pick the reflog entry git picks (get_oid_basic and
# read_ref_at).
# - A number of 100000000 or more is a timestamp; other dates go through
#   approxidate_careful.  A spec it cannot read (no digit, no date word)
#   makes an unknown name.
# - The value is the newest entry made at or before that time.  An older
#   time warns "log for 'X' only goes back to <date>" (not under -q) and
#   gives the oldest entry's old value, or its new one if the old is null.
# - A gap between entries, and a ref that moved without a log entry, warn
#   as git does.
# - Supported numeric, month-name, weekday, and clock forms are compared
#   directly with Git. Two existing out-of-scope forms retain their explicit
#   unsupported-date guard below.
# GIT_TEST_DATE_NOW fixes "now" for both git and ngit.
# Usage: sh test/rev-date.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
: "${TMPDIR:=/tmp}"
out=$(mktemp -d "$TMPDIR/ngit-rev-date.XXXXXX")
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null TZ=UTC
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
day=86400 t0=1700000000
git init -q -b main "$out/r" && cd "$out/r" || exit 1
for i in 1 2 3 4 5; do
  t=$((t0 + i * day))
  echo $i >> f && git add f &&
    GIT_AUTHOR_DATE="$t +0000" GIT_COMMITTER_DATE="$t +0900" git commit -qm "c$i" || exit 1
done
GIT_COMMITTER_DATE="$((t0 + 6 * day)) +0000" git checkout -q -b side HEAD~2 || exit 1
GIT_COMMITTER_DATE="$((t0 + 7 * day)) +0000" git checkout -q main || exit 1
export GIT_TEST_DATE_NOW=$((t0 + 10 * day))
fail=0 pass=0
check() {
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ $gr = $nr ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $* (rc $gr/$nr, TZ=$TZ)"
    diff "$out/go" "$out/no" | head -4; diff "$out/ge" "$out/ne" | head -4
  fi
}
ulimit -v 8388608
for tz in UTC Asia/Tokyo America/New_York; do
  export TZ=$tz
  for d in now yesterday 2.days.ago 6.days.ago 7.days.ago 8.days.ago 9.days.ago \
           20.days.ago 1.month.ago "1 week ago" "last week" "2 days" \
           "three days ago" 3.DAYS.AGO noon midnight tea "last friday" \
           2023-11-17 2023-11-16 "2023-11-17 12:00" "2023-11-17 00:00:00" \
           2023-11-16T23:59:59 "2023-11-17 07:13:20 +0900" @1700259200 \
           1700259200 1700172800 1700172799 100000000 99999999 \
           foo ago friday never; do
    check rev-parse "main@{$d}"
  done
done
export TZ=UTC
for r in "@{3.days.ago}" "HEAD@{3.days.ago}" "HEAD@{4.days.ago}" \
         "side@{1.day.ago}" "side@{5.days.ago}" "@{-1}@{2.days.ago}" \
         "main@{3.days.ago}~1" "main@{3.days.ago}^{tree}" "main@{3.days.ago}:f" \
         "main@{8.days.ago}..main" "main@{20.days.ago}..main" \
         "main@{20.days.ago}^!" "nosuch@{1.day.ago}"; do
  check rev-parse "$r"
  check rev-parse --abbrev-ref "$r"
done
for o in -q "--verify -q" --verify --short; do
  # shellcheck disable=SC2086
  check rev-parse $o "main@{20.days.ago}"
  # shellcheck disable=SC2086
  check rev-parse $o "main@{3.days.ago}"
done
check log --oneline "main@{8.days.ago}..main"
check diff --stat "main@{8.days.ago}"
check show -s --format=%s "main@{20.days.ago}"
# A gap in the log (an entry removed) and a ref moved without an entry.
head -2 .git/logs/refs/heads/main > "$out/l" && tail -2 .git/logs/refs/heads/main >> "$out/l" &&
  cp "$out/l" .git/logs/refs/heads/main || exit 1
for d in 7.days.ago 8.days.ago 6.days.ago; do check rev-parse "main@{$d}"; done
h=$(git rev-parse main~1) && echo "$h" > .git/refs/heads/main || exit 1
for d in now 1.day.ago 1700432000 1700431999 6.days.ago; do check rev-parse "main@{$d}"; done
git reflog expire --expire=all refs/heads/side || exit 1
check rev-parse "side@{1.day.ago}"
check rev-parse -q "side@{1.day.ago}"
# Date-only forms keep the current local time of day and offset.
# A date alone keeps the time of day and now's UTC offset, even across a
# DST change ("now" in July): git's mktime keeps the DST flag.
export TZ=America/New_York GIT_TEST_DATE_NOW=1688246000
for d in 2023-11-16 2023-11-17 2023-11-18; do check rev-parse "main@{$d}"; check rev-parse "HEAD@{$d}"; done
for d in 2023/11/17 17.11.2023 "Nov 17" "Nov 17 2023" "November 17 2023" \
         Monday "last friday" "yesterday 10:00" "yesterday noon" 12:00 \
         noon midnight tea 10am 3pm "1 friday" "2023-11-17 12" \
         2023-11-17T12:00:00Z 2023-11-17T12:00:00+0900 @1700259200; do
  check rev-parse "main@{$d}"
done
echo "rev-date: $pass passed, $fail failed"
[ $fail = 0 ]
