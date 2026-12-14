#!/bin/sh
# Compare Git and ngit date-limited history byte for byte.
# Usage: TMPDIR=/outside/repository sh test/log-date-limits.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/ngit-date-limits.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "log-date-limits: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  git "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    cmp "$out/go" "$out/no" || :
    cmp "$out/ge" "$out/ne" || :
  fi
}

git init -q -b main "$repo" && cd "$repo" || exit 1
# Keep absolute-date records independent of the current clock. Adjacent records
# exercise year, month, day, hour, and second boundaries.
dates='2019-01-01T00:00:00+0000
2019-12-31T23:59:59+0000
2020-01-01T00:00:00+0000
2020-02-29T12:34:56+0000
2020-12-01T00:00:00+0000
2021-06-15T10:00:00+0000
2022-11-04T15:30:00+0000
2023-11-14T22:13:20+0000
2024-02-29T23:59:59+0000
2024-03-01T00:00:00+0000
2025-12-01T10:00:00+0000
2026-11-30T23:59:59+0000
2026-12-01T00:00:00+0000
2026-12-01T10:00:00+0000
2026-12-01T12:00:00+0000
2026-12-01T15:00:00+0000
2026-12-01T23:59:59+0000
2026-12-02T00:00:00+0000'
n=0
printf '%s\n' "$dates" | while IFS= read -r stamp; do
  [ -n "$stamp" ] || continue
  n=$((n + 1))
  printf '%s\n' "$n" > item
  git add item || exit 1
  GIT_AUTHOR_DATE="$stamp" GIT_COMMITTER_DATE="$stamp" git commit -qm "dated $stamp" || exit 1
done || exit 1
# Relative date parsing uses a fixed clock shared by Git and ngit. Use a
# July instant for New York's daylight season and January for Berlin's.
git switch -q --orphan relative || exit 1
now=1688246000
base_day=$((now / 86400 * 86400))
day=-7
while [ "$day" -le 7 ]; do
  hour=0
  while [ "$hour" -lt 24 ]; do
    stamp=$((base_day + day * 86400 + hour * 3600))
    printf '%s\n' "$stamp" > relative-item
    git add relative-item || exit 1
    GIT_AUTHOR_DATE="$stamp +0000" GIT_COMMITTER_DATE="$stamp +0000" \
      git commit -qm "relative $stamp" || exit 1
    hour=$((hour + 1))
  done
  day=$((day + 1))
done
git switch -q main || exit 1

for tz in UTC Asia/Tokyo America/New_York Europe/Berlin; do
  case $tz in
    America/New_York) export GIT_TEST_DATE_NOW=1688246000; now=1688246000 ;;
    Europe/Berlin) export GIT_TEST_DATE_NOW=1705400000; now=1705400000 ;;
    *) export GIT_TEST_DATE_NOW=1700000000; now=1700000000 ;;
  esac
  export TZ=$tz
  for op in --since --after --until --before; do
    for date in \
      '2019-01-01' '2019-12-31 23:59:59' '2020-01-01T00:00:00' \
      '2025-01-01' '2026-12-01' \
      '2020-02-29 12:34' '2020-12-01T00:00:00Z' '2021-06-15 10:00:00+0000' \
      '2020-12-01T00:00:00-0700' '2020-12-01T00:00:00+09:00' \
      '2022.11.04' '11/04/2022' '04.11.2022' 'Dec 1 2026' '1 Dec 2026' \
      'December 1 2026' 'December 1' 'Monday' 'last friday' 'yesterday 10:00' \
      '2 weeks ago' \
      'noon' 'midnight' 'tea' '2026-12-01 noon' '10am' '3pm' '@1700000000' \
      'yesterday' '2023-11-17' '2023/11/17' '17.11.2023' \
      'not-a-date'; do
      check "$tz log $op $date" log "$op=$date" --format=%H main
    done
  done
  for op in --since --until; do
    for date in '2019-01-01' '2020-02-29 12:34:56' '2022.11.04' \
      '11/04/2022' '04.11.2022' 'Dec 1 2026' '1 Dec 2026' \
      'Monday' 'last friday' 'yesterday 10:00' '2 weeks ago' \
      '2020-12-01T00:00:00-0700' '@1700000000'; do
      check "$tz rev-list $op $date" rev-list "$op=$date" --format=%H main
    done
  done
  for op in --since --after --until --before; do
    for date in yesterday '1 day ago' '3 days ago' '6 days ago' '9 days ago' \
      '13 days ago' '14 days ago' '16 days ago' '2 weeks ago'; do
      check "$tz relative log $op $date" log "$op=$date" --format=%H relative
    done
  done
  for age in 1546300799 1546300800 1546300801 \
    1699999999 1700000000 1700000001 \
    1764583199 1764583200 1764583201 \
    1796126399 1796126400 1796126401; do
    check "$tz log --min-age $age" log "--min-age=$age" --format=%H
    check "$tz log --max-age $age" log "--max-age=$age" --format=%H
    check "$tz rev-list --min-age $age" rev-list "--min-age=$age" --format=%H main
    check "$tz rev-list --max-age $age" rev-list "--max-age=$age" --format=%H main
  done
done

# Exercise every weekday form at each weekday of the fixed clock in local time.
for tz in UTC America/New_York Asia/Tokyo; do
  export TZ=$tz
  base_now=1688246000
  for offset in 0 1 2 3 4 5 6; do
    now=$((base_now + offset * 86400))
    export GIT_TEST_DATE_NOW=$now
    for date in sunday monday tuesday wednesday thursday friday saturday \
      'last sunday' 'last monday' 'last tuesday' 'last wednesday' \
      'last thursday' 'last friday' 'last saturday' \
      '2 sunday' '2 monday' '2 tuesday' '2 wednesday' '2 thursday' '2 friday' '2 saturday' \
      'sunday 10:00' 'monday 10:00' 'tuesday 10:00' 'wednesday 10:00' \
      'thursday noon' 'friday 10:00' 'saturday 09:00' \
      'monday midnight' 'tuesday tea' 'wednesday 3pm' 'thursday 10am' \
      'friday 3pm' 'saturday 12:00pm'; do
      check "$tz weekday limit now=$now $date" log "--since=$date" --format=%H relative
    done
    for weekday in sunday monday tuesday wednesday thursday friday saturday; do
      for clock in '10:00' noon midnight tea 10am 3pm; do
        check "$tz weekday clock now=$now $weekday $clock" \
          log "--since=$weekday $clock" --format=%H relative
      done
    done
  done
done
# Reflog date selectors use the same parser in Git and ngit where available.
check 'reflog date selector ISO' show -s --format=%H 'main@{2026-12-01}'
check 'reflog date selector natural' show -s --format=%H 'main@{Dec 1 2026}'
printf 'log-date-limits: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
