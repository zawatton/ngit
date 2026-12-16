#!/bin/sh
# Compare ISO wall-clock dates with Git's mktime(tm_isdst = -1) behavior.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the standalone NeLisp binary}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/ngit-date-dst-gap.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/git" "$out/ngit" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='@1670000000 +0000'
ngit="$root/bin/ngit"
git init -q -b main "$out/git" && git init -q -b main "$out/ngit" || exit 1
for repo in "$out/git" "$out/ngit"; do
  (cd "$repo" && printf 'same\n' > item && git add item && \
    GIT_COMMITTER_DATE='@1670000000 +0000' git commit -qm base) || exit 1
done
zones='America/New_York Europe/London Australia/Sydney Australia/Lord_Howe EST5EDT,M3.2.0,M11.1.0 Asia/Tokyo UTC'
pass=0 fail=0 cases=0 serial=0
for zone in $zones; do
  case $zone in
    America/New_York|EST5EDT*) dates='2023-03-12 02:30|2023-11-05 01:30|2023-01-15 12:30|2023-07-15 12:30|2023-03-12 02:00|2023-03-12 02:59:59|2023-03-12 03:00|2023-11-05 01:00|2023-11-05 01:59:59|2023-11-05 02:00|1990-04-01 02:30|1990-10-28 01:30|2040-03-11 02:30|2040-11-04 01:30|' ;;
    Europe/London) dates='2023-03-26 01:30|2023-10-29 01:30|2023-01-15 12:30|2023-07-15 12:30|2023-03-26 01:00|2023-10-29 01:00|2040-03-25 01:30|2040-10-28 01:30|1972-03-19 02:30|' ;;
    Australia/Sydney) dates='2023-10-01 02:30|2023-04-02 02:30|2023-01-15 12:30|2023-07-15 12:30|2023-10-01 02:00|2023-04-02 02:00|2040-10-07 02:30|2040-04-01 02:30|' ;;
    Australia/Lord_Howe) dates='2023-10-01 02:15|2023-04-02 01:45|2023-01-15 12:30|2023-07-15 12:30|2023-10-01 02:00|2023-04-02 01:30|2040-10-07 02:15|' ;;
    *) dates='2023-03-12 02:30|2023-11-05 01:30|2023-01-15 12:30|2023-07-15 12:30|' ;;
  esac
  old_ifs=$IFS
  IFS='|'
  for date in $dates; do
    [ -n "$date" ] || continue
    serial=$((serial + 1))
    export TZ="$zone"
    GIT_COMMITTER_DATE="$date" git -C "$out/git" commit --allow-empty -qm "dst $serial" || exit 1
    GIT_COMMITTER_DATE="$date" "$ngit" -C "$out/ngit" commit --allow-empty -qm "dst $serial" || exit 1
    git -C "$out/git" cat-file commit HEAD | sed -n '/^committer /p' >"$out/g"
    git -C "$out/ngit" cat-file commit HEAD | sed -n '/^committer /p' >"$out/n"
    cases=$((cases + 1))
    if cmp -s "$out/g" "$out/n"; then pass=$((pass + 1)); else fail=$((fail + 1)); printf 'FAIL commit TZ=%s date=%s\n' "$zone" "$date"; fi
    git -C "$out/git" log "--since=$date" --format=%H >"$out/g"
    "$ngit" -C "$out/git" log "--since=$date" --format=%H >"$out/n"
    cases=$((cases + 1))
    if cmp -s "$out/g" "$out/n"; then pass=$((pass + 1)); else fail=$((fail + 1)); printf 'FAIL log TZ=%s date=%s\n' "$zone" "$date"; fi
    git rev-parse "--since=$date" >"$out/g"
    "$ngit" rev-parse "--since=$date" >"$out/n"
    cases=$((cases + 1))
    if cmp -s "$out/g" "$out/n"; then pass=$((pass + 1)); else fail=$((fail + 1)); printf 'FAIL rev-parse TZ=%s date=%s\n' "$zone" "$date"; fi
  done
  IFS=$old_ifs
done
printf 'date-dst-gap: %d cases, %d passed, %d failed\n' "$cases" "$pass" "$fail"
[ "$cases" -ge 150 ] && [ "$fail" -eq 0 ]
