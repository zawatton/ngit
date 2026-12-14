#!/bin/sh
# Compare epoch-adjacent approxidate forms and revision date options with Git.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the standalone NeLisp binary}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/ngit-date-epoch-forms.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
git init -q -b main "$out/repo" && cd "$out/repo" || exit 1
for stamp in 0 86400 31536000 63072000 94694400 130000000 132000000 138000000 145000000; do
  printf '%s\n' "$stamp" > item
  git add item || exit 1
  GIT_AUTHOR_DATE="@$stamp +0000" GIT_COMMITTER_DATE="@$stamp +0000" git commit -qm "stamp $stamp" || exit 1
done
cat >"$out/forms" <<'EOF'
1969-12-31
1970-01-01
1970-01-02
1971-01-01
Jan 1 1970
Jan 1 1970 00:00
1970-01-01 00:00 +0900
1970-01-01 00:00 UTC
1970-06-01
1971-06-01
1948-06-01
1949-06-01
1950-06-01
1951-06-01
1974-01-01
1974-07-01
1970-10-25
1968-07-01
1948-07-01
EOF
pass=0 fail=0 cases=0
for zone in UTC Asia/Tokyo Europe/London America/New_York Australia/Sydney Asia/Kolkata; do
  for now in 946684800 1688246000 1704067200; do
    TZ=$zone GIT_TEST_DATE_NOW=$now
    export TZ GIT_TEST_DATE_NOW
    while IFS= read -r form; do
      for option in --since --until; do
        git log "$option=$form" --format=%ct --all >"$out/g" 2>"$out/ge"; gr=$?
        "$ngit" log "$option=$form" --format=%ct --all >"$out/n" 2>"$out/ne"; nr=$?
        cases=$((cases + 1))
        if [ "$gr" -eq "$nr" ] && cmp -s "$out/g" "$out/n" && cmp -s "$out/ge" "$out/ne"; then pass=$((pass + 1)); else
          fail=$((fail + 1)); printf 'FAIL TZ=%s NOW=%s %s=%s\n' "$zone" "$now" "$option" "$form"
        fi
        git rev-parse "$option=$form" >"$out/g" 2>"$out/ge"; gr=$?
        "$ngit" rev-parse "$option=$form" >"$out/n" 2>"$out/ne"; nr=$?
        cases=$((cases + 1))
        if [ "$gr" -eq "$nr" ] && cmp -s "$out/g" "$out/n" && cmp -s "$out/ge" "$out/ne"; then pass=$((pass + 1)); else
          fail=$((fail + 1)); printf 'FAIL rev-parse TZ=%s NOW=%s %s=%s\n' "$zone" "$now" "$option" "$form"
        fi
      done
    done <"$out/forms"
  done
done
for opt in --since=1970-01-01 --until=1970-01-01 --max-age=0 --min-age=0; do
  git rev-parse "$opt" >"$out/g" 2>"$out/ge"; gr=$?
  "$ngit" rev-parse "$opt" >"$out/n" 2>"$out/ne"; nr=$?
  cases=$((cases + 1))
  if [ "$gr" -eq "$nr" ] && cmp -s "$out/g" "$out/n"; then pass=$((pass + 1)); else fail=$((fail + 1)); printf 'FAIL rev-parse %s\n' "$opt"; fi
done
printf 'date-epoch-forms: %d cases, %d passed, %d failed\n' "$cases" "$pass" "$fail"
[ "$cases" -ge 150 ] && [ "$fail" -eq 0 ]
