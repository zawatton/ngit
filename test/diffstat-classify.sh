#!/bin/sh
# Diffstat line counts must equal git's on files where xdiff's line
# classification matters: few distinct lines repeated many times, with a
# long identical head and tail around a changed middle.  xdiff counts
# every line of both files to decide which middle lines it may discard,
# so cutting the identical head and tail before diffing (as ngit once did
# to save time) changes the counts.  The b* files sit at the record
# counts where xdiff's limit bogosqrt(records) steps (64 and 256), with a
# shared last line that has no newline, so miscounting that line also
# shows.  Inputs come from a fixed Park-Miller generator, so every awk
# produces the same files.
# Usage: sh test/diffstat-classify.sh [FILES]
set -u
n=${1:-600}
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null HOME="$out"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
git init -q -b main "$out/r" && cd "$out/r" || exit 1
mkdir "$out/a" "$out/b"
awk -v n="$n" -v dir="$out" '
  # Park-Miller: products stay below 2^53, exact in every awk.
  function rnd(k) { x = (x * 16807) % 2147483647; return int(x / 1024) % k }
  BEGIN {
    for (f = 1; f <= n; f++) {
      x = f * 7919; k = 2 + rnd(4)
      np = rnd(300); nm = 5 + rnd(40); ns = rnd(300)
      fa = dir "/a/f" f; fb = dir "/b/f" f
      printf "" > fa; printf "" > fb
      for (i = 0; i < np; i++) { l = "L" rnd(k); print l > fa; print l > fb }
      for (i = 0; i < nm; i++) {
        if (rnd(10) < 7) print "L" rnd(k) > fa
        if (rnd(10) < 7) print "L" rnd(k) > fb
        if (rnd(100) < 15) print "U" f "_" i > fb
      }
      for (i = 0; i < ns; i++) { l = "L" rnd(k); print l > fa; print l > fb }
      close(fa); close(fb)
    }
    for (f = 1; f <= n / 2; f++) {
      x = f * 104729 + 1; big = rnd(2); tot = big ? 256 : 64; px = big ? 9 : 19
      nm = 4 + rnd(14); np = rnd(tot - nm - 1); ns = tot - nm - np - 1
      fa = dir "/a/b" f; fb = dir "/b/b" f
      printf "" > fa; printf "" > fb
      for (i = 0; i < np; i++) { l = (rnd(100) < px) ? "X" : "h" i; print l > fa; print l > fb }
      for (i = 0; i < nm; i++) {
        print ((rnd(10) < 4) ? "X" : "a" i) > fa
        print ((rnd(10) < 4) ? "X" : "b" i) > fb
      }
      for (i = 0; i < ns; i++) { l = (rnd(100) < px) ? "X" : "t" i; print l > fa; print l > fb }
      printf "END" > fa; printf "END" > fb
      close(fa); close(fb)
    }
  }'
mkdir d && cp "$out"/a/* d/ && git add d && git commit -qm old || exit 1
cp "$out"/b/* d/ && git add d && git commit -qm new || exit 1
pass=0 fail=0
for args in "show --numstat --format=" "show --stat --format=" "log --shortstat" \
    "diff --numstat HEAD~1 HEAD"; do
  for mode in 0 auto; do
    # shellcheck disable=SC2086
    git $args > "$out/g" 2>&1
    # shellcheck disable=SC2086
    NGIT_DIFF_PARALLEL=$mode "$ngit" $args > "$out/n" 2>&1
    if cmp -s "$out/g" "$out/n"; then
      pass=$((pass + 1))
    else
      fail=$((fail + 1)); echo "FAIL ($mode): $args"; diff "$out/g" "$out/n" | head -4
    fi
  done
done
echo "diffstat-classify: $pass passed, $fail failed"
[ $fail = 0 ]
