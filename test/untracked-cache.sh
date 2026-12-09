#!/bin/sh
# Untracked cache (core.untrackedCache=true): after each work tree change,
# ngit status must match git status run without git's own untracked cache,
# and the cache must be reused when nothing changed.
# Usage: sh test/untracked-cache.sh [PAUSE]
# PAUSE (seconds, default 1.1) separates steps; with 0 most scans are too
# recent to be saved, which exercises the racy-timestamp path instead.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
pause=${1:-1.1}
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export GIT_OPTIONAL_LOCKS=0 HOME="$out" XDG_CONFIG_HOME="$out/xdg"
ngit="$root/bin/ngit"

git init -q "$out/r" && cd "$out/r" || exit 1
git config core.untrackedCache true
git config user.name Test
git config user.email test@example.com
mkdir -p a/b c
echo x > a/b/f; echo y > c/g; echo z > top.txt
printf '*.o\n' > .gitignore
git add -A && git commit -qm init || exit 1

fail=0 step=0
# check NAME EXPECT: EXPECT is "hit" when the cache must be reused, "scan"
# when the work tree change must force a scan, or "any".
check() {
  step=$((step + 1))
  sleep "$pause"
  for mode in no normal; do
    want=$(git -c core.untrackedCache=false status --porcelain --untracked-files=$mode 2>&1)
    got=$(NGIT_PROFILE=1 NGIT_PROFILE_FNS=ngit--walk-untracked \
          "$ngit" status --porcelain --untracked-files=$mode 2>"$out/err")
    if [ "$want" != "$got" ]; then
      echo "FAIL step $step ($1), --untracked-files=$mode"
      echo "git:"; echo "$want"; echo "ngit:"; echo "$got"
      fail=1
    fi
  done
  scans=$(grep -c "^profile/ngit--walk-untracked" "$out/err")
  case "$2:$scans" in
    hit:0|scan:[1-9]*|any:*) ;;
    *) if [ "$pause" != 0 ] || [ "$2" = scan ]; then
         echo "FAIL step $step ($1): expected $2, saw $scans directory scans"
         fail=1
       fi ;;
  esac
}

check "clean" any
check "clean again" hit
echo n > c/new; check "new file in a tracked directory" scan
mkdir u; check "empty untracked directory" scan
echo q > u/q; check "file in an untracked directory" scan
mkdir -p v/w; echo o > v/w/x.o; check "untracked directory of ignored files" scan
echo t > v/w/y.txt; check "file deep in that directory" scan
printf '*.o\nv/\n' > .gitignore; check ".gitignore rewritten in place" scan
printf '*.o\n' > .gitignore; check ".gitignore restored" scan
echo c/new >> .git/info/exclude; check "info/exclude" scan
git add u/q; check "git add" scan
mkdir n && git -C n init -q; check "nested repository" scan
rm -rf n/.git; check "nested repository removed" scan
rm c/new; check "untracked file deleted" scan
echo e >> top.txt; check "tracked file modified in place" hit
cp top.txt top.tmp && mv top.tmp top.txt; check "tracked file replaced by rename" scan
printf 'x\n' > a/b/.gitignore; echo i > a/b/x; echo j > a/b/k
check "nested .gitignore created" scan
printf 'k\n' > a/b/.gitignore; check "nested .gitignore edited" scan
git config core.excludesFile "$out/excludes"; echo 'top2*' > "$out/excludes"
echo t2 > top2.txt; check "core.excludesFile" scan
check "unchanged" hit
# git rewrites the index with the same paths: the cache still hits and
# must record the new index checksum, so later runs skip the path digest.
old=$(tail -c 20 .git/index | od -An -tx1 | tr -d ' \n')
touch c/g; git update-index -q --refresh
sum=$(tail -c 20 .git/index | od -An -tx1 | tr -d ' \n')
if [ "$sum" = "$old" ]; then
  echo "FAIL: git update-index --refresh left the index unchanged"
  fail=1
fi
check "index rewritten with the same paths" hit
if [ "$pause" != 0 ] && ! grep -q "\"$sum\"" .git/ngit-untracked-cache; then
  echo "FAIL step $step: cache does not record index checksum $sum"
  fail=1
fi
git config core.untrackedCache false; echo w > c/w; check "cache disabled" scan

if [ "$fail" = 0 ]; then echo "untracked-cache: $step steps identical"; else echo "untracked-cache: FAIL"; fi
exit "$fail"
