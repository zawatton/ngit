#!/bin/sh
# A pack index whose fanout overstates a first byte's names must make
# ngit report an error or fall back, never fault: the mapped index
# (ngit--pack-map) is searched in place, so a bound past the object count
# would read past the mapping.  Each command must exit by itself, not by
# a signal (SIGABRT, SIGBUS, SIGFPE or SIGSEGV: status 134-139).  Without
# the clamp half the cases die with SIGSEGV.
# Usage: sh test/pack-index-corrupt.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null HOME="$out"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
git init -q -b main "$out/r" && cd "$out/r" || exit 1
i=0
while [ $i -lt 40 ]; do echo $i > "f$i"; git add "f$i"; git commit -qm "c$i"; i=$((i + 1)); done
git gc -q || exit 1
idx=$(ls .git/objects/pack/*.idx)
chmod u+w "$idx" && cp "$idx" "$out/orig.idx" || exit 1
hashes="$(git rev-parse HEAD HEAD~7 HEAD~20)"
pass=0 fail=0
for h in $hashes; do
  first=$((0x$(echo "$h" | cut -c1-2)))
  for b in $first $((first - 1)); do
    [ "$b" -lt 0 ] && continue
    cp "$out/orig.idx" "$idx" || exit 1
    printf '\377\377\377\377' | dd of="$idx" bs=1 seek=$((8 + 4 * b)) conv=notrunc 2>/dev/null
    for cmd in "cat-file -p $h" "log --oneline" "show --stat $h" "rev-parse --short $h"; do
      # shellcheck disable=SC2086
      "$ngit" $cmd >/dev/null 2>&1; rc=$?
      case $rc in
        134|135|136|139)
          fail=$((fail + 1)); echo "FAIL: fanout[$b] $cmd exited by signal (rc $rc)" ;;
        *) pass=$((pass + 1)) ;;
      esac
    done
  done
done
echo "pack-index-corrupt: $pass passed, $fail failed"
[ $fail = 0 ]
