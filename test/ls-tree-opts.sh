#!/bin/sh
# Compare Git and ngit ls-tree option output byte for byte.
# Usage: TMPDIR=/outside/repository sh test/ls-tree-opts.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "ls-tree-opts: $out is inside a repository; set TMPDIR elsewhere"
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
    if [ -s "$out/ne" ]; then sed -n '1,6p' "$out/ne"; fi
  fi
}
tab=$(printf 'tab\tfile'); newline=$(printf 'line\nbreak'); quote='double"quote'
nonascii=$(printf 'caf\303\251')
git init -q -b main "$repo" && cd "$repo" || exit 1
mkdir -p sub/deep other || exit 1
printf x > tiny
# Exercise a size wider than the minimum seven-character column.
python3 -c "open('large', 'wb').truncate(10000000)" || exit 1
printf 'longer payload\n' > sub/file
printf deep > sub/deep/file
printf other > other/file
for path in "$tab" "$newline" "$quote" "$nonascii" "sub/$tab"; do
  printf 'special\n' > "$path" || exit 1
done
# Find two distinct blob IDs sharing the minimum four-hex-digit abbreviation.
python3 - <<'COLLISION' || exit 1
import hashlib
seen = {}
for number in range(100000):
    payload = ('abbreviation collision %d\n' % number).encode()
    oid = hashlib.sha1(b'blob ' + str(len(payload)).encode() + b'\0' + payload).hexdigest()
    prefix = oid[:4]
    if prefix in seen:
        with open('collision-a', 'wb') as stream:
            stream.write(seen[prefix])
        with open('collision-b', 'wb') as stream:
            stream.write(payload)
        break
    seen[prefix] = payload
else:
    raise SystemExit('could not construct abbreviation collision')
COLLISION
git add -A && git commit -qm base || exit 1
commit=$(git rev-parse HEAD) || exit 1
git update-index --add --cacheinfo "160000,$commit,link" || exit 1
git commit -qm gitlink || exit 1
for args in '-d' '-dr' '-rd' '-dt' '-drt' '-d -z' '-dr -z' '-l' '--long' '-rl' '-lz' \
  '-rtl' '-rlz' '--object-only' '--object-only -r' '--object-only -rz' \
  '--abbrev' '--abbrev=0' '--abbrev=1' '--abbrev=4' '--abbrev=12' '--abbrev=40' '--abbrev=99' \
  '--abbrev=5 -rl' '--abbrev=5 --object-only'; do
  # Intentional splitting passes separate options.
  # shellcheck disable=SC2086
  check "options $args" ls-tree $args HEAD
done
for path in sub sub/ sub/file sub/deep link missing; do
  for args in '-d' '-dr' '-drt' '-l' '-rlz' '--object-only'; do
    # shellcheck disable=SC2086
    check "path $path $args" ls-tree $args HEAD -- "$path"
  done
done
check 'multiple paths' ls-tree -drlz HEAD -- sub other tiny
for config in 4 10 40 auto no; do
  check "core.abbrev=$config" -c "core.abbrev=$config" ls-tree -rl HEAD
  check "bare abbrev uses $config" -c "core.abbrev=$config" ls-tree --abbrev HEAD
  check "explicit abbrev overrides $config" -c "core.abbrev=$config" ls-tree --abbrev=6 HEAD
done
for args in '--name-only' '--name-status' '-l' '--long'; do
  # shellcheck disable=SC2086
  check "object-only conflicts $args" ls-tree --object-only $args HEAD
  # shellcheck disable=SC2086
  check "object-only reversed conflict $args" ls-tree $args --object-only HEAD
done
check 'object-only format conflict' ls-tree --object-only '--format=%(objectname)' HEAD
check 'format object-only conflict' ls-tree '--format=%(objectname)' --object-only HEAD
for format in '%(objectmode)' '%(objecttype)' '%(objectname)' '%(objectsize)' \
  '%(objectsize:padded)' '%(path)' \
  '%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)' \
  '%%:%x00:%x09:%x0a:%x41:%xff:%(path)' '%n%(path)%n' 'literal' '' \
  '%(unknown)' '%(objectsize:bad)' '%(objectname' '%(' '%' '%x' '%zz' '%09'; do
  check "format $format" ls-tree "--format=$format" HEAD
  check "recursive NUL format $format" ls-tree -rtz "--format=$format" HEAD
done
check 'unknown atom without selected entries' ls-tree '--format=%(unknown)' HEAD -- missing
check 'malformed atom without selected entries' ls-tree '--format=%(objectname' HEAD -- missing
for format in '%(objectmode) %(objecttype) %(objectname)%x09%(path)' \
  '%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)' \
  '%(objectname)' '%(path)'; do
  check 'canonical format with NUL' ls-tree -rz "--format=$format" HEAD
done
for option in --name-only --name-status --long; do
  check "format conflict $option" ls-tree '--format=%(path)' "$option" HEAD
  check "reversed format conflict $option" ls-tree "$option" '--format=%(path)' HEAD
done
for args in '-rl' '-dr' '-lz' '-rtz --object-only' '--abbrev=6 -rlz' \
  '-rl --full-name' '-rl --full-tree' '-d --full-tree' '-dr --full-name'; do
  # shellcheck disable=SC2086
  check "subdirectory $args" -C "$repo/sub" ls-tree $args HEAD
  # shellcheck disable=SC2086
  check "subdirectory pathspec $args" -C "$repo/sub" ls-tree $args HEAD -- deep
done
check 'subdirectory formatted paths' -C "$repo/sub" ls-tree -rz '--format=%(path):%(objectsize)' HEAD
check 'full-name formatted paths' -C "$repo/sub" ls-tree -rz --full-name '--format=%(path)' HEAD
check 'full-tree formatted paths' -C "$repo/sub" ls-tree -rz --full-tree '--format=%(path)' HEAD
for path in "$tab" "$newline" "$quote" "$nonascii"; do
  check 'special path long' ls-tree -lz HEAD -- "$path"
  check 'special path format' ls-tree '--format=%(objectsize:padded) %(path)' HEAD -- "$path"
  check 'special path format NUL' ls-tree -z '--format=%(path)' HEAD -- "$path"
done
printf 'ls-tree-opts: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
