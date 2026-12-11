#!/bin/sh
# Compare NUL-terminated diff records and mixed output byte for byte with Git.
# Usage: TMPDIR=/outside/repository sh test/diff-z.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/outside" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo" outside="$out/outside"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-z: $out is inside a repository; set TMPDIR elsewhere"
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

tab=$(printf 'tab\tfile')
newline=$(printf 'line\nbreak')
quote='double"quote'
backslash='back\slash'
nonascii=$(printf 'caf\303\251')

git init -q -b main "$repo" && cd "$repo" || exit 1
mkdir sub || exit 1
for path in "$tab" "$newline" "$quote" "$backslash" "$nonascii" "sub/$tab"; do
  printf 'old contents\n' > "$path" || exit 1
done
printf 'rename payload\n' > "sub/old-$quote"
printf 'mode payload\n' > mode
printf 'binary\000old\377\n' > "bin-$nonascii"
git add -A && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1

check 'clean work tree with exit-code' diff -z --raw --exit-code
check 'clean work tree with quiet' diff -z --quiet
for path in "$tab" "$newline" "$quote" "$backslash" "$nonascii" "sub/$tab"; do
  printf 'new contents\n' > "$path" || exit 1
done
git mv "sub/old-$quote" "sub/new-$newline" || exit 1
chmod +x mode || exit 1
printf 'binary\000new\376\n' > "bin-$nonascii"
git add -A || exit 1

for format in --raw --name-only --name-status --numstat --stat --shortstat --summary --patch; do
  check "cached $format" diff -z "$format" --cached
done
git commit -qm change || exit 1
for args in \
  '--raw' '--name-only' '--name-status' '--numstat' '--stat' '--shortstat' '--summary' '--patch' \
  '--patch-with-raw' '--raw --patch' '--numstat -p' '--stat -p' '--shortstat -p' '--summary -p' \
  '--raw --numstat --stat --shortstat --summary -p' '--raw --summary' \
  '--raw --no-renames' '--name-status --no-renames' '--numstat --no-renames' \
  '--raw --abbrev' '--raw --abbrev=4' '--raw --no-abbrev' \
  '--raw --exit-code' '--quiet --raw' '--raw --name-only' '--name-status --raw'; do
  # Intentional word splitting passes the options as separate arguments.
  # shellcheck disable=SC2086
  check "two trees $args" diff $args -z "$base" HEAD
done
check 'two trees without changes' diff -z --patch-with-raw HEAD HEAD
check 'summary with nothing to report before patch' diff -z --summary -p "$base" HEAD -- "$tab"
check 'binary numeric stat' diff -z --numstat "$base" HEAD -- "bin-$nonascii"
check 'binary patch with raw' diff -z --raw --binary "$base" HEAD -- "bin-$nonascii"
check 'mode change with summary and raw' diff -z --summary --raw "$base" HEAD -- mode
check 'rename with only the destination pathspec' diff -z --name-status "$base" HEAD -- "sub/new-$newline"
check 'pathspecs with quoting disabled by config' -c core.quotePath=false diff -z --raw "$base" HEAD -- "$newline" "$tab" "$nonascii"
check 'pathspec excluding a special name' diff -z --name-only "$base" HEAD -- . ":(exclude)$quote"
for format in --raw --name-only --name-status --numstat --patch-with-raw; do
  check "relative $format" -C "$repo/sub" diff -z "$format" --relative "$base" HEAD
  check "quotePath=false $format" -c core.quotePath=false diff -z "$format" "$base" HEAD
done
check 'explicit relative prefix' diff -z --numstat --relative=sub "$base" HEAD
check 'configured relative prefix' -C "$repo/sub" -c diff.relative=true diff -z --name-status "$base" HEAD
check 'relative raw plus root-relative summary' -C "$repo/sub" diff -z --raw --summary --relative "$base" HEAD
check 'forced color with mixed machine output, stats and patch' diff -z --color=always \
  --raw --numstat --stat --summary -p "$base" HEAD -- "$nonascii" mode

printf 'changed in the work tree\n' >> "$tab"
printf 'staged content\n' >> "$quote"
git add -- "$quote" || exit 1
colorpath=$(printf 'path\ndiff --header')
printf 'added content\n' > "$colorpath"
git add -- "$colorpath" || exit 1
for format in --raw --name-only --name-status --numstat; do
  check "forced color preserves path bytes in $format" diff -z --color=always "$format" --cached -- "$colorpath"
done
for format in --raw --name-only --name-status --numstat --patch-with-raw; do
  check "work tree $format" diff -z "$format"
  check "HEAD to work tree $format" diff -z "$format" HEAD
done
check 'dirty work tree with exit-code' diff -z --raw --exit-code
check 'dirty work tree with quiet' diff -z --quiet --raw
check 'value passed to -z' diff -z=1
check 'unsupported --null' diff --null
check 'first malformed option is reported' diff -z=1 --null
check 'malformed -z before another unknown option' diff -z=1 --bogus
check 'value passed to -z in tree diff' diff -z=1 "$base" HEAD
check 'unsupported --null in cached diff' diff --cached --null

conflict="sub/conflict-$newline-$nonascii"
ancestor=$(printf 'base\n' | git hash-object -w --stdin) || exit 1
ours=$(printf 'ours\n' | git hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\n' | git hash-object -w --stdin) || exit 1
printf 'merged\n' > "$conflict"
printf '100644 %s 1\t%s\000100644 %s 2\t%s\000100644 %s 3\t%s\000' \
  "$ancestor" "$conflict" "$ours" "$conflict" "$theirs" "$conflict" |
  git update-index -z --index-info || exit 1
for format in --raw --patch-with-raw --name-only --name-status --numstat; do
  check "unmerged work tree $format" diff -z "$format" -- "$conflict"
  check "unmerged cached $format" diff -z "$format" --cached -- "$conflict"
done
check 'combined raw and patch with ordinary change' diff -z --patch-with-raw -- "$conflict" "$tab"
check 'relative combined raw' -C "$repo/sub" diff -z --patch-with-raw --relative

left="left-$tab-$nonascii" right="right-$newline-$quote-$backslash"
printf 'old side\n' > "$left"
printf 'new side\n' > "$outside/$right"
for format in --raw --name-only --name-status --numstat --patch-with-raw; do
  check "explicit no-index inside repository $format" diff -z --no-index "$format" -- "$left" "$outside/$right"
  check "implicit no-index inside repository $format" diff -z "$format" "$left" "$outside/$right"
done
check 'value passed to -z in repository no-index' diff --no-index -z=1 -- "$left" "$outside/$right"
check 'unsupported --null in repository no-index' diff --no-index --null -- "$left" "$outside/$right"

cd "$outside" || exit 1
printf 'old side\n' > "$left"
for args in \
  '--raw' '--name-only' '--name-status' '--numstat' '--stat' '--shortstat' '--summary' '--patch' \
  '--patch-with-raw' '--numstat -p' '--stat -p' '--shortstat -p' '--summary -p' \
  '--raw --numstat --stat --shortstat --summary -p' '--raw --no-abbrev' '--raw --abbrev=4' \
  '--raw --relative=ignored' '--raw --exit-code' '--quiet --raw'; do
  # shellcheck disable=SC2086
  check "no-index outside repository $args" diff --no-index -z $args -- "$left" "$right"
done
for format in --raw --name-only --name-status --numstat; do
  check "implicit no-index $format" diff -z "$format" -- "$left" "$right"
  check "no-index deletion $format" diff --no-index -z "$format" -- "$left" /dev/null
  check "no-index addition $format" diff --no-index -z "$format" -- /dev/null "$right"
done
check 'no-index clean with exit-code' diff --no-index -z --raw --exit-code -- "$left" "$left"
check 'no-index relative does not rewrite numstat paths' diff --no-index -z --relative=ignored --numstat -- "$left" "$right"
check 'value passed to -z in explicit no-index' diff --no-index -z=1 -- "$left" "$right"
check 'unsupported --null in explicit no-index' diff --no-index --null -- "$left" "$right"
check 'value passed to -z in implicit no-index' diff -z=1 -- "$left" "$right"
check 'unsupported --null in implicit no-index' diff --null -- "$left" "$right"

mkdir old-dir new-dir || exit 1
printf 'rename this payload\n' > "old-dir/$left"
cp "old-dir/$left" "new-dir/$right" || exit 1
printf 'binary\000old\377\n' > "old-dir/bin-$nonascii"
printf 'binary\000new\376\n' > "new-dir/bin-$nonascii"
printf 'mode payload\n' > old-dir/mode
cp old-dir/mode new-dir/mode && chmod +x new-dir/mode || exit 1
for args in '--raw -M' '--name-status -M' '--numstat -M' '--raw --no-renames' '--numstat --no-renames'; do
  # shellcheck disable=SC2086
  check "no-index directory $args" diff --no-index -z $args -- old-dir new-dir
done
check 'no-index binary patch with raw' diff --no-index -z --raw --binary -- "old-dir/bin-$nonascii" "new-dir/bin-$nonascii"
check 'no-index mode summary and patch' diff --no-index -z --summary -p -- old-dir/mode new-dir/mode

printf 'diff-z: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
