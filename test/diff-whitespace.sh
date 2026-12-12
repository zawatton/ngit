#!/bin/sh
# Compare whitespace-insensitive diff output with Git byte for byte.
# Usage: TMPDIR=/outside/repository sh test/diff-whitespace.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/left" "$out/right" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-whitespace: $out is inside a repository; set TMPDIR elsewhere"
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
printf 'head\tvalue\nkeep\n' > tabs
printf 'tail  \nkeep\n' > trailing
printf 'one\r\ntwo\r\n' > crlf
printf 'before\nafter\n' > blanks
printf '   \t \n' > whitespace-only
printf 'same   \n' > context
printf 'ab\n' > insert-space
printf 'same-token ' > no-final-newline
printf 'final-lf' > final-lf
printf 'trailing-cr\r' > trailing-cr
printf 'alpha\nomega\n' > space-line
printf 'old rename payload\nline one\nline two\nline three\n' > rename-old
printf 'merge base\tvalue\nshared\n' > merge-common
printf 'binary\000base\377\n' > binary
cat > blank-shape <<'EOF'
start
keep-before
keep-a
keep-b

keep-c
old-middle
old-tail
keep-d
keep-e
keep-f
keep-g
keep-h
keep-i
keep-j
keep-k
end-gap
end
EOF
git add -A && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1

# Each kind of ignored whitespace appears both alone and beside meaningful changes.
printf 'head    value\nkeep\n' > tabs
printf 'tail\t\nkeep\n' > trailing
printf 'one\ntwo\n' > crlf
printf 'before\n\n\nafter\n' > blanks
printf '\t \n' > whitespace-only
printf 'same  \nchanged\n' > context
printf 'a b\n' > insert-space
printf 'same-token' > no-final-newline
printf 'final-lf\n' > final-lf
printf 'trailing-cr' > trailing-cr
printf 'alpha\n \nomega\n' > space-line
printf 'binary\000new\376\n' > binary
cat > blank-shape <<'EOF'
start
   
keep-before
keep-a
keep-b
keep-c
new-middle
keep-d
keep-e
keep-f
keep-g
keep-h
keep-i
keep-j
   
keep-k
new-tail
end-gap
 
end
EOF
git mv rename-old rename-new || exit 1
printf 'old rename payload\nline one changed\nline two\nline three\n' > rename-new

for opt in -w --ignore-all-space; do
  check "diff $opt mixed patch" diff "$opt"
  check "diff $opt stat" diff "$opt" --stat
  check "diff $opt numstat" diff "$opt" --numstat
  check "diff $opt shortstat" diff "$opt" --shortstat
  check "diff $opt name-only" diff "$opt" --name-only
  check "diff $opt name-status" diff "$opt" --name-status
  check "diff $opt raw" diff "$opt" --raw
  check "diff $opt exit-code" diff "$opt" --exit-code
  check "diff $opt quiet" diff "$opt" --quiet
done
for opt in -b --ignore-space-change --ignore-space-at-eol --ignore-cr-at-eol --ignore-blank-lines; do
  check "diff $opt mixed patch" diff "$opt"
  check "diff $opt stat" diff "$opt" --stat
  check "diff $opt numstat" diff "$opt" --numstat
  check "diff $opt name-status" diff "$opt" --name-status
done
check 'diff -wp' diff -wp
check 'diff -bU1' diff -bU1
check 'diff post-image context' diff -w -U2 -- context
check 'diff -w inserted whitespace ignored' diff -w -- insert-space
check 'diff -b inserted whitespace preserved' diff -b -- insert-space
check 'diff whitespace-only blank insertion' diff --ignore-blank-lines -- space-line
check 'diff -w blank insertion' diff -w -- space-line
check 'diff -w plus blank-line handling' diff -w --ignore-blank-lines -- space-line
for opt in -w -b --ignore-space-at-eol --ignore-cr-at-eol --ignore-blank-lines; do
  check "diff no-final-newline $opt" diff "$opt" -- no-final-newline
  check "diff final LF $opt" diff "$opt" -- final-lf
  check "diff trailing CR $opt" diff "$opt" -- trailing-cr
done
check 'diff ignored blank lines U0' diff --ignore-blank-lines -U0 -- blank-shape
check 'diff ignored blank lines U0 numstat' diff --ignore-blank-lines -U0 --numstat -- blank-shape
check 'diff ignored blank lines U2' diff --ignore-blank-lines -U2 -- blank-shape
check 'diff ignored blank lines U2 numstat' diff --ignore-blank-lines -U2 --numstat -- blank-shape
check 'diff ignored blank lines U3' diff --ignore-blank-lines -U3 -- blank-shape
check 'diff ignored blank lines U3 numstat' diff --ignore-blank-lines -U3 --numstat -- blank-shape
check 'diff whitespace and blank lines' diff -w --ignore-blank-lines -U2 -- blank-shape
check 'diff reverse' diff -R -w
check 'diff reverse names' diff -R -w --name-status
check 'diff color always' diff --color=always -w
check 'diff unified zero' diff -w -U0
check 'diff unified five' diff -w -U5
check 'diff rename detection' diff -w -M --summary
check 'diff rename names' diff -w -M --name-status
check 'diff binary whitespace mode' diff -w -- binary
check 'diff binary whitespace stat' diff -w --stat -- binary
check 'diff option precedence all-space then change' diff -w -b -- insert-space
check 'diff option precedence change then all-space' diff -b -w -- insert-space
check 'diff option precedence long forms' diff --ignore-all-space --ignore-space-change -- insert-space
for spec in 'all-space tabs' 'space-change trailing' 'space-at-eol trailing' \
  'cr-at-eol crlf' 'blank-lines blanks'; do
  # Intentional splitting supplies the option and path as separate arguments.
  set -- $spec
  opt=$1 path=$2
  case $opt in
    all-space) opt=-w ;;
    space-change) opt=-b ;;
    space-at-eol) opt=--ignore-space-at-eol ;;
    cr-at-eol) opt=--ignore-cr-at-eol ;;
    blank-lines) opt=--ignore-blank-lines ;;
  esac
  check "all-ignored $opt patch" diff "$opt" -- "$path"
  check "all-ignored $opt stat" diff "$opt" --stat -- "$path"
  check "all-ignored $opt numstat" diff "$opt" --numstat -- "$path"
  check "all-ignored $opt shortstat" diff "$opt" --shortstat -- "$path"
  check "all-ignored $opt name-only" diff "$opt" --name-only -- "$path"
  check "all-ignored $opt name-status" diff "$opt" --name-status -- "$path"
  check "all-ignored $opt raw" diff "$opt" --raw -- "$path"
  check "all-ignored $opt exit-code" diff "$opt" --exit-code -- "$path"
  check "all-ignored $opt quiet" diff "$opt" --quiet -- "$path"
done

# Index and committed-tree paths exercise the same comparison mode through callers.
git add -A || exit 1
for opt in -w -b --ignore-space-at-eol --ignore-cr-at-eol --ignore-blank-lines; do
  check "diff cached $opt patch" diff --cached "$opt"
  check "diff cached $opt numstat" diff --cached "$opt" --numstat
done
GIT_AUTHOR_DATE="1700000010 +0000" GIT_COMMITTER_DATE="1700000010 +0000" \
  git commit -qm change || exit 1
change=$(git rev-parse HEAD) || exit 1
check 'diff commit range' diff "$base" "$change" -w
check 'diff commit range name-status' diff "$base" "$change" -w --name-status
git switch -qc side "$change" || exit 1
printf 'merge base   value\nside shared\n' > merge-common
git add merge-common || exit 1
GIT_AUTHOR_DATE="1700000020 +0000" GIT_COMMITTER_DATE="1700000020 +0000" \
  git commit -qm side || exit 1
printf 'side parent\n' > merge-side
git add merge-side && GIT_AUTHOR_DATE="1700000025 +0000" GIT_COMMITTER_DATE="1700000025 +0000" \
  git commit -qm side || exit 1
git switch -q main || exit 1
printf 'merge base value\nmain shared\n' > merge-common
git add merge-common || exit 1
GIT_AUTHOR_DATE="1700000030 +0000" GIT_COMMITTER_DATE="1700000030 +0000" \
  git commit -qm main || exit 1
printf 'main parent\n' > merge-main
git add merge-main && GIT_AUTHOR_DATE="1700000035 +0000" GIT_COMMITTER_DATE="1700000035 +0000" \
  git commit -qm main || exit 1
git merge --no-commit side >/dev/null 2>&1
merge_rc=$?
[ "$merge_rc" -le 1 ] || exit 1
printf 'merge base  value\nmain shared\nside shared\n' > merge-common
git add merge-common || exit 1
GIT_AUTHOR_DATE="1700000040 +0000" GIT_COMMITTER_DATE="1700000040 +0000" \
  git commit -qm merge || exit 1
check 'log patch whitespace' log -p -w -1 "$change"
check 'log patch whitespace stat' log -p -b --stat -1 "$change"
check 'show patch whitespace' show -p --ignore-all-space "$change"
check 'show whitespace option' show -w "$change"
check 'show patch whitespace numstat' show --ignore-space-change --numstat "$change"
check 'log combined merge whitespace' log -p -c -w -1 HEAD
check 'log dense combined whitespace' log -p --cc -b -1 HEAD
check 'show combined merge whitespace' show -p -c -w HEAD
check 'show dense combined merge whitespace' show -p --cc -b HEAD

# no-index comparisons work outside repositories and return 1 for a difference.
printf 'a\tb\nleft\n' > "$out/left/file"
printf 'a    b\nright\n' > "$out/right/file"
printf 'key\tvalue\n' > "$out/left/ignored"
printf 'key   value\n' > "$out/right/ignored"
printf 'alpha\nomega\n' > "$out/left/blank"
printf 'alpha\n\nomega\n' > "$out/right/blank"
check 'diff no-index -w' diff --no-index -w "$out/left/file" "$out/right/file"
check 'diff no-index -b' diff --no-index -b "$out/left/file" "$out/right/file"
check 'diff no-index ignored-only patch' diff --no-index -w "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only stat' diff --no-index -w --stat "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only numstat' diff --no-index -w --numstat "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only shortstat' diff --no-index -w --shortstat "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only names' diff --no-index -w --name-only "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only status' diff --no-index -w --name-status "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only raw' diff --no-index -w --raw "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only quiet' diff --no-index -w --quiet "$out/left/ignored" "$out/right/ignored"
check 'diff no-index ignored-only exit-code' diff --no-index -w --exit-code "$out/left/ignored" "$out/right/ignored"
check 'diff no-index blank-only patch' diff --no-index --ignore-blank-lines "$out/left/blank" "$out/right/blank"
check 'diff no-index blank-only status' diff --no-index --ignore-blank-lines --name-status "$out/left/blank" "$out/right/blank"
check 'diff no-index blank-only quiet' diff --no-index --ignore-blank-lines --quiet "$out/left/blank" "$out/right/blank"
check 'diff no-index combined whitespace and blank' diff --no-index -w --ignore-blank-lines "$out/left/blank" "$out/right/blank"

printf 'diff-whitespace: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
