#!/bin/sh
# Compare cover-letter diff option behavior byte-for-byte with Git.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Cover GIT_AUTHOR_EMAIL=cover@example.com
export GIT_COMMITTER_NAME=Cover GIT_COMMITTER_EMAIL=cover@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"
git init -q -b main "$out/repo" && cd "$out/repo" || exit 1
mkdir -p deep/with/a/very/long/path/name
printf 'first\nsecond\n' > deep/with/a/very/long/path/name/long-file-name.txt
printf '\000\001\002\003' > binary.bin
printf 'old name\n' > rename-source
printf 'unicode\n' > "$(printf '非ASCII-path')"
git add . && git commit -qm base
printf 'third\n' >> deep/with/a/very/long/path/name/long-file-name.txt
git mv rename-source 'renamed destination'
printf '\004\005\006' >> binary.bin
printf 'more\n' >> "$(printf '非ASCII-path')"
git add . && git commit -qm 'rename binary and text changes'
printf 'extra\n' > another-file && git add another-file && git commit -qm 'add another file'

pass=0 fail=0
check() {
  label=$1; shift
  git format-patch --stdout --cover-letter -2 "$@" >"$out/git" 2>&1; gs=$?
  "$ngit" format-patch --stdout --cover-letter -2 "$@" >"$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL stdout $label"
    head -3 "$out/ngit"
    diff -u "$out/git" "$out/ngit" | head -10
  fi
}
check_dir() {
  label=$1; shift
  rm -rf "$out/git-dir" "$out/ngit-dir"
  git format-patch -o "$out/git-dir" --cover-letter -2 "$@" >"$out/git-list" 2>&1; gs=$?
  "$ngit" format-patch -o "$out/ngit-dir" --cover-letter -2 "$@" >"$out/ngit-list" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && diff -r "$out/git-dir" "$out/ngit-dir" >/dev/null; then pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL directory $label"
    diff -r "$out/git-dir" "$out/ngit-dir" | head -10
  fi
}
for opts in \
  '--stat' '--stat=60' '--stat=60,20,2' '--stat-width=50' \
  '--stat-name-width=18' '--stat-graph-width=10' '--stat-count=1' \
  '--compact-summary' '--summary' '--numstat' '--shortstat' '--dirstat' \
  '--dirstat=files,10' '--cumulative' '--dirstat-by-file' \
  '-p' '--no-stat' '-a' '--text' '--minimal' '--patience' '--histogram' \
  '--diff-algorithm=minimal' '--diff-algorithm=patience' \
  '--diff-algorithm=histogram' '--color=always' '--color-moved' \
  '--color-moved=plain' '--word-diff' '--word-diff=color' \
  '--word-diff=porcelain' '--ignore-matching-lines=first'; do
  # shellcheck disable=SC2086
  check "$opts" $opts
  # shellcheck disable=SC2086
  check_dir "$opts" $opts
done
for opts in '--stat --compact-summary' '--stat --stat-count=1' \
  '--color=always --stat' '--color=always --word-diff=color' \
  '-M --stat' '--numstat --summary' '-p --stat-width=55' \
  '--stat=55,18,2' '--stat-width=44 --stat-graph-width=9' \
  '--stat-name-width=20 --compact-summary' '--dirstat --summary' \
  '--text --diff-algorithm=patience' '--color-moved=plain --stat'; do
  # shellcheck disable=SC2086
  check "$opts" $opts
  # shellcheck disable=SC2086
  check_dir "$opts" $opts
done
check 'pathspec' -- 'deep/with/a/very/long/path/name/long-file-name.txt'
check_dir 'pathspec' -- 'deep/with/a/very/long/path/name/long-file-name.txt'
check 'multiple pathspecs' -- 'binary.bin' 'renamed destination' "$(printf '非ASCII-path')"
check_dir 'multiple pathspecs' -- 'binary.bin' 'renamed destination' "$(printf '非ASCII-path')"

# Allowed options not covered above, the separated stat forms, -I, config
# routes, and last round's series options.
for opts in '-Ifirst' '-I first' '--no-compact-summary' '--indent-heuristic' \
  '--no-indent-heuristic' '--no-text' '--word-diff=none' '--color=never' \
  '--color=auto' '--color-moved=zebra' '--color-moved=blocks' \
  '--color-moved=dimmed-zebra' '--stat-width 40' '--stat-count 1' \
  '--stat=40 --no-thread' '--stat=40 --base=HEAD~2' '--numstat --start-number=4' \
  '--stat --numbered-files'; do
  # shellcheck disable=SC2086
  check "$opts" $opts
  # shellcheck disable=SC2086
  check_dir "$opts" $opts
done
check_cfg() {
  cfg=$1; shift
  git -c "$cfg" format-patch --stdout --cover-letter -2 "$@" >"$out/git" 2>&1; gs=$?
  "$ngit" -c "$cfg" format-patch --stdout --cover-letter -2 "$@" >"$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL config $cfg $*"; diff -u "$out/git" "$out/ngit" | head -10; fi
}
# cmd_format_patch ignores diff.statNameWidth/statGraphWidth (no
# init_diffstat_widths), also in the patches' --stat.
for cfg in format.coverLetter=true color.ui=always diff.colorMoved=zebra \
  diff.statGraphWidth=2 diff.statNameWidth=8 diff.algorithm=patience; do
  check_cfg "$cfg"
  check_cfg "$cfg" --stat
done
# Options whose cover-letter effect is not ported must fail loudly.
for opt in -U1 --unified=1 --full-index --binary --abbrev=8 --relative -w \
  --ignore-all-space -W --no-prefix --inter-hunk-context=2; do
  "$ngit" format-patch --stdout --cover-letter -2 "$opt" >"$out/ngit" 2>"$out/err"; ns=$?
  if [ "$ns" != 0 ] && [ ! -s "$out/ngit" ] && [ -s "$out/err" ]; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL refusal $opt (status $ns)"; fi
done
echo "format-patch-cover-diff: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
