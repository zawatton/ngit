#!/bin/sh
# Compare format-patch diff option behavior byte-for-byte with Git.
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
printf 'left\nright\n' > space-only.txt
printf '\000\001\002\003' > binary.bin
printf 'old name\n' > rename-source
printf 'unicode\n' > "$(printf '非ASCII-path')"
git add . && git commit -qm base
printf 'third\n' >> deep/with/a/very/long/path/name/long-file-name.txt
printf 'left \r\nright\r\n' > crlf.txt
printf 'left \nright\n' > space-only.txt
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
check_error() {
  opt=$1
  git format-patch --stdout -1 "$opt" >"$out/git" 2>&1; gs=$?
  "$ngit" format-patch --stdout -1 "$opt" >"$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL error $opt (git $gs, ngit $ns)"; diff -u "$out/git" "$out/ngit" | head -8; fi
}
for opts in \
  '-U0' '-U1' '-U5' '--unified=2' '--full-index' '--no-full-index' \
  '--binary' '--no-binary' '--abbrev' '--abbrev=8' '--no-abbrev' \
  '--relative' '--relative=deep' '--no-relative' '-w' '-b' \
  '--ignore-all-space' '--ignore-space-change' '--ignore-space-at-eol' \
  '--ignore-cr-at-eol' '--ignore-blank-lines' \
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
(cd deep && check 'relative from subdirectory' --relative)
(cd deep && check_dir 'relative from subdirectory' --relative)
for opt in -Ubad --unified=bad --full-index=value --binary=value \
  --no-binary=value --no-abbrev=value; do check_error "$opt"; done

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
# Unsupported options still fail loudly.
for opt in -W --no-prefix --inter-hunk-context=2; do
  "$ngit" format-patch --stdout --cover-letter -2 "$opt" >"$out/ngit" 2>"$out/err"; ns=$?
  if [ "$ns" != 0 ] && [ ! -s "$out/ngit" ] && [ -s "$out/err" ]; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL refusal $opt (status $ns)"; fi
done
# diff.c relative rules (diff_opt_relative keeps <path> verbatim, the
# filter runs before rename detection, strip_prefix drops one slash),
# diff.relative with command-line precedence, and -U without a value.
git init -q -b main "$out/rel" && cd "$out/rel" || exit 1
mkdir -p sub/deep other
printf 'a\nb\nc\nd\ne\nf\ng\nh\ni\nj\n' > sub/f.txt
printf 'x\ny\n' > other/w.txt
echo top > top.txt
git add . && git commit -qm base
sed 's/e/E/; s/j/J/' sub/f.txt > sub/f.tmp && mv sub/f.tmp sub/f.txt
echo t2 >> top.txt && echo n > sub/deep/new.txt
git add . && git commit -qm two
git mv other/w.txt sub/w2.txt && git commit -qm 'cross-boundary rename'
echo extra > sub/sx.txt && git add . && git commit -qm sx
check_rel() {
  dir=$1; shift
  (cd "$dir" && git "$@") >"$out/git" 2>&1; gs=$?
  (cd "$dir" && "$ngit" "$@") >"$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL [$dir] $*"; diff -u "$out/git" "$out/ngit" | head -10; fi
}
r="$out/rel"
for opts in '--relative=su --stat' '--relative=./sub' '--relative=sub/' \
  '--relative=sub --stat --summary' '--relative=sub -M --stat' \
  '--relative=sub --cover-letter --stat' '--relative=sub/deep' '--relative=' \
  '-U' '--unified' '-U1 --stat' '-U0 --numstat' '-U2 --cover-letter'; do
  # shellcheck disable=SC2086
  check_rel "$r" format-patch --stdout $opts -4
done
for dir in "$r/sub" "$r/sub/deep"; do
  check_rel "$dir" format-patch --stdout --relative -4
  check_rel "$dir" format-patch --stdout --relative --stat -4
done
for dir in "$r" "$r/sub" "$r/sub/deep"; do
  for opts in '' '--relative' '--no-relative' '--stat' '--relative=sub --stat' \
    '--cover-letter' '--no-relative --stat'; do
    # shellcheck disable=SC2086
    check_rel "$dir" -c diff.relative=true format-patch --stdout $opts -4
  done
  check_rel "$dir" -c diff.relative=false format-patch --stdout --stat -4
  check_rel "$dir" -c diff.relative=true -c diff.relative=false format-patch --stdout -4
done
# xdl_emit_diff hunk walk: with a small context and a separate next hunk
# the line loop used to walk into the next group and never end.
for cmd in 'diff -U0 --inter-hunk-context=1 HEAD~3 HEAD~2' \
  'diff -U0 --inter-hunk-context=0 HEAD~3 HEAD~2' \
  'log -p -U0 --inter-hunk-context=1 -1 HEAD~2' \
  'format-patch --stdout -U0 --inter-hunk-context=1 -4' \
  'format-patch --stdout -U1 --inter-hunk-context=3 -4'; do
  # shellcheck disable=SC2086
  (cd "$r" && git $cmd) >"$out/git" 2>&1; gs=$?
  # shellcheck disable=SC2086
  (cd "$r" && timeout 120 "$ngit" $cmd) >"$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL (status $ns) $cmd"; diff -u "$out/git" "$out/ngit" | head -8; fi
done
for opts in '-U0 --word-diff' '-U1 --color=always --color-moved' '-U0 -SE' \
  '--unified=5 --notes' '-U0 --summary --stat' '-U1 --no-prefix' \
  '-U0 --cover-letter --stat' '-U1 -M --stat'; do
  # shellcheck disable=SC2086
  check_rel "$r" format-patch --stdout $opts -4
done
# -W with an explicit -U is not ported (ngit diff -U0 -W differs too).
for opts in '-U0 -W' '-W --unified=5'; do
  # shellcheck disable=SC2086
  (cd "$r" && "$ngit" format-patch --stdout $opts -4) >"$out/ngit" 2>"$out/err"; ns=$?
  if [ "$ns" != 0 ] && [ ! -s "$out/ngit" ] && [ -s "$out/err" ]; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL refusal $opts (status $ns)"; fi
done
# diff_flush: only stat, shortstat, numstat and dirstat by lines count
# toward the patch separator; --dirstat alone is noncumulative (a nested
# directory's share is not added to its parent).  diff.dirstat is read
# before the command line; a bad value only warns, keeping what parsed.
for cfg in '' diff.dirstat=lines diff.dirstat=files,0 diff.dirstat=cumulative \
  diff.dirstat=bogus diff.dirstat=lines,5x,bogus; do
  for cmd in 'format-patch --stdout -4' 'format-patch --stdout --cover-letter -4' \
    'diff HEAD~3 HEAD~2' 'log -3' 'show HEAD~2' 'log --graph -3'; do
    for opts in '--dirstat' '--dirstat -p' '--dirstat=files' '--cumulative' \
      '--dirstat --stat' '--dirstat --summary' '--dirstat=lines' '--stat'; do
      case $cmd in format-patch*) ;; *) case $opts in *-p*) ;; *) opts="$opts -p" ;; esac ;; esac
      # shellcheck disable=SC2086
      if [ -n "$cfg" ]; then check_rel "$r" -c "$cfg" $cmd $opts
      else check_rel "$r" $cmd $opts; fi
    done
  done
done
check_rel "$r" diff --dirstat=bogus,x5 HEAD~3 HEAD~2
for cfg in '' diff.dirstat=lines diff.dirstat=bogus; do
  for opts in '--dirstat -p' '--dirstat=files -p' '--dirstat=lines -p' '--dirstat --raw -p' \
    '--dirstat --numstat -p' '--stat'; do
    # shellcheck disable=SC2086
    if [ -n "$cfg" ]; then check_rel "$r" -c "$cfg" diff --no-index $opts sub/f.txt top.txt
    else check_rel "$r" diff --no-index $opts sub/f.txt top.txt; fi
  done
done
check_rel "$r" diff --dirstat=5x HEAD~3 HEAD~2
# diff.context / diff.interHunkContext (git_diff_ui_config): defaults for
# diff, log, show, stash show -p, format-patch and diff --no-index; -U<n>
# and --inter-hunk-context override, a bare -U keeps them.  Every
# occurrence is parsed in order; a negative value is a bad variable.
git init -q -b main "$out/ctx" && cd "$out/ctx" || exit 1
i=1; while [ $i -le 40 ]; do echo "line $i"; i=$((i + 1)); done > f.txt
cp f.txt g.txt && git add . && git commit -qm base
sed 's/^line 5$/L5/; s/^line 12$/L12/; s/^line 30$/L30/' f.txt > f.tmp && mv f.tmp f.txt
git commit -qam two
sed 's/^line 7$/L7/; s/^line 20$/L20/' f.txt > f.tmp && mv f.tmp f.txt
c="$out/ctx"
# Hunks 12..30 are 17 lines apart, 7..20 are 12: interHunkContext=20 merges
# them (10 would not, at the default context).
for cfg in '' diff.context=0 diff.context=1 diff.context=5 diff.interHunkContext=20 \
  diff.context=-1 diff.context=x diff.interHunkContext=-1; do
  for cmd in 'diff HEAD~ HEAD' 'diff' 'log -p -1' 'show --stat -p' 'format-patch --stdout -1' \
    'diff --no-index f.txt g.txt' 'diff -U2 HEAD~ HEAD' 'diff -U HEAD~ HEAD' 'log -1 -U' \
    'format-patch --stdout -1 -U2' 'diff --inter-hunk-context=0 HEAD~ HEAD' 'log --oneline -1'; do
    # shellcheck disable=SC2086
    if [ -n "$cfg" ]; then check_rel "$c" -c "$cfg" $cmd
    else check_rel "$c" $cmd; fi
  done
done
check_rel "$c" -c diff.context=2 -c diff.context=0 diff HEAD~ HEAD
for cmd in 'diff HEAD~ HEAD' 'log -p -1' 'log -p -1 --inter-hunk-context=0' \
  'format-patch --stdout -1' 'format-patch --stdout -1 --inter-hunk-context=0' \
  'diff --no-index f.txt g.txt'; do
  # shellcheck disable=SC2086
  check_rel "$c" -c diff.context=1 -c diff.interHunkContext=5 $cmd
done
(cd "$c" && git stash -q) || exit 1
for cfg in diff.context=1 diff.context=x diff.interHunkContext=20; do
  check_rel "$c" -c "$cfg" stash show -p
  check_rel "$c" -c "$cfg" stash show
done
printf '[diff]\n\tcontext = -2\n' > "$out/badctx"
for cmd in 'diff HEAD~ HEAD' 'log -1 --oneline' 'format-patch --stdout -1'; do
  # shellcheck disable=SC2086
  GIT_CONFIG_GLOBAL="$out/badctx" check_rel "$c" $cmd
done
(cd "$c" && git config diff.context -4) || exit 1
check_rel "$c" diff HEAD~ HEAD
check_rel "$c" log -1 --oneline
(cd "$c" && git config --unset diff.context) || exit 1
(cd "$c" && "$ngit" -c diff.context=1 format-patch --stdout -W -1) >"$out/ngit" 2>"$out/err"; ns=$?
if [ "$ns" != 0 ] && [ ! -s "$out/ngit" ] && [ -s "$out/err" ]; then pass=$((pass + 1))
else fail=$((fail + 1)); echo "FAIL refusal -W with diff.context (status $ns)"; fi
echo "format-patch-diff-options: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
