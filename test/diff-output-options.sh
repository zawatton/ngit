#!/bin/sh
# Compare Git and ngit output-oriented diff options.
# Usage: TMPDIR=/outside/repository sh test/diff-output-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
export TEST_DIFF_GRAPH=12
ngit="$root/bin/ngit"
repo="$out/repo"
mkdir -p "$repo" || exit 1
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-output-options: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  rm -f "$repo/go.out" "$out/go.out" "$out/no.out"
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  if [ -f "$repo/go.out" ]; then cp "$repo/go.out" "$out/go.out"; fi
  rm -f "$repo/go.out"
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ -f "$repo/go.out" ]; then cp "$repo/go.out" "$out/no.out"; fi
  files_equal=1
  if [ -f "$out/go.out" ] || [ -f "$out/no.out" ]; then
    cmp -s "$out/go.out" "$out/no.out" || files_equal=0
  fi
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne" && [ "$files_equal" = 1 ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
    if [ -f "$out/go.out" ] || [ -f "$out/no.out" ]; then
      diff "$out/go.out" "$out/no.out" | head -8
    fi
  fi
}
git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
mkdir -p src/sub emptydir docs "$out/outside" || exit 1
printf 'alpha\none\nkeep\n' > src/a.c
printf 'alpha\ntwo\nkeep\n' > src/b.c
printf 'old function() {\n  line 1;\n  line 2;\n  line 3;\n  line 4;\n  line 5;\n  line 6;\n  line 7;\n  line 8;\n  line 9;\n  return 1;\n}\n' > src/func.c
printf 'sub old\n' > src/sub/child.txt
 : > src/empty-old
printf 'binary\000base\n' > src/bin.dat
printf 'gone\n' > src/delete.txt
printf 'same\n' > src/rename-old.txt
printf 'left\n' > docs/left.txt
printf 'right\n' > docs/right.txt
git add -A && git commit -qm base || exit 1
printf 'alpha\nchanged\nkeep\nnew tail\n' > src/a.c
printf 'alpha\ntwo changed\nkeep\n' > src/b.c
printf 'new function() {\n  line 1;\n  line 2;\n  line 3;\n  line 4;\n  line 5 changed;\n  line 6;\n  line 7;\n  line 8;\n  line 9 changed;\n  return 2;\n}\n' > src/func.c
printf 'sub changed\n' > src/sub/child.txt
rm src/delete.txt || exit 1
mv src/rename-old.txt src/rename-new.txt || exit 1
mv src/empty-old src/empty-new || exit 1
printf 'binary\000changed\n' > src/bin.dat
printf 'new file\n' > src/new.txt
git add -A && git commit -qm second || exit 1
printf 'worktree extra\n' >> src/a.c
printf 'untracked\n' > src/untracked.txt
git add -N src/untracked.txt || exit 1

# Command prefixes and per-command configuration.
check 'diff default' diff
check 'diff path prefix' diff -- src/a.c
check 'command prefix -c' -c diff.statGraphWidth=12 diff --stat
check 'command prefix --config-env' --config-env=diff.statGraphWidth=TEST_DIFF_GRAPH diff --stat
check 'diff staged' diff --cached
check 'diff cached alias' diff --staged
check 'diff tree pair' diff HEAD~1 HEAD
check 'diff index tree' diff HEAD
check 'config diff.statGraphWidth' -c diff.statGraphWidth=12 diff --stat
check 'config diff.statNameWidth' -c diff.statNameWidth=8 diff --stat
check 'config diff.dirstat' -c diff.dirstat=files diff --dirstat

# Widths and summary/stat formats.
for w in 0 2 3 8 16 40 80 120; do
  check "stat width $w" diff --stat="$w" HEAD~1 HEAD
  check "stat graph width $w" diff --stat-graph-width="$w" HEAD~1 HEAD
  check "stat name width $w" diff --stat-name-width="$w" HEAD~1 HEAD
done
# Git 2.47.3 can read beyond the terminating NUL when stat-name-width is 1;
# its observed ellipsis suffix depends on allocator layout, so omit that row.
for n in 0 1 2 4 20; do check "stat count $n" diff --stat-count="$n" --stat HEAD~1 HEAD; done
for spec in '12' '12,4' '12,,1' ',4,1' '12,4,1' '0,0,0'; do
  check "stat W,N,C $spec" diff "--stat=$spec" HEAD~1 HEAD
done
check 'shortstat' diff --shortstat HEAD~1 HEAD
check 'numstat' diff --numstat HEAD~1 HEAD
check 'dirstat default' diff --dirstat HEAD~1 HEAD
check 'dirstat files' diff --dirstat=files HEAD~1 HEAD
check 'dirstat lines' diff --dirstat=lines HEAD~1 HEAD
check 'dirstat cumulative' diff --dirstat=cumulative HEAD~1 HEAD
check 'dirstat parameter pair' diff --dirstat=files,10,cumulative HEAD~1 HEAD
check 'summary' diff --summary HEAD~1 HEAD
check 'compact summary' diff --compact-summary HEAD~1 HEAD
check 'stat and numstat' diff --stat --numstat HEAD~1 HEAD
check 'stat redirected output file' diff --output=go.out --stat HEAD~1 HEAD
check 'patch redirected output file' diff --output=go.out HEAD~1 HEAD
check 'output redirected with name only' diff --output=go.out --name-only HEAD~1 HEAD

# Check and highlight behavior.
for opt in --check --ws-error-highlight=all --ws-error-highlight=default --ws-error-highlight=none --ws-error-highlight=old,new; do
  check "check/highlight $opt" diff "$opt" HEAD~1 HEAD
done
check 'check plus stat' diff --check --stat HEAD~1 HEAD
check 'check staged' diff --cached --check
check 'check path' diff --check HEAD~1 HEAD -- src/a.c
check 'highlight with color never' diff --color=never --ws-error-highlight=all HEAD~1 HEAD
check 'highlight old only' diff --ws-error-highlight=old HEAD~1 HEAD
check 'highlight new only' diff --ws-error-highlight=new HEAD~1 HEAD
check 'highlight bright color' diff --color=always --ws-error-highlight=all HEAD~1 HEAD
check 'highlight colored new and old' diff --color=always --ws-error-highlight=old,new HEAD~1 HEAD
check 'ITA invisible index' diff --ita-invisible-in-index -- src/untracked.txt
check 'ITA visible index' diff --ita-visible-in-index -- src/untracked.txt
check 'ITA invisible index cached' diff --cached --ita-invisible-in-index
check 'ITA visible index cached' diff --cached --ita-visible-in-index
printf 'working trailing space   \n' >> src/a.c
check 'check whitespace error in worktree' diff --check
check 'highlight whitespace error' diff --ws-error-highlight=all
sed -i '$d' src/a.c || exit 1
check 'output indicator new' diff --output-indicator-new='>' HEAD~1 HEAD -- src/a.c
check 'output indicator old' diff --output-indicator-old='<' HEAD~1 HEAD -- src/a.c
check 'output indicator context' diff --output-indicator-context='=' HEAD~1 HEAD -- src/a.c
for prefix in src/ dst/ left/ 'prefix with spaces/'; do
  check "source prefix $prefix" diff "--src-prefix=$prefix" HEAD~1 HEAD -- src/a.c
  check "destination prefix $prefix" diff "--dst-prefix=$prefix" HEAD~1 HEAD -- src/a.c
done
check 'line prefix' diff --line-prefix='> ' HEAD~1 HEAD -- src/a.c
check 'line prefix with stat' diff --line-prefix='> ' --stat HEAD~1 HEAD
check 'separate output option' diff --output go.out --stat HEAD~1 HEAD
printf 'outside left\n' > "$out/outside/left"
printf 'outside right\n' > "$out/outside/right"
check 'no-index output' diff --no-index "$out/outside/left" "$out/outside/right"
check 'no-index stat' diff --no-index --stat "$out/outside/left" "$out/outside/right"
check 'no-index line prefix' diff --no-index --line-prefix='> ' "$out/outside/left" "$out/outside/right"

# Function context, inter-hunk context and deletion/rename presentation.
for n in 0 1 2 5 10; do
  check "unified $n" diff -U"$n" HEAD~1 HEAD -- src/func.c
  check "inter-hunk $n" diff --inter-hunk-context="$n" HEAD~1 HEAD -- src/func.c
done
check 'function context' diff --function-context HEAD~1 HEAD -- src/func.c
check 'function context short' diff -W HEAD~1 HEAD -- src/func.c
check 'separated edits inter-hunk 0' diff --inter-hunk-context=0 HEAD~1 HEAD -- src/func.c
check 'separated edits inter-hunk 3' diff --inter-hunk-context=3 HEAD~1 HEAD -- src/func.c
check 'deletion output' diff --diff-filter=D HEAD~1 HEAD
check 'rename detection' diff -M HEAD~1 HEAD
check 'rename summary' diff --summary -M HEAD~1 HEAD
check 'rename empty' diff --find-renames --rename-empty HEAD~1 HEAD
check 'no rename empty' diff --find-renames --no-rename-empty HEAD~1 HEAD
check 'empty rename summary' diff --summary --find-renames HEAD~1 HEAD
check 'binary text mode' diff --text HEAD~1 HEAD -- src/bin.dat
check 'binary normal mode' diff HEAD~1 HEAD -- src/bin.dat
check 'irreversible deletion' diff --irreversible-delete HEAD~1 HEAD -- src/delete.txt
check 'diff filter all' diff '--diff-filter=*' HEAD~1 HEAD
check 'intent to add diffstat' diff --stat -- src/untracked.txt
check 'intent to add numstat' diff --numstat -- src/untracked.txt

# Pickaxe, find-object, rotation and skipping.
for term in alpha changed function absent 'return 2'; do
  check "pickaxe S $term" diff -S"$term" HEAD~1 HEAD
  check "pickaxe G $term" diff -G"$term" HEAD~1 HEAD
done
check 'pickaxe all' diff -Salpha --pickaxe-all HEAD~1 HEAD
check 'pickaxe regex' diff -S'line [59]' --pickaxe-regex HEAD~1 HEAD
check 'pickaxe regex G' diff -G'line [59]' HEAD~1 HEAD
blob=$(git rev-parse HEAD:src/a.c) || exit 1
check 'find object bare' diff --find-object="$blob" HEAD~1 HEAD
check 'find object missing' diff --find-object=0000000000000000000000000000000000000000 HEAD~1 HEAD
check 'rotate to source' diff --rotate-to=src/a.c HEAD~1 HEAD
check 'rotate to docs' diff --rotate-to=docs/left.txt HEAD~1 HEAD
check 'skip to first changed path' diff --skip-to=src/a.c HEAD~1 HEAD
check 'skip to rename destination' diff --skip-to=src/rename-new.txt HEAD~1 HEAD
check 'skip to deleted path' diff --skip-to=src/delete.txt HEAD~1 HEAD

# Submodules, ignored files, intent-to-add and filters.
check 'submodule diff format' -c diff.submodule=short diff HEAD~1 HEAD
check 'submodule log format' -c diff.submodule=log diff HEAD~1 HEAD
check 'submodule no format' -c diff.submodule=diff diff HEAD~1 HEAD
check 'ignore submodules all' diff --ignore-submodules=all HEAD~1 HEAD
check 'ignore submodules dirty' diff --ignore-submodules=dirty HEAD~1 HEAD
check 'ignore submodules untracked' diff --ignore-submodules=untracked HEAD~1 HEAD
printf 'src/untracked.txt\n' > .gitignore
check 'ignore untracked standard' diff --no-index /dev/null .gitignore
check 'no external diff' diff --no-ext-diff HEAD~1 HEAD
check 'external diff enable' diff --ext-diff HEAD~1 HEAD
check 'text force' diff --text HEAD~1 HEAD
check 'no text force' diff --no-text HEAD~1 HEAD
check 'textconv enabled' -c diff.src.textconv=cat diff HEAD~1 HEAD
check 'textconv disabled' diff --no-textconv HEAD~1 HEAD
check 'diff filter added' diff --diff-filter=A HEAD~1 HEAD
check 'diff filter modified' diff --diff-filter=M HEAD~1 HEAD
check 'diff filter deletion and rename' diff --diff-filter=DR HEAD~1 HEAD
check 'diff filter exclude added' diff --diff-filter=ad HEAD~1 HEAD

# Accepted --no-* spellings paired with their positive forms. Git 2.47.3
# rejects --no-stat, --no-shortstat, --no-numstat, --no-summary, --no-dirstat,
# --no-cumulative and --no-check, so they are intentionally excluded.
for pair in \
  '--text --no-text' '--ext-diff --no-ext-diff' '--textconv --no-textconv' \
  '--function-context --no-function-context' '--find-renames --no-renames' \
  '--find-renames --no-rename-empty' '--compact-summary --no-compact-summary' \
  '--ita-invisible-in-index --ita-visible-in-index'; do
  # Pair each flag separately as well as in opposing order.
  set -- $pair
  a=$1 b=$2
  check "no variant $a" diff "$a" HEAD~1 HEAD
  check "no variant $b" diff "$b" HEAD~1 HEAD
  check "opposed variants $a $b" diff "$a" "$b" HEAD~1 HEAD
  check "opposed variants $b $a" diff "$b" "$a" HEAD~1 HEAD
done

echo "diff-output-options: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
