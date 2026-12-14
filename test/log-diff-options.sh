#!/bin/sh
# Compare Git and ngit diff options as used by log, show and format-patch.
# Usage: TMPDIR=/outside/repository sh test/log-diff-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the NeLisp executable}"
: "${NGIT_NELISP_ROOT:?set NGIT_NELISP_ROOT to the NeLisp source tree}"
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
export TEST_DIFF_GRAPH=12
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "log-diff-options: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  rm -f "$repo/result.out" "$out/git.out" "$out/ngit.out"
  git "$@" >"$out/git" 2>"$out/ge"; gr=$?
  if [ -f "$repo/result.out" ]; then cp "$repo/result.out" "$out/git.out"; fi
  rm -f "$repo/result.out"
  "$ngit" "$@" >"$out/ngit" 2>"$out/ne"; nr=$?
  if [ -f "$repo/result.out" ]; then cp "$repo/result.out" "$out/ngit.out"; fi
  files_equal=1
  if [ -f "$out/git.out" ] || [ -f "$out/ngit.out" ]; then
    cmp -s "$out/git.out" "$out/ngit.out" || files_equal=0
  fi
  if [ "$gr" = "$nr" ] && cmp -s "$out/git" "$out/ngit" && cmp -s "$out/ge" "$out/ne" && [ "$files_equal" = 1 ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); printf 'FAIL %s: %s (exit %s/%s)\n' "$label" "$*" "$gr" "$nr"
    diff "$out/git" "$out/ngit" | head -8
    diff "$out/ge" "$out/ne" | head -6
    if [ -f "$out/git.out" ] || [ -f "$out/ngit.out" ]; then diff "$out/git.out" "$out/ngit.out" | head -8; fi
  fi
}

git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
mkdir -p src/sub docs || exit 1
printf 'alpha\none\nkeep\n' >src/a.c
printf 'alpha\ntwo\nkeep\n' >src/b.c
printf 'old function() {\n  one;\n  two;\n  three;\n  four;\n  five;\n  six;\n  seven;\n  eight;\n  nine;\n  return 1;\n}\n' >src/func.c
printf 'gone\n' >src/delete.txt
printf 'rename payload\n' >src/rename-old.txt
: >src/empty-old
printf 'binary\000base\n' >src/bin.dat
printf 'left\n' >docs/left.txt
git add -A && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1
git switch -qc side || exit 1
printf 'side branch\n' >src/side.txt
git add -A && GIT_AUTHOR_DATE="1700000010 +0000" GIT_COMMITTER_DATE="1700000010 +0000" git commit -qm side || exit 1
git switch -q main || exit 1
printf 'alpha\nchanged\nkeep\nnew tail\n' >src/a.c
printf 'alpha\ntwo changed\nkeep\n' >src/b.c
printf 'new function() {\n  one;\n  two;\n  three changed;\n  four;\n  five;\n  six;\n  seven changed;\n  eight;\n  nine;\n  return 2;\n}\n' >src/func.c
rm src/delete.txt || exit 1
mv src/rename-old.txt src/rename-new.txt || exit 1
mv src/empty-old src/empty-new || exit 1
printf 'binary\000changed\n' >src/bin.dat
printf 'right\n' >docs/right.txt
printf 'whitespace error   \n' >docs/space.txt
git add -A && GIT_AUTHOR_DATE="1700000020 +0000" GIT_COMMITTER_DATE="1700000020 +0000" git commit -qm change || exit 1
change=$(git rev-parse HEAD) || exit 1
GIT_AUTHOR_DATE="1700000030 +0000" GIT_COMMITTER_DATE="1700000030 +0000" git merge -qm merge side || exit 1
merge=$(git rev-parse HEAD) || exit 1
# Construct a real changed gitlink using commits already present in this repository.
git update-index --add --cacheinfo "160000,$base,modules/sample" || exit 1
git commit -qm 'gitlink base' || exit 1
gitlink_base=$(git rev-parse HEAD) || exit 1
git update-index --cacheinfo "160000,$change,modules/sample" || exit 1
git commit -qm 'gitlink update' || exit 1
gitlink_change=$(git rev-parse HEAD) || exit 1
export GIT_PAGER=cat PAGER=cat

# All five command surfaces, including graph output and merge-parent output.
for cmd in 'log -1' 'log -p -1' 'log --stat -1' 'show' 'format-patch --stdout -1'; do
  # These fixed command words intentionally undergo shell splitting.
  # shellcheck disable=SC2086
  check "surface $cmd" $cmd "$change"
done
check 'graph history' log --graph --oneline "$merge"
check 'graph patch with line prefix' log --graph --line-prefix='> ' -p "$merge"
check 'graph merge parents patch' log --graph -m -p "$merge"
check 'merge show patch' show -m -p "$merge"
check 'format-patch selected change' format-patch --stdout -1 "$change"

# Output names, prefixes, line markers, and file redirection (bytes checked too).
for opt in --src-prefix=src/ --src-prefix=left/ --dst-prefix=dst/ --dst-prefix=right/ --no-prefix --default-prefix \
  --output-indicator-new='>' --output-indicator-old='<' --output-indicator-context='='; do
  check "prefix/indicator patch $opt" log -p "$opt" "$change"
  check "prefix/indicator show $opt" show -p "$opt" "$change"
  check "prefix/indicator mail $opt" format-patch --stdout "$opt" -1 "$change"
done
for lp in '> ' 'LOG: ' 'graph> '; do
  check "line prefix log $lp" log --line-prefix="$lp" -p "$change"
  check "line prefix graph $lp" log --graph --line-prefix="$lp" --oneline "$merge"
  check "line prefix show $lp" show --line-prefix="$lp" -p "$change"
  check "line prefix format-patch $lp" format-patch --stdout --line-prefix="$lp" -1 "$change"
done
check 'output file patch log' log --output=result.out -p "$change"
check 'output file stat log' log --output=result.out --stat "$change"
check 'output file patch show' show --output=result.out -p "$change"
check 'output file patch format' format-patch --output=result.out -1 "$change"
check 'output missing parent' log --output=missing/result.out -p "$change"
check 'output directory as file' log --output=docs -p "$change"
check 'invalid stat width exit' log --stat-width=not-a-number "$change"
check 'invalid highlight exit' log --ws-error-highlight=bogus "$change"

# Stat sizing, summaries, dirstat modes and cumulative accounting.
for w in 0 2 8 16 40 80; do
  check "stat log --stat=$w" log "--stat=$w" "$change"
  check "stat show --stat=$w" show "--stat=$w" "$change"
  check "stat mail --stat=$w" format-patch --stdout "--stat=$w" -1 "$change"
  check "stat log --stat-graph-width=$w" log "--stat-graph-width=$w" "$change"
  check "stat show --stat-graph-width=$w" show "--stat-graph-width=$w" "$change"
  check "stat mail --stat-graph-width=$w" format-patch --stdout "--stat-graph-width=$w" -1 "$change"
  # Git 2.47.3 stat-name-width=2 has allocator-dependent garbage in output.
  if [ "$w" -ne 2 ]; then
    check "stat log --stat-name-width=$w" log "--stat-name-width=$w" "$change"
    check "stat show --stat-name-width=$w" show "--stat-name-width=$w" "$change"
    check "stat mail --stat-name-width=$w" format-patch --stdout "--stat-name-width=$w" -1 "$change"
  fi
done
for spec in 12 12,4 12,,1 ,4,1 12,4,1 0,0,0; do
  check "stat composite log $spec" log "--stat=$spec" "$change"
  check "stat composite show $spec" show "--stat=$spec" "$change"
  check "stat composite mail $spec" format-patch --stdout "--stat=$spec" -1 "$change"
done
for n in 0 1 2 4 20; do
  check "stat count log $n" log --stat-count="$n" "$change"
  check "stat count show $n" show --stat-count="$n" "$change"
done
check 'show stat width separate operand' show --stat-width 40 "$change"
check 'show stat count separate operand' show --stat-count 0 "$change"
for opt in --compact-summary --no-compact-summary --dirstat --dirstat=files --dirstat=lines \
  --dirstat=cumulative --dirstat=files,10,cumulative --dirstat=0 --dirstat=20,files \
  --dirstat=files,0,cumulative --cumulative; do
  check "summary log $opt" log "$opt" "$change"
  check "summary show $opt" show "$opt" "$change"
  check "summary mail $opt" format-patch --stdout "$opt" -1 "$change"
done

# Whitespace, function context, and hunk joining.
for opt in --check --ws-error-highlight=all --ws-error-highlight=default --ws-error-highlight=none --ws-error-highlight=old,new; do
  check "whitespace log $opt" log "$opt" "$change"
  check "whitespace show $opt" show "$opt" "$change"
  check "whitespace mail $opt" format-patch --stdout "$opt" -1 "$change"
done
check 'trailing whitespace check log' log --check "$change"
check 'trailing whitespace check show' show --check "$change"
check 'trailing whitespace check mail' format-patch --stdout --check -1 "$change"
check 'trailing whitespace check across commits' log --check --first-parent -3 "$merge"
check 'colored whitespace highlight' log --color=always --ws-error-highlight=all -p "$change"
check 'uncolored whitespace highlight' log --color=never --ws-error-highlight=all -p "$change"
for n in 0 1 2 4 8; do
  check "inter hunk log $n" log --inter-hunk-context="$n" -p "$change"
  check "inter hunk show $n" show --inter-hunk-context="$n" -p "$change"
  check "inter hunk mail $n" format-patch --stdout --inter-hunk-context="$n" -1 "$change"
done
check 'function context log -W' log -W "$change" -- src/func.c
check 'function context log long' log --function-context "$change" -- src/func.c
check 'function context show' show -W "$change" -- src/func.c
check 'function context mail' format-patch --stdout -W -1 "$change" -- src/func.c

# Rename/deletion/binary presentation and revision-selection switches.
for opt in --irreversible-delete --no-renames --find-renames --rename-empty --no-rename-empty --text --no-text \
  --textconv --no-textconv --ext-diff --no-ext-diff --ita-invisible-in-index --ita-visible-in-index \
  --submodule=short; do
  check "presentation log $opt" log -p "$opt" "$change"
  check "presentation show $opt" show -p "$opt" "$change"
  if [ "$opt" != --no-renames ] && [ "$opt" != --find-renames ]; then
    check "presentation mail $opt" format-patch --stdout "$opt" -1 "$change"
  fi
done
for spec in A D M R C T U '*' 'A*' 'U*'; do
  check "filter log $spec" log --diff-filter="$spec" "$change"
  check "filter show $spec" show --diff-filter="$spec" "$change"
  check "filter mail $spec" format-patch --stdout --diff-filter="$spec" -1 "$change"
done
for term in alpha changed absent 'return 2' 'line [39]'; do
  check "pickaxe S $term" log -S"$term" "$base..$change"
  check "pickaxe G $term" log -G"$term" "$base..$change"
done
check 'pickaxe isolated matching path' log -p -S'new tail' "$base..$change"
check 'pickaxe all includes other changed paths' log -p -S'new tail' --pickaxe-all "$base..$change"
check 'pickaxe regex isolated path' log -p -G'^two changed$' "$base..$change"
check 'pickaxe regex all paths' log -p -G'changed' --pickaxe-all "$base..$change"
check 'pickaxe limit skips nonmatching tip' log -1 -S'new tail' "$gitlink_change"
check 'pickaxe skip counts tip candidate' log --skip=1 -S'new tail' "$gitlink_change"
check 'diff-filter limit after gitlink update' log -1 --diff-filter=A "$gitlink_change"
check 'pickaxe all' log -Snew --pickaxe-all "$base..$change"
check 'pickaxe regex' log -S'line [39]' --pickaxe-regex "$base..$change"
check 'pickaxe regex G' log -G'line [39]' "$base..$change"
blob=$(git rev-parse "$change:src/a.c") || exit 1
check 'find object existing' log --find-object="$blob" "$base..$change"
check 'find object missing' log --find-object=0000000000000000000000000000000000000000 "$base..$change"
for path in src/a.c docs/right.txt src/delete.txt; do
  check "rotate-to $path" log --rotate-to="$path" -p "$change"
  check "skip-to $path" log --skip-to="$path" -p "$change"
done
check 'diff-filter graph merge' log --graph --diff-filter=M "$merge"
# Textconv and external diff execution are not implemented by the shared diff
# engine; only the switches are covered above, without configured transforms.
check 'external diff enabled' log --ext-diff -p "$change"
check 'changed gitlink short log' log --submodule=short -p "$gitlink_change"
check 'changed gitlink short show' show --submodule=short -p "$gitlink_change"
check 'changed gitlink short format-patch' format-patch --stdout --submodule=short -1 "$gitlink_change"
check 'show bare submodule leaves revision operand' show --submodule "$change"
check 'show blob ignores line prefix' show --line-prefix='X ' "$change:src/a.c"
check 'show blob creates empty output file' show --output=result.out --line-prefix='X ' "$change:src/a.c"
check 'show tree writes output file' show --output=result.out "$change^{tree}"
check 'show tree output missing parent' show --output=missing/result.out "$change^{tree}"
check 'show tree output directory as file' show --output=docs "$change^{tree}"
check 'show output across multiple commits' show --output=result.out --format=%s -s "$change^" "$change"
check 'show mixed commit tree blob output' show --output=result.out "$change" "$change^{tree}" "$change:src/a.c"

printf 'log-diff-options: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
