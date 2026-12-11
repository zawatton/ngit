#!/bin/sh
# Compare raw diff records and patch-with-raw output byte for byte with Git.
# Usage: TMPDIR=/outside/repository sh test/diff-raw.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/outside" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo" outside="$out/outside"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-raw: $out is inside a repository; set TMPDIR elsewhere"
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
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
  fi
}
git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
printf 'base text\n' > tracked.txt
printf 'old mode\n' > mode.txt
printf 'rename payload\n' > rename-old.txt
printf 'old type\n' > type.txt
printf 'delete me\n' > deleted.txt
printf 'quoted\n' > 'quote tab	file.txt'
git add -A && git commit -qm base || exit 1
base_commit=$(git rev-parse HEAD) || exit 1
printf 'second commit\n' > tracked.txt
chmod +x mode.txt
mv rename-old.txt rename-new.txt
rm type.txt && ln -s target type.txt
rm deleted.txt
printf 'new text\n' > added.txt
printf 'collision-fixture-137\n' > collide-a.txt
printf 'collision-fixture-313\n' > collide-b.txt
git add -A && git commit -qm second || exit 1
second_commit=$(git rev-parse HEAD) || exit 1
check 'tree raw with rename, mode, type, add and delete' diff --raw "$base_commit" "$second_commit"
check 'tree patch-with-raw with rename, mode and type' diff --patch-with-raw "$base_commit" "$second_commit"
check 'tree raw summary' diff --raw --summary "$base_commit" "$second_commit"
check 'tree raw rename score' diff --raw -M "$base_commit" "$second_commit"
check 'tree raw no-renames' diff --raw --no-renames "$base_commit" "$second_commit"
printf 'worktree rename payload\n' > rename-candidate-old.txt
printf 'worktree delete payload\n' > delete-candidate.txt
git add rename-candidate-old.txt delete-candidate.txt && git commit -qm worktree-rename-base || exit 1
mv rename-candidate-old.txt rename-candidate-new.txt
printf 'unmatched intent addition\n' > rename-candidate-add.txt
git add -N rename-candidate-add.txt || exit 1
rm delete-candidate.txt
check 'worktree raw rename and unmatched candidates' diff --raw
check 'HEAD-to-worktree raw rename and unmatched candidates' diff --raw HEAD
check 'worktree raw without rename detection' diff --raw --no-renames
chmod -x mode.txt
printf 'work-tree text\n' > tracked.txt
printf 'staged addition\n' > staged.txt && git add staged.txt || exit 1
printf 'intent to add\n' > intent.txt && git add -N intent.txt || exit 1
printf 'binary\000base\377\n' > binary.dat && git add binary.dat || exit 1
git commit -qm raw-fixtures || exit 1
printf 'binary\000changed\376\n' > binary.dat
tabname=$(printf 'tab\tname.txt')
printf 'quoted base\n' > "$tabname" && git add "$tabname" && git commit -qm quoted || exit 1
printf 'quoted change\n' > "$tabname"
newline_name=$(printf 'line\nbreak-雪.txt')
printf 'unicode base\n' > "$newline_name"
git add "$newline_name" && git commit -qm unusual-path || exit 1
printf 'unicode change\n' > "$newline_name"
printf 'staged last\n' > staged-last.txt && git add staged-last.txt || exit 1
for args in \
  'diff --raw' 'diff --patch-with-raw' 'diff --raw --cached' 'diff --cached --raw' \
  'diff --raw HEAD~1 HEAD' 'diff HEAD~1 HEAD --raw' \
  'diff --raw --name-only' 'diff --name-status --raw' \
  'diff --raw --stat' 'diff --stat --raw' 'diff --raw --shortstat' 'diff --raw --numstat' 'diff --raw --summary' \
  'diff --raw -s' 'diff -s --raw' 'diff --raw --no-patch' 'diff --no-patch --raw' \
  'diff --patch-with-raw --no-patch' 'diff -s --raw --patch-with-raw' \
  'diff --raw --patch' 'diff --patch --raw' 'diff --raw --binary' \
  'diff --raw --full-index' 'diff --full-index --raw' 'diff --raw --abbrev=4' 'diff --abbrev=4 --raw' \
  'diff --raw --abbrev=0' 'diff --raw --abbrev=8' \
  'diff --raw --no-abbrev' 'diff --no-abbrev --raw' 'diff --raw --exit-code' 'diff --exit-code --raw' \
  'diff --raw --quiet' 'diff --quiet --raw' 'diff --raw --no-renames' 'diff --raw -M' \
  'diff --raw -- tracked.txt added.txt staged.txt deleted.txt mode.txt type.txt rename-old.txt rename-new.txt'; do
  # Intentional word splitting passes options as individual Git arguments.
  # shellcheck disable=SC2086
  check "repo option $args" $args
done
check 'configured abbreviation width' -c core.abbrev=12 diff --raw --cached
check 'invalid configured abbreviation' -c core.abbrev=abc diff --raw
check 'raw abbreviation width conflict' -c core.abbrev=12 diff --raw --abbrev=4 "$base_commit" "$second_commit"
check 'four-digit abbreviation collision' -c core.abbrev=12 diff --raw --abbrev=4 "$base_commit" "$second_commit" -- collide-a.txt collide-b.txt
check 'raw option value' diff --raw=1
check 'patch-with-raw option value' diff --patch-with-raw=1
check 'intent-to-add raw' diff --raw -- intent.txt
check 'HEAD-to-worktree raw with staged addition' diff --raw HEAD
check 'binary work-tree raw' diff --raw -- binary.dat
check 'quoted path raw' diff --raw -- "$tabname"
check 'newline and non-ASCII quoted path raw' diff --raw -- "$newline_name"
check 'newline and non-ASCII with quotePath disabled' -c core.quotePath=false diff --raw -- "$newline_name"
check 'quotePath disabled --name-only' -c core.quotePath=false diff --name-only -- "$newline_name"
check 'quotePath disabled --name-status' -c core.quotePath=false diff --name-status -- "$newline_name"
check 'quotePath disabled --stat' -c core.quotePath=false diff --stat -- "$newline_name"
check 'quotePath disabled --numstat' -c core.quotePath=false diff --numstat -- "$newline_name"
check 'quotePath disabled -p' -c core.quotePath=false diff -p -- "$newline_name"
check 'raw with summary' diff --raw --summary "$base_commit" "$second_commit"
check 'raw stat numstat shortstat summary and patch' diff --raw --stat --numstat --shortstat --summary -p "$base_commit" "$second_commit"
git update-index --add --cacheinfo "160000,$second_commit,gitlink" || exit 1
check 'gitlink cached raw' diff --raw --cached -- gitlink
mkdir -p "$repo/nested-submodule"
git -C "$repo/nested-submodule" init -q -b main || exit 1
printf 'submodule base\n' > "$repo/nested-submodule/file.txt"
git -C "$repo/nested-submodule" add file.txt && git -C "$repo/nested-submodule" commit -qm base || exit 1
submodule_base=$(git -C "$repo/nested-submodule" rev-parse HEAD) || exit 1
git update-index --add --cacheinfo "160000,$submodule_base,nested-submodule" || exit 1
git commit -qm nested-submodule || exit 1
printf 'submodule dirty content\n' > "$repo/nested-submodule/file.txt"
check 'dirty gitlink raw preserves index ID' diff --raw -- nested-submodule
check 'dirty gitlink raw from HEAD preserves index ID' diff --raw HEAD -- nested-submodule
check 'dirty gitlink raw without renames' diff --raw --no-renames -- nested-submodule
git -C "$repo/nested-submodule" add file.txt && git -C "$repo/nested-submodule" commit -qm next || exit 1
check 'new gitlink commit has zero worktree ID' diff --raw -- nested-submodule
git add nested-submodule || exit 1
check 'staged gitlink new commit raw from HEAD' diff --raw HEAD -- nested-submodule
check 'staged gitlink new commit raw cached' diff --raw --cached -- nested-submodule
mkdir -p sub/inner
printf 'inside base\n' > sub/inner/base.txt
git add sub && git commit -qm subbase || exit 1
printf 'inside changed\n' > sub/inner/base.txt
printf 'inside added\n' > sub/inner/added.txt
check 'relative raw' -C "$repo/sub/inner" diff --raw --relative
check 'relative raw explicit prefix' -C "$repo/sub/inner" diff --raw --relative=inner
check 'relative raw explicit repo prefix' -C "$repo" diff --raw --relative=sub/inner
check 'relative patch-with-raw' -C "$repo/sub/inner" diff --patch-with-raw --relative
check 'configured relative raw' -C "$repo/sub/inner" -c diff.relative=true diff --raw
check 'relative raw with root-relative summary' -C "$repo/sub/inner" diff --raw --relative --summary
printf 'local left\n' > sub/inner/noindex-left.txt
printf 'left no-index\n' > left.txt
printf 'right no-index\n' > "$outside/right.txt"
check 'no-index raw summary rooted from subdirectory' -C "$repo/sub/inner" diff --raw --summary /dev/null noindex-left.txt
check 'in-repository explicit no-index raw' diff --no-index --raw left.txt "$outside/right.txt"
check 'in-repository explicit no-index patch' diff --no-index --patch-with-raw left.txt "$outside/right.txt"
check 'in-repository implicit no-index raw' diff --raw left.txt "$outside/right.txt"
check 'in-repository no-index abbreviation' diff --raw --abbrev=4 left.txt "$outside/right.txt"
check 'in-repository no-index full abbreviation' diff --raw --abbrev=0 left.txt "$outside/right.txt"
check 'in-repository no-index no-abbrev' diff --raw --no-abbrev left.txt "$outside/right.txt"
cd "$outside" || exit 1
printf 'outside left\n' > left.txt
printf 'outside right\n' > right.txt
check 'outside implicit no-index raw' diff --raw left.txt right.txt
check 'outside explicit no-index raw patch' diff --no-index --patch-with-raw left.txt right.txt
check 'outside no-index zero side' diff --raw right.txt /dev/null
mkdir -p "$outside/left-dir" "$outside/right-dir"
printf 'remove payload\n' > "$outside/left-dir/gone.txt"
printf 'unrelated addition\n' > "$outside/right-dir/new.txt"
check 'outside no-index directory raw summary candidates' diff --no-index --raw --summary left-dir right-dir
check 'outside no-index directory raw without renames' diff --no-index --raw --no-renames left-dir right-dir
check 'outside no-index raw relative is ignored' diff --no-index --raw --relative=ignored left.txt right.txt
check 'outside no-index raw option value' diff --no-index --raw=1 left.txt right.txt
check 'outside no-index patch-with-raw value' diff --no-index --patch-with-raw=1 left.txt right.txt
conflict="$out/conflict"
git init -q -b main "$conflict" || exit 1
base=$(printf 'base\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
ours=$(printf 'ours\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
printf 'resolved\n' > "$conflict/conflict.txt"
printf '100644 %s 1\tconflict.txt\n100644 %s 2\tconflict.txt\n100644 %s 3\tconflict.txt\n' "$base" "$ours" "$theirs" |
  git -C "$conflict" update-index --index-info || exit 1
cd "$conflict" || exit 1
check 'unmerged work-tree raw' diff --raw
check 'unmerged cached raw' diff --raw --cached
check 'unmerged raw and patch' diff --patch-with-raw
printf 'ours\n' > conflict.txt
check 'unmerged raw with worktree equal stage two' diff --raw
check 'unmerged patch-with-raw equal stage two' diff --patch-with-raw
unmerged_rename="$out/unmerged-rename"
git init -q -b main "$unmerged_rename" || exit 1
printf 'rename source payload\n' > "$unmerged_rename/old"
git -C "$unmerged_rename" add old && git -C "$unmerged_rename" commit -qm base || exit 1
old_blob=$(git -C "$unmerged_rename" rev-parse HEAD:old) || exit 1
ours=$(printf 'ours conflict\n' | git -C "$unmerged_rename" hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs conflict\n' | git -C "$unmerged_rename" hash-object -w --stdin) || exit 1
rm "$unmerged_rename/old"
printf 'rename source payload\n' > "$unmerged_rename/new"
printf '100644 %s 2\tnew\n100644 %s 3\tnew\n' "$ours" "$theirs" |
  git -C "$unmerged_rename" update-index --index-info || exit 1
cd "$unmerged_rename" || exit 1
check 'unmerged raw rename score and source path' diff --raw
check 'unmerged HEAD raw rename paths' diff --raw HEAD
check 'unmerged raw rename disabled' diff --raw --no-renames
check 'unmerged raw rename with patch' diff --patch-with-raw
summary_repo="$out/summary-relative"
git init -q -b main "$summary_repo" || exit 1
mkdir "$summary_repo/sub" || exit 1
printf 'summary rename payload\n' > "$summary_repo/sub/old"
printf 'top\n' > "$summary_repo/top"
git -C "$summary_repo" add -A && git -C "$summary_repo" commit -qm base || exit 1
git -C "$summary_repo" mv sub/old sub/new || exit 1
printf 'added\n' > "$summary_repo/sub/add"
printf 'top change\n' >> "$summary_repo/top"
git -C "$summary_repo" add -A && git -C "$summary_repo" commit -qm second || exit 1
cd "$summary_repo/sub" || exit 1
for opts in '--summary' '--summary --stat' '--summary -p' '--raw --summary' '--summary --numstat'; do
  # shellcheck disable=SC2086
  check "summary root-relative under --relative ($opts)" diff $opts --relative HEAD~1 HEAD
  # shellcheck disable=SC2086
  check "summary root-relative under --relative=sub ($opts)" diff $opts --relative=sub HEAD~1 HEAD
done
check 'summary root-relative under diff.relative' -c diff.relative=true diff --summary HEAD~1 HEAD
printf 'diff-raw: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
