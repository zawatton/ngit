#!/bin/sh
# Compare upstream selection, version suffix ordering, mail pretty formats,
# and cat-file unordered enumeration with Git 2.47.3.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/ref-order.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export GIT_AUTHOR_NAME='A, Name' GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME='Committer' GIT_COMMITTER_EMAIL=commit@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"
mkdir "$out/repo" || exit 1
cd "$out/repo" || exit 1
git init -q -b main . || exit 1
git config user.name 'A, Name' && git config user.email test@example.com
git config user.useConfigOnly true
git config remote.origin.fetch '+refs/heads/*:refs/remotes/origin/*'
printf 'root\n' >file && git add file && git commit -qm 'root' || exit 1
root_commit=$(git rev-parse HEAD) || exit 1
git branch --force base "$root_commit"
git branch --force other "$root_commit"
git switch -q base
printf 'base\n' >base.txt && git add base.txt && git commit -qm base-upstream || exit 1
base_commit=$(git rev-parse HEAD) || exit 1
git switch -q other
printf 'other\n' >other.txt && git add other.txt && git commit -qm other-upstream || exit 1
other_commit=$(git rev-parse HEAD) || exit 1
git update-ref refs/remotes/origin/base "$base_commit"
git update-ref refs/remotes/origin/other "$other_commit"
git switch -q main
git config branch.main.remote origin
git config branch.main.merge refs/heads/base
git config --add branch.main.merge refs/heads/other
pass=0 fail=0
check() {
  label=$1; shift
  git "$@" >"$out/git.out" 2>"$out/git.err"; gr=$?
  "$ngit" "$@" >"$out/ngit.out" 2>"$out/ngit.err"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/git.out" "$out/ngit.out" && cmp -s "$out/git.err" "$out/ngit.err"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    diff -u "$out/git.out" "$out/ngit.out" || :
    diff -u "$out/git.err" "$out/ngit.err" || :
  fi
}
check_set() {
  label=$1; shift
  git "$@" >"$out/git.raw" 2>"$out/git.err"; gr=$?
  "$ngit" "$@" >"$out/ngit.raw" 2>"$out/ngit.err"; nr=$?
  LC_ALL=C sort "$out/git.raw" >"$out/git.set"
  LC_ALL=C sort "$out/ngit.raw" >"$out/ngit.set"
  if [ "$gr" = "$nr" ] && cmp -s "$out/git.set" "$out/ngit.set" && \
     cmp -s "$out/git.err" "$out/ngit.err"; then pass=$((pass + 1)); else
    fail=$((fail + 1)); printf 'FAIL %s object set\n' "$label"
    diff -u "$out/git.set" "$out/ngit.set" || :
    diff -u "$out/git.err" "$out/ngit.err" || :
  fi
}

# remote.c's first branch.merge value drives all upstream-facing commands.
for spec in '@{u}' '@{upstream}' 'main@{u}' 'main@{upstream}'; do
  check "rev-parse first merge $spec" rev-parse "$spec"
done
check 'for-each-ref first upstream' for-each-ref --format='%(upstream)|%(upstream:track)' refs/heads/main
check 'branch -vv first upstream' branch -vv
check 'status first upstream' status -sb
check 'branch format upstream' branch --format='%(refname:short)|%(upstream)' -a
check 'branch format tracking' branch --format='%(refname:short)|%(upstream:track)' -a
check 'branch format tracking short' branch --format='%(refname:short)|%(upstream:trackshort)' -a
check 'for-each-ref upstream remote name' for-each-ref --format='%(upstream:remotename)|%(upstream:remoteref)' refs/heads

# versioncmp.c suffix ordering, including precedence, aliases and reversal.
for version in v1.0 v1.0-rc1 v1.0-rc2 v1.0-pre v1.0-rc10 v1.0.1 v1.1; do
  git tag "$version" "$root_commit" || exit 1
  git branch "test/$version" "$root_commit" || exit 1
done
git config --unset-all versionsort.suffix || :
git config --unset-all versionsort.prereleasesuffix || :
check 'default tag version order' tag -l --sort=version:refname
check 'default tag reverse version order' tag -l --sort=-v:refname
for suffix in -rc -pre -beta -alpha; do
  git config --add versionsort.suffix "$suffix"
  check "tag version suffix $suffix" tag -l --sort=version:refname
  check "for-each-ref version suffix $suffix" for-each-ref --sort=version:refname --format='%(refname:short)' refs/tags
  check "branch version suffix $suffix" branch --sort=version:refname --format='%(refname:short)' -a
done
git config --add versionsort.suffix ''
check 'empty configured version suffix' tag -l --sort=version:refname
git config --unset-all versionsort.suffix
git config --add versionsort.prereleasesuffix -rc
check 'deprecated prerelease suffix' tag -l --sort=version:refname
git config --add versionsort.suffix -pre
check 'modern suffix supersedes deprecated' for-each-ref --sort=v:refname --format='%(refname:short)' refs/tags
git config --add tag.sort refname
git config --add tag.sort -version:refname
check 'tag.sort multi-key default' tag -l
git config --add branch.sort refname
git config --add branch.sort version:refname
check 'branch.sort multi-key default' branch -a
git config --unset-all tag.sort
git config --unset-all branch.sort

# Both log-tree's envelope and rev-list's separately printed commit header.
for pretty in email mboxrd; do
  for args in 'HEAD' '-1 HEAD' '--reverse HEAD' '--graph HEAD'; do
    # Intentional splitting passes revision options separately.
    # shellcheck disable=SC2086
    check "log pretty $pretty $args" log "--pretty=$pretty" $args
    # shellcheck disable=SC2086
    check "rev-list pretty $pretty $args" rev-list "--pretty=$pretty" $args
  done
done
printf 'tracked fixture\n' >mail.txt
printf '%s\n' '[PATCH] café' '' plain 'From ' 'From line' 'from line' '>From line' '>from line' '>>From line' >"$out/message"
printf '%s%s\n' '>>From line with tail' '   ' >>"$out/message"
printf '\n\n' >>"$out/message"
git add mail.txt && GIT_AUTHOR_DATE='1700000010 +0000' GIT_COMMITTER_DATE='1700000010 +0000' git commit --cleanup=verbatim -q -F "$out/message" || exit 1
for pretty in email mboxrd; do
  check "log subject/body $pretty" log -1 "--pretty=$pretty"
  check "rev-list subject/body $pretty" rev-list -1 "--pretty=$pretty" HEAD
done

# cat-file's loose-first/pack-offset traversal can be nondeterministic among
# loose names, so compare the documented object set while checking all modes.
check_set 'unordered batch-check' cat-file --batch-all-objects --unordered --batch-check='%(objectname)'
check_set 'unordered custom batch-check' cat-file --batch-all-objects --unordered --batch-check='%(objectname) %(objecttype)'
for mode in --batch --batch-check; do
  check "ordered batch mode $mode" cat-file --batch-all-objects "$mode"
done
dupe=$(git rev-parse HEAD) || exit 1
dupe_path=".git/objects/$(printf '%s' "$dupe" | cut -c1-2)/$(printf '%s' "$dupe" | cut -c3-)"
cp "$dupe_path" "$out/packed-duplicate" || exit 1
git gc --prune=now >/dev/null 2>&1 || exit 1
mkdir -p "$(dirname "$dupe_path")" || exit 1
cp "$out/packed-duplicate" "$dupe_path" || exit 1
printf 'loose object one\n' | git hash-object -w --stdin >/dev/null || exit 1
printf 'loose object two\n' | git hash-object -w --stdin >/dev/null || exit 1
check 'unordered exact single pack and loose' cat-file --batch-all-objects --unordered --batch-check='%(objectname) %(objecttype) %(objectsize)'
check 'unordered default check single pack and loose' cat-file --batch-all-objects --unordered --batch-check
check 'unordered contents single pack and loose' cat-file --batch-all-objects --unordered --batch
check 'unordered custom contents single pack and loose' cat-file --batch-all-objects --unordered --batch='%(objectname) %(objecttype) %(objectsize)'
check_set 'loose and packed unordered dedup' cat-file --batch-all-objects --unordered --batch-check='%(objectname)'

printf 'ref-order: %s pass, %s fail\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
