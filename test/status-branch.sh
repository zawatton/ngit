#!/bin/sh
# Compare status branch headers and branch-related options byte for byte with Git.
# Usage: TMPDIR=/outside/repository sh test/status-branch.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/remote.git" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "status-branch: $out is inside a repository; set TMPDIR elsewhere"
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
check_branch_state() {
  state=$1
  check "$state long" status --branch
  check "$state short" status -sb
  check "$state porcelain v2" status --porcelain=v2 --branch
}

git init -q -b main "$repo" && cd "$repo" || exit 1
printf 'base\n' > tracked && git add tracked && git commit -qm base || exit 1
check_branch_state 'no upstream'
git init -q --bare "$out/remote.git" || exit 1
git remote add origin "$out/remote.git" || exit 1
git push -qu origin main && git branch --set-upstream-to=origin/main main >/dev/null || exit 1
check_branch_state 'equal upstream'
for opt in -b --branch --no-branch; do
  check "branch flag $opt" status "$opt"
done
check 'status.branch false with explicit porcelain branch' -c status.branch=false status --porcelain=v2 --branch
check 'status.branch true with v1 porcelain' -c status.branch=true status --porcelain=v1
check 'status.branch true with v2 porcelain' -c status.branch=true status --porcelain=v2
check 'status.branch true with short' -c status.branch=true status -s
check 'status.branch true with short NUL' -c status.branch=true status -sz
check 'short NUL ignores status branch config but honors -b' -c status.branch=false status -sbz
check 'short NUL ignores ahead-behind config' -c status.aheadBehind=false status -sbz
check 'no-branch overrides branch' status -b --no-branch
check 'branch overrides no-branch' status --no-branch --branch
check 'configured branch overridden by no-branch' -c status.branch=true status -s --no-branch
for flag in --ahead-behind --no-ahead-behind; do
  check "equal explicit $flag" status "$flag"
done
check 'ahead-behind false equal' -c status.aheadBehind=false status --branch
check 'ahead-behind true equal' -c status.aheadBehind=true status --branch
check 'ahead-behind false porcelain v2' -c status.aheadBehind=false status --porcelain=v2 --branch

printf 'ahead\n' >> tracked && git commit -qam ahead || exit 1
check_branch_state 'ahead upstream'
git reset --hard -q origin/main || exit 1
git clone -q -b main "$out/remote.git" "$out/peer" || exit 1
cd "$out/peer" && printf 'behind\n' >> tracked && git commit -qam behind && git push -q origin main || exit 1
cd "$repo" && git fetch -q origin || exit 1
check_branch_state 'behind upstream'
printf 'both\n' >> tracked && git commit -qam both || exit 1
check_branch_state 'ahead and behind upstream'
for value in true false; do
  check "ahead-behind $value together" -c "status.aheadBehind=$value" status --branch
  check "ahead-behind $value porcelain v2" -c "status.aheadBehind=$value" status --porcelain=v2 --branch
done
check 'diverged explicit no-ahead-behind short' status --no-ahead-behind -sb
check 'diverged explicit no-ahead-behind porcelain' status --no-ahead-behind --porcelain -b
check 'diverged explicit no-ahead-behind v2 porcelain' status --no-ahead-behind --porcelain=v2 -b
check 'diverged config false short' -c status.aheadBehind=false status -sb
check 'diverged config false v2' -c status.aheadBehind=false status --porcelain=v2 --branch
check 'diverged config false short NUL' -c status.aheadBehind=false status -sbz
check 'diverged explicit ahead-behind short' status --ahead-behind -sb
check 'diverged explicit ahead-behind porcelain' status --ahead-behind --porcelain -b
check 'diverged explicit ahead-behind v2 porcelain' status --ahead-behind --porcelain=v2 -b
check 'v2 ahead and behind headers' status --porcelain=v2 --branch
check 'porcelain branch config does not alter output' -c status.branch=false status --porcelain=v2 --branch

git update-ref -d refs/remotes/origin/main || exit 1
check_branch_state 'gone upstream'
check 'gone explicit no-ahead-behind' status --no-ahead-behind
git checkout -q --detach HEAD || exit 1
check_branch_state 'detached at commit'
git commit -qm 'detached commit' --allow-empty || exit 1
git status >"$out/go" 2>"$out/ge" || exit 1
if ! grep -F 'HEAD detached from' "$out/go" >/dev/null; then
  echo 'FAIL Git oracle did not describe detached-from state'
  exit 1
fi
check_branch_state 'detached from another commit'
git checkout -q main || exit 1
git branch -m '枝-branch' || exit 1
check 'non-ASCII branch name' status --branch

mkdir -p "$out/unborn" && git init -q -b unborn "$out/unborn" || exit 1
cd "$out/unborn" || exit 1
check 'unborn long' status
check 'unborn short branch' status -sb
check 'unborn porcelain v2' status --porcelain=v2 --branch
git config branch.unborn.remote origin && git config branch.unborn.merge refs/heads/main || exit 1
check 'unborn configured missing upstream' status --branch
check 'unborn missing upstream v2' status --porcelain=v2 --branch
cd "$repo" || exit 1

tab=$(printf 'tab\tfile') newline=$(printf 'line\nbreak')
quote='double"quote' backslash='back\\slash' nonascii=$(printf 'caf\303\251')
mkdir -p sub ignored-dir || exit 1
printf 'base\n' > "$tab"; printf 'base\n' > "$newline"; printf 'base\n' > "$quote"
printf 'base\n' > "$backslash"; printf 'base\n' > "$nonascii"; printf 'base\n' > sub/relative
printf 'ignored-dir/\n' > .gitignore
git add -A && git commit -qm 'paths' || exit 1
printf 'modified non-ASCII path\n' >> "$nonascii"
printf 'staged subdirectory path\n' >> sub/relative && git add -- sub/relative || exit 1
printf 'staged\n' >> "$tab" && git add -- "$tab" || exit 1
printf 'unstaged\n' >> "$newline" || exit 1
git mv -- "$quote" "renamed-$quote" || exit 1
untracked="untracked-$backslash"
printf 'untracked\n' > "$untracked"
printf 'ignored\n' > ignored-dir/file
printf 'ignored awkward\n' > "ignored-dir/$tab"
check 'long mixed paths' status --branch
check 'porcelain v1 mixed paths' status --porcelain=v1 --branch
check 'porcelain v2 mixed paths' status --porcelain=v2 --branch
check 'NUL porcelain v1' status --porcelain=v1 -z --branch
check 'NUL alone' status -z
check 'short with NUL' status -sbz
check 'short with NUL alternate order' status -zb
check 'v1 short' status -bs
check 'short and untracked no ignored' status -suno
check 'short untracked no ignored with branch' status -suno -b
check 'short and ignored awkward path' status --ignored -s --branch -- "ignored-dir/$tab"
check 'ignored awkward path short NUL' status -zuall --ignored -- "ignored-dir/$tab"
check 'ignored awkward path v2 NUL' status --porcelain=v2 -z -uall --ignored -- "ignored-dir/$tab"
check 'long then NUL usage' status --long -z
check 'NUL then long usage' status -z --long
check 'later short restores success' status --long -z -s
check 'subdirectory relativePaths' -C "$repo/sub" -c status.relativePaths=true status -s --branch
check 'subdirectory root paths' -C "$repo/sub" -c status.relativePaths=false status -s --branch
check 'subdirectory NUL root paths despite relativePaths' -C "$repo/sub" -c status.relativePaths=true status -s -z --branch
check 'subdirectory NUL root paths porcelain' -C "$repo/sub" -c status.relativePaths=true status --porcelain=v2 -z --branch
check 'z paths with quotePath true' -c core.quotePath=true status --porcelain=v1 -z --branch
check 'z paths with quotePath false' -c core.quotePath=false status --porcelain=v1 -z --branch
check 'pathspec special bytes' status -s --branch -- "$newline" "$tab" "$quote" "$backslash" "$nonascii" "$untracked"
check 'pathspec from subdirectory finds staged file' -C "$repo/sub" status -s --branch -- relative

ancestor=$(printf 'base\n' | git hash-object -w --stdin) || exit 1
ours=$(printf 'ours\n' | git hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\n' | git hash-object -w --stdin) || exit 1
conflict="sub/conflict-$newline-$nonascii"
printf 'merged\n' > "$conflict"
printf '100644 %s 1\t%s\000100644 %s 2\t%s\000100644 %s 3\t%s\000' \
  "$ancestor" "$conflict" "$ours" "$conflict" "$theirs" "$conflict" |
  git update-index -z --index-info || exit 1
check 'unmerged status' status --branch
check 'unmerged porcelain v2 NUL' status --porcelain=v2 -z --branch

for args in '-s' '-sb' '-sbz' '-zb' '-bs' '-suno' '-b' '--branch' '--no-branch' \
  '--porcelain=v1 --branch' '--porcelain=v2 --branch' '-z' '-s -z' '-s --branch'; do
  # Intentional word splitting passes the options as separate arguments.
  # shellcheck disable=SC2086
  check "option combo $args" status $args
done
for args in '--long' '--short' '--porcelain=v1' '--porcelain=v2'; do
  # shellcheck disable=SC2086
  check "format $args" status --branch $args
done

# Deferred format config, --null alias, and stash status outputs.
check 'null alias' status --null
check 'null alias with explicit short' status --short --null
check 'no-null overrides null' status --null --no-null
check 'status.short default' -c status.short=true status
check 'status.short explicit long wins' -c status.short=true status --long
check 'status.short explicit short' -c status.short=false status --short
check 'status.short explicit porcelain v1' -c status.short=true status --porcelain
check 'status.short explicit porcelain v2' -c status.short=true status --porcelain=v2
check 'status.short explicit null' -c status.short=true status -z
check 'status.branch true short no-branch' -c status.branch=true status -s --no-branch
check 'status.branch true short branch override' -c status.branch=true status -s --branch
check 'status.short and branch defaults together' -c status.short=true -c status.branch=true status
check 'status.short and branch no-branch override' -c status.short=true -c status.branch=true status --no-branch
check 'status.short NUL suppresses short default' -c status.short=true status --null
check 'invalid status.short' -c status.short=invalid status
check 'invalid status.short then valid' -c status.short=invalid -c status.short=true status
check 'invalid status.short with explicit long and null' -c status.short=invalid status --long --null
check 'invalid status.showStash with disable option' -c status.showStash=invalid status --no-show-stash

mkdir -p "$out/stash-repo" || exit 1
git init -q -b main "$out/stash-repo" || exit 1
cd "$out/stash-repo" || exit 1
printf 'base\n' > stash-file && git add stash-file && git commit -qm base || exit 1
check 'stash summary count zero long' -c status.showStash=true status
check 'stash summary count zero v2' -c status.showStash=true status --porcelain=v2
check 'stash summary count zero v2 branch NUL' -c status.showStash=true status --porcelain=v2 --branch --null
printf 'first\n' >> stash-file && git stash push -qm first || exit 1
check 'stash summary count one long' -c status.showStash=true status
check 'stash summary count one v2' -c status.showStash=true status --porcelain=v2
printf 'second\n' >> stash-file && git stash push -qm second || exit 1
printf 'working\n' >> stash-file || exit 1
check 'stash summary count two long' -c status.showStash=true status
check 'stash summary count two v2' -c status.showStash=true status --porcelain=v2 --branch
check 'stash summary count two v2 branch NUL' -c status.showStash=true status --porcelain=v2 --branch --null
check 'stash summary explicit enabled' -c status.showStash=false status --show-stash
check 'stash summary both flags last disabled' -c status.showStash=false status --show-stash --no-show-stash
check 'stash summary both flags last enabled' -c status.showStash=false status --no-show-stash --show-stash
check 'stash summary explicit disabled' -c status.showStash=true status --no-show-stash
check 'stash summary omitted in short' -c status.showStash=true status --short
check 'stash summary omitted in porcelain v1' -c status.showStash=true status --porcelain=v1
check 'stash summary NUL v2 separator' -c status.showStash=true status --porcelain=v2 --null
cd "$repo" || exit 1

# Exact output comparison is disabled for forced color; still require matching
# success status and no diagnostics for the color-enabled branch display.
git -c color.status=always status -sb >"$out/go" 2>"$out/ge"; gr=$?
"$ngit" -c color.status=always status -sb >"$out/no" 2>"$out/ne"; nr=$?
if [ "$gr" = "$nr" ] && [ "$gr" -eq 0 ] && [ ! -s "$out/ge" ] && [ ! -s "$out/ne" ]; then
  pass=$((pass + 1))
else
  fail=$((fail + 1)); printf 'FAIL forced color smoke (exit %s/%s)\n' "$gr" "$nr"
  cmp "$out/ge" "$out/ne" || :
fi

printf 'status-branch: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
