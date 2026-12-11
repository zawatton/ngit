#!/bin/sh
# Compare path quoting with Git for repository and global core.quotePath settings.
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
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "quotepath: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check_result() {
  label=$1; gr=$2; nr=$3; shift 3
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
  fi
}
check() {
  label=$1; shift
  git "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  check_result "$label" "$gr" "$nr" "$*"
}
check_pair() {
  label=$1; left=$2; right=$3; shift 3
  git -C "$left" "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" -C "$right" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  check_result "$label" "$gr" "$nr" "$*"
}
set_pair_policy() {
  case $1 in
    cli) printf '%s' '-c core.quotePath=false';;
    repo) git -C "$2" config core.quotePath false || return 1; git -C "$3" config core.quotePath false || return 1; printf '';;
    default) printf '';;
  esac
}
git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
printf 'initial\n' > 'é.txt'
printf 'initial snow needle\n' > '雪 x.txt'
printf 'initial control\n' > "$(printf 'ctrl\001name.txt')"
mixed_name=$(printf 'tab\t雪\né.txt')
printf 'initial mixed path\n' > "$mixed_name"
printf 'rename payload\n' > 'rename-é.txt'
git add -A && git commit -qm initial || exit 1
printf 'changed\n' >> 'é.txt'
printf 'changed snow\n' >> '雪 x.txt'
printf 'changed control\n' >> "$(printf 'ctrl\001name.txt')"
printf 'changed mixed path\n' >> "$mixed_name"
git mv 'rename-é.txt' 'renamed-雪 x.txt' || exit 1
git add -A && git commit -qm changed || exit 1

# Exercise each output family with command-line false, repository false, and default true.
for mode in cli repo default; do
  case $mode in
    cli) prefix='-c core.quotePath=false';;
    repo) git config core.quotePath false || exit 1; prefix='';;
    default) git config --unset core.quotePath || exit 1; prefix='';;
  esac
  for command in \
    'log -p' 'log --stat' 'log --name-only' 'log --name-status' 'log --numstat' 'log --summary' 'log --format=%s --name-only' \
    'show -p' 'show --stat' 'show --name-only' 'show --summary' \
    'format-patch --stdout -2' 'ls-files' 'ls-files --stage' \
    'ls-tree -r HEAD' 'ls-tree --name-only HEAD' 'cat-file -p HEAD^{tree}' \
    'grep -n needle' 'diff HEAD^ HEAD'; do
    # Commands in this table have no spaces inside individual arguments.
    # shellcheck disable=SC2086
    check "$mode $command" $prefix $command
  done
  # Preserve the single path argument, including its embedded space.
  # shellcheck disable=SC2086
  check "$mode blame renamed path" $prefix blame --porcelain -- 'renamed-雪 x.txt'
  # shellcheck disable=SC2086
  check "$mode diff mixed control path" $prefix diff HEAD^ HEAD -- "$mixed_name"
done

# clean -n reports untracked non-ASCII paths through the same quoting policy.
printf 'untracked\n' > '雪 untracked.txt'
untracked_mixed=$(printf '未\t追\n跡.txt')
printf 'untracked mixed\n' > "$untracked_mixed"
for mode in cli repo default; do
  case $mode in
    cli)
      check 'clean -n CLI quotePath false' -c core.quotePath=false clean -n
      check 'status CLI quotePath false with untracked paths' -c core.quotePath=false status --short;;
    repo)
      git config core.quotePath false || exit 1
      check 'clean -n repo quotePath false' clean -n
      check 'status repo quotePath false with untracked paths' status --short;;
    default)
      git config --unset core.quotePath || exit 1
      check 'clean -n default quotePath true' clean -n
      check 'status default quotePath true with untracked paths' status --short;;
  esac
done

# add -n reports prospective paths without changing the index.
for mode in cli repo default; do
  case $mode in
    cli) check 'add -n CLI quotePath false' -c core.quotePath=false add -n -- '雪 untracked.txt' "$untracked_mixed";;
    repo) git config core.quotePath false || exit 1; check 'add -n repo quotePath false' add -n -- '雪 untracked.txt' "$untracked_mixed";;
    default) git config --unset core.quotePath || exit 1; check 'add -n default quotePath true' add -n -- '雪 untracked.txt' "$untracked_mixed";;
  esac
done

# Run mutating writer commands against identical repository copies.
for mode in cli repo default; do
  left="$out/add-git-$mode" right="$out/add-ngit-$mode"
  cp -a "$repo" "$left" || exit 1
  cp -a "$repo" "$right" || exit 1
  case $mode in
    cli) check_pair 'add -v CLI quotePath false' "$left" "$right" -c core.quotePath=false add -v -- '雪 untracked.txt' "$untracked_mixed";;
    repo) git -C "$left" config core.quotePath false || exit 1; git -C "$right" config core.quotePath false || exit 1; check_pair 'add -v repo quotePath false' "$left" "$right" add -v -- '雪 untracked.txt' "$untracked_mixed";;
    default) check_pair 'add -v default quotePath true' "$left" "$right" add -v -- '雪 untracked.txt' "$untracked_mixed";;
  esac
done

for mode in cli repo default; do
  left="$out/commit-git-$mode" right="$out/commit-ngit-$mode"
  cp -a "$repo" "$left" || exit 1
  cp -a "$repo" "$right" || exit 1
  case $mode in
    cli) policy='-c core.quotePath=false';;
    repo) git -C "$left" config core.quotePath false || exit 1; git -C "$right" config core.quotePath false || exit 1; policy='';;
    default) policy='';;
  esac
  git -C "$left" add -A || exit 1
  "$ngit" -C "$right" add -A || exit 1
  # shellcheck disable=SC2086
  check_pair "commit writer summary $mode" "$left" "$right" $policy commit -m 'writer summary'
done

# A fast-forward merge emits its changed-path summary in each policy mode.
for mode in cli repo default; do
  left="$out/merge-$mode-git" right="$out/merge-$mode-ngit"
  cp -a "$repo" "$left" || exit 1
  cp -a "$repo" "$right" || exit 1
  policy=$(set_pair_policy "$mode" "$left" "$right") || exit 1
  git -C "$left" checkout -q --detach HEAD^ || exit 1
  "$ngit" -C "$right" checkout -q --detach HEAD^ || exit 1
  # shellcheck disable=SC2086
  check_pair "merge fast-forward stat $mode" "$left" "$right" $policy merge --ff-only main
done

# Same-branch switch and checkout preserve a dirty tracked byte path in each mode.
for operation in switch checkout; do
  for mode in cli repo default; do
    left="$out/$operation-$mode-git" right="$out/$operation-$mode-ngit"
    cp -a "$repo" "$left" || exit 1
    cp -a "$repo" "$right" || exit 1
    policy=$(set_pair_policy "$mode" "$left" "$right") || exit 1
    printf 'dirty same branch\n' > "$left/$mixed_name"
    cp "$left/$mixed_name" "$right/$mixed_name" || exit 1
    # shellcheck disable=SC2086
    check_pair "$operation same branch $mode" "$left" "$right" $policy "$operation" main
  done
done

# Compare a deterministic stash patch over the mixed path in each mode.
for mode in cli repo default; do
  left="$out/stash-$mode-git" right="$out/stash-$mode-ngit"
  cp -a "$repo" "$left" || exit 1
  cp -a "$repo" "$right" || exit 1
  policy=$(set_pair_policy "$mode" "$left" "$right") || exit 1
  printf 'stash edit\n' > "$left/$mixed_name"
  cp "$left/$mixed_name" "$right/$mixed_name" || exit 1
  git -C "$left" stash push -q -m path-fixture || exit 1
  "$ngit" -C "$right" stash push -q -m path-fixture || exit 1
  # shellcheck disable=SC2086
  check_pair "stash show patch $mode" "$left" "$right" $policy stash show -p 'stash@{0}'
done

# rm -n is read-only; mv -n -v runs on paired copies because it mutates the index.
check 'rm -n non-ASCII path' rm -n -- '雪 x.txt'
left="$out/mv-git" right="$out/mv-ngit"
cp -a "$repo" "$left" || exit 1
cp -a "$repo" "$right" || exit 1
check_pair 'mv -n -v non-ASCII rename' "$left" "$right" mv -n -v -- 'renamed-雪 x.txt' 'moved-雪 x.txt'

# Include exact byte-delimited forms and regression commands whose output must stay quoted.
check 'ls-files -z' ls-files -z
check 'ls-files --stage -z' ls-files --stage -z
check 'ls-files -z quotePath false CLI' -c core.quotePath=false ls-files -z
check 'diff actual non-ASCII changes' diff HEAD^ HEAD
check 'quotePath false CLI diff output' -c core.quotePath=false diff HEAD^ HEAD
check 'outside repository uses isolated global config' -C "$out/outside" -c core.quotePath=false diff --no-index /dev/null "$repo/雪 x.txt"
: > "$GIT_CONFIG_GLOBAL"
check 'outside repo default quotePath true' -C "$out/outside" diff --no-index /dev/null "$repo/雪 x.txt"
printf '[core]\n quotePath = false\n' > "$GIT_CONFIG_GLOBAL"
check 'outside repo global quotePath false' -C "$out/outside" diff --no-index /dev/null "$repo/雪 x.txt"
printf '[core]\n quotePath = false\n' > "$HOME/.gitconfig"
unset GIT_CONFIG_GLOBAL
check 'outside repo HOME config quotePath false' -C "$out/outside" diff --no-index /dev/null "$repo/雪 x.txt"

ascii_repo="$out/ascii-invalid"
git init -q -b main "$ascii_repo" || exit 1
printf 'one\n' > "$ascii_repo/plain.txt"
git -C "$ascii_repo" add plain.txt && git -C "$ascii_repo" commit -qm base || exit 1
printf 'two\n' >> "$ascii_repo/plain.txt"
cd "$ascii_repo" || exit 1
# git_default_core_config() rejects a bad value before status/diff print.
for cmd in 'status' 'status -s' 'diff' 'diff --stat'; do
  # shellcheck disable=SC2086
  check "invalid quotePath with ASCII-only $cmd" -c core.quotePath=maybe $cmd
done
cd "$repo" || exit 1
check 'invalid quotePath status with non-ASCII paths' -c core.quotePath=maybe status

printf 'quotepath: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
