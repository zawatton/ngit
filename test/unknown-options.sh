#!/bin/sh
# Compare Git and ngit option diagnostics and help streams byte for byte.
# Usage: TMPDIR=/outside/repository sh test/unknown-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$XDG_CONFIG_HOME" "$out/repo" "$out/empty-repo" "$out/peer.git" "$out/clone-src" "$out/no-repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "unknown-options: $out is inside a repository; set TMPDIR elsewhere"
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
    printf 'FAIL %s (exit %s/%s):' "$label" "$gr" "$nr"
    printf ' %s' "$@"
    printf '\n'
    cmp "$out/go" "$out/no" || :
    cmp "$out/ge" "$out/ne" || :
  fi
}
check_local() {
  label=$1; shift
  check "$label" -C "$out/repo" "$@"
}

git init -q -b main "$out/repo" || exit 1
printf 'base\n' >"$out/repo/file" || exit 1
git -C "$out/repo" add file && git -C "$out/repo" commit -qm base || exit 1
git init --bare -q "$out/peer.git" || exit 1
git -C "$out/repo" remote add peer "$out/peer.git" || exit 1
git init -q "$out/clone-src" && git -C "$out/clone-src" commit --allow-empty -qm source || exit 1
git init -q -b main "$out/empty-repo" && git -C "$out/empty-repo" commit --allow-empty -qm empty || exit 1
printf 'stash\n' >>"$out/repo/file" && git -C "$out/repo" stash push -qm test-stash || exit 1

# Unknown long options, unknown short clusters, help, malformed flags, and
# missing operands use parser-specific streams for each implemented command.
for prefix in \
  'diff' 'diff --cached' 'diff --no-index' \
  'log' 'show' 'rev-list' 'status' 'commit' 'add' 'rm' 'mv' 'reset' 'restore' \
  'switch' 'checkout' 'branch' 'tag' 'stash' 'stash push' 'stash list' 'stash show' \
  'stash apply' 'stash pop' 'stash drop' 'ls-files' 'ls-tree' 'cat-file' 'rev-parse' \
  'blame' 'describe' 'grep' 'merge' 'rebase' 'cherry-pick' 'fetch' 'push' 'clone' \
  'remote' 'remote add' 'remote remove' 'remote rename' 'remote get-url' 'remote set-url' \
  'config' 'init' 'worktree' 'worktree add' 'worktree list' 'worktree remove' \
  'worktree prune' 'clean'; do
  # This broad matrix is limited to commands whose unknown-option diagnostics
  # are exercised by the dispatch path.  Prefixes are intentionally word-split.
  # shellcheck disable=SC2086
  check_local "$prefix unknown long" $prefix --no-such-opt
  # shellcheck disable=SC2086
  check_local "$prefix unknown short" $prefix -Q
  # shellcheck disable=SC2086
  check_local "$prefix help" $prefix -h
done

# Cluster processing must preserve diagnostics for the valid prefix and name
# the first unknown letter.  These commands accept the leading letter.
check_local 'stash push unknown cluster' stash push -qQ
check_local 'merge unknown cluster' merge -qQ
check_local 'fetch unknown cluster' fetch -qQ
check_local 'push unknown cluster' push -qQ
check_local 'clone unknown cluster' clone -qQ "$out/clone-src" "$out/clone-cluster"
check_local 'worktree add unknown cluster' worktree add -dQ "$out/repo/cluster-wt"
check_local 'worktree unknown cluster' worktree -qQ
check_local 'worktree list unknown cluster' worktree list -vQ
check_local 'status unknown cluster' status -sQ
check_local 'commit unknown cluster' commit -aQ
check_local 'rm unknown cluster' rm -nQ
check_local 'reset unknown cluster' reset -qQ
check_local 'restore unknown cluster' restore -WQ
check_local 'switch unknown cluster' switch -qQ
check_local 'checkout unknown cluster' checkout -qQ
check_local 'branch unknown cluster' branch -vQ
check_local 'tag unknown cluster' tag -lQ
check_local 'clean unknown cluster' clean -nQ
check_local 'diff mixed unknown cluster' diff -aQ
check_local 'diff cached mixed unknown cluster' diff --cached -aQ
check_local 'diff no-index mixed unknown cluster' diff --no-index -aQ "$out/repo/file" "$out/repo/file"

# Git rejects malformed boolean assignments and unsupported negations before
# command execution.  Exercise common options in each relevant parser.
check_local 'diff flag assignment' diff --quiet=1
check_local 'log flag assignment' log --quiet=1
check_local 'status flag assignment' status --short=1
check_local 'commit flag assignment' commit --quiet=1
check_local 'rm flag assignment' rm --cached=1
check_local 'reset flag assignment' reset --quiet=1
check_local 'restore flag assignment' restore --worktree=1
check_local 'switch flag assignment' switch --quiet=1
check_local 'checkout flag assignment' checkout --quiet=1
check_local 'branch flag assignment' branch --quiet=1
check_local 'tag flag assignment' tag --annotate=1
check_local 'stash push flag assignment' stash push --quiet=1
check_local 'stash show flag assignment' stash show --quiet=1
check_local 'stash apply flag assignment' stash apply --quiet=1
check_local 'merge flag assignment' merge --quiet=1
check_local 'rebase flag assignment' rebase --no-verify=1
check_local 'cherry-pick flag assignment' cherry-pick --no-commit=1
check_local 'fetch flag assignment' fetch --quiet=1
check_local 'push flag assignment' push --quiet=1
check_local 'clone flag assignment' clone --quiet=1 "$out/clone-src" "$out/clone-flag"
check_local 'remote add flag assignment' remote add --fetch=1 peer "$out/peer.git"
check_local 'config flag assignment' config --global=1 user.name
check_local 'init flag assignment' init --bare=1 "$out/flag-repo"
check_local 'worktree add flag assignment' worktree add --detach=1 "$out/repo/flag-wt"

check_local 'rm rejected negation' rm --no-recursive
check_local 'worktree rejected negation' worktree --no-quiet
check_local 'cherry-pick rejected negation' cherry-pick --no-mainline
check_local 'fetch rejected negation' fetch --no-unshallow

check_local 'stash push missing message' stash push --message
check_local 'stash push missing short message' stash push -m
check_local 'stash push missing pathspec file' stash push --pathspec-from-file
check_local 'commit missing message' commit --message
check_local 'commit missing short message' commit -m
check_local 'add missing pathspec file' add --pathspec-from-file
check_local 'rm missing pathspec file' rm --pathspec-from-file
check_local 'reset missing pathspec file' reset --pathspec-from-file
check_local 'restore missing source' restore --source
check_local 'restore missing short source' restore -s
check_local 'tag missing message' tag --message
check_local 'tag missing short message' tag -m
check_local 'clean missing exclude' clean -e
check_local 'merge missing message' merge -m
check_local 'merge missing long message' merge --message
check_local 'merge missing cleanup' merge --cleanup
check_local 'fetch missing server option' fetch --server-option
check_local 'fetch missing short server option' fetch -o
check_local 'push missing push option' push --push-option
check_local 'push missing short push option' push -o
check_local 'clone missing branch' clone --branch
check_local 'clone missing origin' clone --origin
check_local 'clone missing template' clone --template
check_local 'init missing branch' init --initial-branch
check_local 'init missing short branch' init -b
check_local 'init missing template' init --template
check_local 'config missing file' config --file
check_local 'worktree add missing short branch' worktree add -b
check_local 'worktree add missing reason' worktree add --reason
check_local 'worktree list missing expire' worktree list --expire
check_local 'worktree prune missing expire' worktree prune --expire
check_local 'clone missing short branch' clone -b
check_local 'branch missing upstream value' branch --set-upstream-to
check_local 'branch missing short upstream value' branch -u
check_local 'rev-parse show ref format' rev-parse --show-ref-format
check_local 'rev-parse show object format' rev-parse --show-object-format
check_local 'rev-parse show object format storage' rev-parse --show-object-format=storage
check_local 'rev-parse unknown flag echoed' rev-parse --frobnicate HEAD
check_local 'clone missing short origin' clone -o
check_local 'fetch missing short option' fetch -o
check_local 'push missing short option' push -o
check_local 'add missing chmod' add --chmod
check_local 'checkout missing conflict' checkout --conflict
check_local 'ls-files missing exclude pattern' ls-files -x
check_local 'merge missing into-name' merge --into-name
check_local 'fetch missing depth' fetch --depth
check_local 'push missing repository' push --repo
check_local 'describe missing match pattern' describe --match
check_local 'describe missing exclude pattern' describe --exclude
check_local 'grep missing threads' grep --threads
check_local 'log missing output' log --output
check_local 'show missing output' show --output
check_local 'switch missing create branch' switch --create
check_local 'switch missing force-create branch' switch --force-create
check_local 'cherry-pick missing mainline' cherry-pick -m
check_local 'cherry-pick missing long mainline' cherry-pick --mainline
check_local 'rebase missing onto' rebase --onto

# Stash list/show option parsing must keep working with a populated stash.
check_local 'populated stash list optional count' stash list -n
check_local 'populated stash show no-patch' stash show -n

# rev-parse recognizes this option as a required value even though ngit does
# not implement the value-taking form yet.
check_local 'rev-parse missing prefix' rev-parse --prefix

# The no-index parser is also reached outside any repository; operands before
# --output verify that a rejected option is still parsed in the option slot.
cd "$out/no-repo" || exit 1
printf 'left\n' >left && printf 'right\n' >right || exit 1
check 'no-index outside repository unknown option' diff --no-index --no-such-opt left right
check 'no-index missing output operand' diff --no-index left right --output
check 'implicit no-index outside repository unknown option' diff --no-such-opt left right
printf 'literal\n' >--no-such-opt || exit 1
check 'literal option after separator in no-index' diff --no-index -- left --no-such-opt
cd "$out" || exit 1

check 'empty stash show unknown long option' -C "$out/empty-repo" stash show --no-such-opt
check 'empty stash show unknown short option' -C "$out/empty-repo" stash show -Q
check 'empty stash show help' -C "$out/empty-repo" stash show -h
check 'empty stash list unknown long option' -C "$out/empty-repo" stash list --no-such-opt
check 'empty stash list unknown short option' -C "$out/empty-repo" stash list -Q

printf 'unknown-options: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
