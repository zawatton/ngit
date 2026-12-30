#!/bin/sh
# Compare commit previews with Git 2.47.3, including their exit status.
# Usage: TMPDIR=/outside/repository sh test/commit-dry-run.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "commit-dry-run: TMPDIR must be outside a repository"
  exit 1
fi
# A hook/editor invocation leaves evidence even when its failure is swallowed.
printf '#!/bin/sh\nprintf invoked >> "%s"\nexit 99\n' "$out/invoked" > "$out/editor"
chmod +x "$out/editor"
export GIT_EDITOR="$out/editor" EDITOR="$out/editor"
pass=0 fail=0 serial=0 prefix=.
# Hash physical bytes, not just logical index entries or reachable objects.
# This catches index refreshes, new unreachable blobs, locks and state files.
# Inodes and nanosecond timestamps also detect same-byte replacements.
snapshot() {
  (cd "$1" && find .git -type f -print | LC_ALL=C sort | while IFS= read -r f; do
    if [ "$#" -eq 2 ] && [ -s "$2" ] && grep -Fxq "$f" "$2"; then
      continue
    fi
    sha256sum "$f"
    stat -c '%i %s %y %z %n' "$f"
  done)
}
object_files() {
  (cd "$1" && find .git/objects -type f -print | LC_ALL=C sort)
}
compare_new_objects() {
  saw_blob=false
  while IFS= read -r f; do
    leaf=${f#.git/objects/}
    oid=${leaf%/*}${leaf#*/}
    type=$(git -C "$pair/git" cat-file -t "$oid") || return 1
    case "$type" in
      blob) saw_blob=true ;;
      tree) ;;
      *) return 1 ;;
    esac
    [ "$(git -C "$pair/ngit" cat-file -t "$oid")" = "$type" ] || return 1
    git -C "$pair/git" cat-file "$type" "$oid" > "$pair/git-object" || return 1
    git -C "$pair/ngit" cat-file "$type" "$oid" > "$pair/ngit-object" || return 1
    cmp "$pair/git-object" "$pair/ngit-object" || return 1
  done < "$pair/git-new-objects"
  "$saw_blob"
}
check() {
  compare_objects=false
  if [ "$1" = --compare-new-objects ]; then
    compare_objects=true
    shift
  fi
  label=$1; shift
  serial=$((serial + 1))
  pair="$out/case-$serial"
  mkdir "$pair" || exit 1
  cp -R "$fixture" "$pair/git" || exit 1
  cp -R "$fixture" "$pair/ngit" || exit 1
  snapshot "$pair/ngit" > "$pair/before"
  if "$compare_objects"; then
    object_files "$pair/git" > "$pair/git-objects-before"
    object_files "$pair/ngit" > "$pair/ngit-objects-before"
  fi
  (cd "$pair/git/$prefix" && git "$@") > "$pair/go" 2> "$pair/ge"; gr=$?
  (cd "$pair/ngit/$prefix" && "$ngit" "$@") > "$pair/no" 2> "$pair/ne"; nr=$?
  # These previews add blobs and their cache trees in Git.
  # Compare the new object paths and contents, and snapshot all other files.
  objects_match=true
  if "$compare_objects"; then
    object_files "$pair/git" > "$pair/git-objects-after"
    object_files "$pair/ngit" > "$pair/ngit-objects-after"
    comm -13 "$pair/git-objects-before" "$pair/git-objects-after" > "$pair/git-new-objects"
    comm -13 "$pair/ngit-objects-before" "$pair/ngit-objects-after" > "$pair/ngit-new-objects"
    if ! cmp "$pair/git-new-objects" "$pair/ngit-new-objects" || ! compare_new_objects; then
      objects_match=false
    fi
    snapshot "$pair/ngit" "$pair/git-new-objects" > "$pair/after"
  else
    snapshot "$pair/ngit" > "$pair/after"
  fi
  if [ "$gr" = "$nr" ] && cmp -s "$pair/go" "$pair/no" && \
     cmp -s "$pair/ge" "$pair/ne" && cmp -s "$pair/before" "$pair/after" && \
     "$objects_match" && \
     [ ! -e "$out/invoked" ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    cmp "$pair/go" "$pair/no" || :
    cmp "$pair/ge" "$pair/ne" || :
    cmp "$pair/before" "$pair/after" || :
    [ ! -e "$out/invoked" ] || echo 'hook or editor invoked'
  fi
}
new_fixture() {
  fixture="$out/$1"
  git init -q -b main "$fixture" || exit 1
  cd "$fixture" || exit 1
  git config user.name Test
  git config user.email test@example.com
  for hook in pre-commit prepare-commit-msg commit-msg post-commit; do
    cp "$out/editor" ".git/hooks/$hook" || exit 1
  done
}
# Fixture creation must not run the poison hooks.
seed_commit() { git -c core.hooksPath="$out/no-hooks" add -A && git -c core.hooksPath="$out/no-hooks" commit -qm "$1" || exit 1; }
nonascii=$(printf 'caf\303\251')
new_fixture dirty
mkdir sub untracked-dir
printf 'base\n' > tracked
printf 'base\n' > 'space name'
printf 'base\n' > "$nonascii"
printf 'base\n' > sub/nested
seed_commit first
printf 'second\n' > tracked
seed_commit second
printf 'staged\n' > tracked
printf 'staged\n' > 'space name'
git add tracked 'space name' || exit 1
printf 'unstaged\n' >> tracked
printf 'unstaged\n' > "$nonascii"
printf 'unstaged\n' > sub/nested
printf 'new\n' > untracked
printf 'new\n' > untracked-dir/file
check 'default long' commit --dry-run
for opts in '--short' '--porcelain' '--long' '-z' '--short -z' '--porcelain -z' \
  '--branch' '--short --branch' '--porcelain --branch' '--untracked-files' \
  '--untracked-files=no' '--untracked-files=normal' '--untracked-files=all' \
  '-v' '--verbose' '-v -v' '-a' '-a --short' '-a -v' '--amend' '--amend -v' \
  '--allow-empty' '--only' '-o' '--include' '--short -v' '--long -z' \
  '--amend --only'; do
  # Intentional splitting of option words.
  # shellcheck disable=SC2086
  case "$opts" in
    -a|-a\ *) check --compare-new-objects "dirty $opts" commit --dry-run $opts ;;
    *) check "dirty $opts" commit --dry-run $opts ;;
  esac
done
check 'long implies dry-run' commit --long
check 'short implies dry-run' commit --short
check 'porcelain implies dry-run' commit --porcelain
check 'NUL implies dry-run' commit -z
check 'only path' commit --dry-run --only -- tracked
check 'short only path' commit --dry-run -o -- 'space name'
check 'implicit only paths' commit --dry-run -- tracked "$nonascii"
check 'only paths warn for line ending conversion' -c core.autocrlf=true -c core.safecrlf=warn commit --short -- tracked "$nonascii"
check 'only paths reject unsafe line endings' -c core.autocrlf=true -c core.safecrlf=true commit --porcelain -- tracked
check 'include path warns once for line ending conversion' -c core.autocrlf=true -c core.safecrlf=warn commit --dry-run --include -- "$nonascii"
check 'include path' commit --dry-run --include -- "$nonascii"
check 'amend only path' commit --dry-run --amend -o -- tracked
check 'porcelain v1 rejected' commit --porcelain=v1
check 'porcelain v2 rejected' commit --porcelain=v2
check 'missing message file argument' commit --dry-run -F
check 'missing pathspec' commit --dry-run -- absent
check 'verbose config' -c commit.verbose=true commit --dry-run
check 'message ignored' commit --dry-run -m 'ignored message'
check 'message file ignored' commit --dry-run -F "$out/nonexistent-message"
check 'message and file conflict' commit --dry-run -m ignored -F "$out/nonexistent-message"
for config in 'status.short=true' 'status.branch=true' 'status.showUntrackedFiles=no' \
  'status.showUntrackedFiles=all' 'status.relativePaths=false' 'status.displayCommentPrefix=true'; do
  check "$config" -c "$config" commit --dry-run
  check "$config porcelain" -c "$config" commit --porcelain
done
check 'status.short overridden by long' -c status.short=true commit --dry-run --long
check 'status branch with short config' -c status.short=true -c status.branch=true commit --dry-run
git config core.untrackedCache true || exit 1
git status --porcelain > "$out/cache-warm" || exit 1
check 'untracked cache long' commit --dry-run
check --compare-new-objects 'untracked cache all' commit --dry-run -a
git config --unset core.untrackedCache || exit 1
# UNTR records are location-bound; do not leak one into later copied fixtures.
git update-index --no-untracked-cache || exit 1
prefix=sub
check 'subdirectory long' commit --dry-run
check 'subdirectory short' commit --short
check 'subdirectory path' commit --dry-run --only -- nested
check 'subdirectory porcelain path' commit --porcelain --only -- nested
check 'subdirectory root-relative path' -c status.relativePaths=false commit --dry-run --only -- nested
check 'subdirectory root paths' -c status.relativePaths=false commit --dry-run
prefix=.
git checkout -q --detach HEAD || exit 1
check 'detached long' commit --dry-run
check 'detached branch' commit --short --branch
new_fixture verbose
mkdir 'a b'
printf 'base\n' > 'a b/file'
seed_commit base
printf 'staged\n' > 'a b/file'
git add . || exit 1
printf 'work tree\n' >> 'a b/file'
check 'verbose prefix-like path bytes' commit --dry-run -v -v
git reset --hard -q HEAD || exit 1
printf 'only unstaged\n' >> 'a b/file'
check 'verbose only unstaged summary ordering' commit --dry-run -v -v
new_fixture clean
printf 'base\n' > tracked
seed_commit base
check 'clean' commit --dry-run
check 'clean hidden untracked' commit --dry-run -uno
check 'clean allow-empty' commit --dry-run --allow-empty
check 'clean amend' commit --dry-run --amend
check 'root amend verbose' commit --dry-run --amend -v
new_fixture initial
check 'initial empty' commit --dry-run
check 'initial allow-empty' commit --dry-run --allow-empty
check 'initial amend' commit --dry-run --amend
printf 'first\n' > 'space name'
printf 'first\n' > "$nonascii"
git add . || exit 1
check 'initial staged' commit --dry-run
check 'initial porcelain' commit --porcelain --branch
check 'initial verbose' commit --dry-run --verbose
# Make real merge state, first resolved and then unmerged.
new_fixture merge
printf 'base\n' > tracked
seed_commit base
git checkout -qb side
printf 'side\n' > tracked
seed_commit side
git checkout -q main
printf 'main\n' > tracked
seed_commit main
git -c core.hooksPath="$out/no-hooks" merge --no-commit side > "$out/merge.out" 2> "$out/merge.err" || :
check 'unmerged long' commit --dry-run
check 'unmerged porcelain' commit --porcelain
check 'unmerged all' commit --dry-run -a
check 'unmerged only refused' commit --dry-run --only -- tracked
printf 'new staged file\n' > unrelated
git add unrelated || exit 1
check 'unmerged with staged change' commit --dry-run
check 'unmerged include' commit --dry-run --include -- unrelated
git reset -q -- unrelated || exit 1
rm unrelated
printf 'resolved\n' > tracked
git add tracked || exit 1
check 'merge resolved long' commit --dry-run
check 'merge resolved short' commit --short
check 'merge resolved verbose' commit --dry-run -v
git checkout HEAD -- tracked || exit 1
check 'empty resolved merge' commit --dry-run
printf 'commit-dry-run: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
