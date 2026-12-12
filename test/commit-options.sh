#!/bin/sh
# Compare real git commit options with ngit, including the resulting commit and index.
# Usage: TMPDIR=/outside/repository sh test/commit-options.sh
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
export GIT_AUTHOR_DATE='1700000100 +0000' GIT_COMMITTER_DATE='1700000200 +0000'
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/no-hooks" || exit 1
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo 'commit-options: TMPDIR must be outside a repository'
  exit 1
fi
cat > "$out/editor" <<EOF
#!/bin/sh
printf '\neditor addition\n' >> "\$1"
EOF
chmod +x "$out/editor" || exit 1
export GIT_EDITOR="$out/editor" EDITOR="$out/editor"
printf 'file message\n\n# comment\n' > "$out/message"
printf 'template subject\n\n# template comment\n' > "$out/template"
printf 'folded\nsubject\n\nfirst body line\nsecond body line\n# base comment\n' > "$out/base-message"
printf 'tracked\n' > "$out/pathspec"
printf 'tracked\0' > "$out/pathspec-nul"
printf '"space file"\n' > "$out/pathspec-cquote"
pass=0 fail=0 serial=0

fixture="$out/fixture"
git init -q -b main "$fixture" || exit 1
(cd "$fixture" && git config user.name Test && git config user.email test@example.com &&
  printf 'base\n' > tracked && printf 'base\n' > other && printf 'base\n' > 'space file' && git add -A &&
  GIT_AUTHOR_NAME='Fixture Author' GIT_AUTHOR_EMAIL=fixture@example.com \
    GIT_AUTHOR_DATE='1600000100 +0000' \
    git -c core.hooksPath="$out/no-hooks" commit -q -F "$out/base-message") || exit 1

check() {
  label=$1; shift
  serial=$((serial + 1)); pair="$out/case-$serial"
  mkdir "$pair" || exit 1
  cp -R "$fixture" "$pair/git" || exit 1
  cp -R "$fixture" "$pair/ngit" || exit 1
  # Every case starts with identical staged and unstaged changes.
  for side in git ngit; do
    (cd "$pair/$side" && printf 'staged\n' > tracked && git add tracked &&
      printf 'worktree\n' >> tracked && printf 'new\n' > other && git add other &&
      printf 'changed\n' > 'space file' && git add 'space file') || exit 1
  done
  (cd "$pair/git" && git "$@") >"$pair/go" 2>"$pair/ge"; gr=$?
  (cd "$pair/ngit" && "$ngit" "$@") >"$pair/no" 2>"$pair/ne"; nr=$?
  git -C "$pair/git" cat-file commit HEAD >"$pair/gcommit" 2>"$pair/gce"; gcr=$?
  git -C "$pair/ngit" cat-file commit HEAD >"$pair/ncommit" 2>"$pair/nce"; ncr=$?
  git -C "$pair/git" ls-files --stage -v -z >"$pair/gindex" 2>"$pair/gie"; gir=$?
  git -C "$pair/ngit" ls-files --stage -v -z >"$pair/nindex" 2>"$pair/nie"; nir=$?
  if [ "$gr" = "$nr" ] && cmp -s "$pair/go" "$pair/no" && \
     cmp -s "$pair/ge" "$pair/ne" && [ "$gcr" = "$ncr" ] && \
     cmp -s "$pair/gcommit" "$pair/ncommit" && \
     [ "$gir" = "$nir" ] && cmp -s "$pair/gindex" "$pair/nindex"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    diff -u "$pair/go" "$pair/no" || :
    diff -u "$pair/ge" "$pair/ne" || :
    diff -u "$pair/gcommit" "$pair/ncommit" || :
    cmp "$pair/gindex" "$pair/nindex" || :
  fi
}
check_preview() {
  label=$1; shift
  check "$label" commit --dry-run "$@"
}

# Message sources and commit metadata: Git 2.47.3 long and short spellings.
check '-m' commit -m 'explicit message'
check '--message=' commit --message=equals-message
check '--message separate' commit --message 'separate long message'
check '-m attached' commit -mAttached
check 'repeated -m' commit -m first -m second
check 'empty -m' commit -m ''
check 'empty then body verbatim' commit --cleanup=verbatim -m '' -m body
check 'body then empty verbatim' commit --cleanup=verbatim -m body -m ''
check 'two empty messages allowed' commit --cleanup=verbatim --allow-empty-message -m '' -m ''
check '-F' commit -F "$out/message"
check '-F attached' commit -F"$out/message"
check '--file=' commit --file="$out/message"
check '--file separate' commit --file "$out/message"
check '-C' commit -C HEAD
check '-C attached' commit -CHEAD
check '--reuse-message=' commit --reuse-message=HEAD
check '--reuse-message separate' commit --reuse-message HEAD
check '-c' commit -c HEAD
check '-c attached' commit -cHEAD
check '--reedit-message=' commit --reedit-message=HEAD
check '--reedit-message separate' commit --reedit-message HEAD
check '-t' commit -t "$out/template"
check '-t attached' commit -t"$out/template"
check '--template=' commit --template="$out/template"
check '--template separate' commit --template "$out/template"
check '--author equals' commit --author='Other Person <other@example.com>' -m author
check '--author separate' commit --author 'Other Person <other@example.com>' -m author
check '--date equals' commit --date='@1700000300 +0000' -m dated
check '--date separate' commit --date '@1700000300 +0000' -m dated
check '--cleanup=verbatim' commit --cleanup=verbatim -F "$out/message"
check '--cleanup=strip' commit --cleanup=strip -F "$out/message"
check '--cleanup=whitespace' commit --cleanup=whitespace -F "$out/message"
check '--cleanup=scissors' commit --cleanup=scissors -F "$out/message"
check '--cleanup=default' commit --cleanup=default -F "$out/message"
check '--cleanup separate' commit --cleanup verbatim -F "$out/message"
check 'cleanup config' -c commit.cleanup=verbatim commit -F "$out/message"
check '--trailer equals' commit --trailer='Reviewed-by: Test <test@example.com>' -m trailer
check '--trailer separate' commit --trailer 'Reviewed-by: Test <test@example.com>' -m trailer
check '--trailer with equals' commit --trailer='Custom=field: value' -m trailer-equals
check '--pathspec-from-file' commit --pathspec-from-file="$out/pathspec" -m pathspec
check '--pathspec-from-file separate' commit --pathspec-from-file "$out/pathspec" -m pathspec
check '--pathspec-file-nul' commit --pathspec-from-file="$out/pathspec-nul" --pathspec-file-nul -m pathspec
check '--pathspec-from-file NUL separate' commit --pathspec-from-file "$out/pathspec-nul" --pathspec-file-nul -m pathspec
check '--pathspec-from-file C-quoted' commit --pathspec-from-file="$out/pathspec-cquote" -m c-quoted
check '--author overrides -C' commit --author='Override <override@example.com>' -C HEAD
check '--date overrides -C' commit --date='@1700000301 +0000' -C HEAD
check '--author overrides -c' commit --author='Override <override@example.com>' -c HEAD
check '--date overrides -c' commit --date='@1700000302 +0000' -c HEAD

# Editor-driven message changes, edit suppression, and the principal combinations.
check 'editor default' commit
check 'explicit edit' commit --edit -m edited
check 'reuse edit' commit --reedit-message=HEAD
check 'amend message' commit --amend -m amended
check 'amend author override' commit --amend --author='Override <override@example.com>' -m amended
check 'amend date override' commit --amend --date='@1700000303 +0000' -m amended
check 'amend reuse' commit --amend -C HEAD
check 'amend reedit' commit --amend -c HEAD
check 'amend no edit' commit --amend --no-edit
check 'amend configured strip no-edit' -c commit.cleanup=strip commit --amend --no-edit
check 'fixup' commit --fixup=HEAD
check 'fixup separate' commit --fixup HEAD
check 'fixup with -a' commit -a --fixup=HEAD
check 'fixup no-edit' commit --fixup=HEAD --no-edit
check 'fixup amend option' commit --fixup=HEAD --amend
check 'fixup paths' commit --fixup=HEAD -- tracked
check 'fixup amend no-edit' commit --fixup=amend:HEAD --no-edit
check 'fixup amend with -a' commit -a --fixup=amend:HEAD
check 'fixup amend paths' commit --fixup=amend:HEAD -- tracked
check 'fixup reword no-edit' commit --fixup=reword:HEAD --no-edit
check 'fixup reword with -a' commit -a --fixup=reword:HEAD
check 'fixup reword paths' commit --fixup=reword:HEAD -- tracked
check 'fixup reword no-edit paths' commit --fixup=reword:HEAD --no-edit -- tracked
check 'fixup reword no-edit pathspec file' commit --fixup=reword:HEAD --no-edit --pathspec-from-file "$out/pathspec"
check 'reword configured strip no-edit' -c commit.cleanup=strip commit --fixup=reword:HEAD --no-edit
check 'fixup reword include paths' commit --fixup=reword:HEAD -i -- tracked
check 'fixup reword only paths' commit --fixup=reword:HEAD -o -- tracked
check 'fixup reword author override' commit --fixup=reword:HEAD --author='Override <override@example.com>'
check 'fixup reword date override' commit --fixup=reword:HEAD --date='@1700000304 +0000'
check 'fixup amend' commit --fixup=amend:HEAD
check 'fixup configured verbatim with message' -c commit.cleanup=verbatim commit --fixup=HEAD -m 'fixup with trailing spaces   '
check 'fixup reword' commit --fixup=reword:HEAD
check 'squash' commit --squash=HEAD
check 'squash separate' commit --squash HEAD
check 'squash with -a' commit -a --squash=HEAD
check 'squash no-edit' commit --squash=HEAD --no-edit
check 'squash paths' commit --squash=HEAD -- tracked
check 'squash reuse message' commit --squash=HEAD -C HEAD
check 'squash file message' commit --squash=HEAD -F "$out/message"
check '-a message' commit -a -m all
check '-a --no-edit amend' commit -a --amend --no-edit
check 'paths message' commit -m paths -- tracked
check 'amend paths' commit --amend -m amend-paths -- tracked
check 'cleanup editor' commit --cleanup=verbatim
check_preview 'untracked bare option' -u
check_preview 'untracked all attached' -uall
check_preview 'untracked normal equals' --untracked-files=normal
check_preview 'untracked no equals' --untracked-files=no
check_preview 'untracked all equals' --untracked-files=all

# Invalid revisions, incompatible message sources/options, and argument errors.
check 'invalid reuse revision' commit -C missing-revision
check 'tree object as reuse target' commit -C 'HEAD^{tree}'
check 'invalid fixup revision' commit --fixup=missing-revision
check 'invalid squash revision' commit --squash=missing-revision
check 'fixup plus message' commit --fixup=HEAD -m supplied
check 'reword plus message' commit --fixup=reword:HEAD -m supplied
check 'fixup amend plus message' commit --fixup=amend:HEAD -m supplied
check 'squash plus message' commit --squash=HEAD -m supplied
check 'bad fixup submode' commit --fixup=unknown:HEAD
check 'fixup and squash together' commit --fixup=HEAD --squash=HEAD
check 'fixup amend plus amend' commit --fixup=amend:HEAD --amend
check 'fixup reword plus amend' commit --fixup=reword:HEAD --amend
check 'squash plus amend' commit --squash=HEAD --amend
check 'message and file conflict' commit -m one -F "$out/message"
check 'message and reuse conflict' commit -m one -C HEAD
check 'all and paths conflict' commit -a -m conflict -- tracked
check 'all with pathspec file' commit -a -m conflict --pathspec-from-file="$out/pathspec"
check 'include only conflict' commit --include --only tracked -m conflict
check 'missing message' commit -m
check 'missing author' commit --author
check 'missing trailer value' commit --trailer
check 'unknown cleanup mode' commit --cleanup=invalid -m invalid
check 'unknown option' commit --definitely-not-a-commit-option

printf 'commit-options: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
