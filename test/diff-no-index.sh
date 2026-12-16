#!/bin/sh
# diff must compare two paths as git's diff --no-index does (builtin/diff.c,
# diff-no-index.c): explicitly with --no-index before the paths, outside a
# repository, or inside one when exactly two paths remain and one lies
# outside the work tree.
# - Directories are walked in byte order; a file against a directory names
#   the file inside it; a missing path is "Could not access" (exit 1).
# - A side that is absent shows as /dev/null in names, stats and labels;
#   identical pairs are dropped, mode-only changes kept, renames detected.
# - Any difference exits 1; a wrong path count or --cached is usage (129).
# - "-" reads standard input: mode 100644, no object name, displayed as
#   "-" (nothing below the top level); it cannot stand against a directory.
# - /dev/null is an absent side; a named pipe is read like standard input.
# - Without a work tree (bare, GIT_DIR) two revisions stay a revision diff,
#   and a work-tree diff dies as git does.
# core.abbrev coverage is in test/diff-abbrev.sh; --abbrev option coverage is
# in test/diff-abbrev-option.sh.
# Usage: sh test/diff-no-index.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
p="$out/plain"
mkdir -p "$p/a/sub" "$p/b/sub" "$p/b/new" "$p/ra" "$p/rb" "$p/c/f" "$p/sa/z" "$p/sb" || exit 1
cd "$p" || exit 1
printf 'one\ntwo\nthree\n' > a/f; printf 'one\nTWO\nthree\n' > b/f
echo same > a/sub/s; echo same > b/sub/s; chmod +x b/sub/s
echo gone > a/old; echo n > b/new/n; echo z > c/f/q
printf '\0bin' > a/bin; printf '\0bin2' > b/bin
ln -s f a/l; ln -s g b/l
: > a/empty; : > b/empty2
echo q > 'a/with space'; echo r > 'b/with space'
echo 1 > a/sub.c; echo 2 > b/sub.c
printf 'l1\nl2\nl3\nl4\nl5\n' > ra/moved; printf 'l1\nl2\nl3\nl4\nl5x\n' > rb/renamed
echo k > ra/kept; echo k > rb/kept
echo t > sa/t; ln -s t sb/t; echo z > sa/z/in; echo z > sb/z
echo x > x; echo y > y
# The fixture must lie outside any repository for git and ngit alike.
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-no-index: $p is inside a repository; set TMPDIR elsewhere"; exit 1
fi
fail=0 pass=0
check() {
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ $gr = $nr ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL ($PWD) $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -6; diff "$out/ge" "$out/ne" | head -4
  fi
}
# checkin FILE ARGS: check with FILE on standard input.
checkin() {
  in=$1; shift
  git "$@" < "$in" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" < "$in" > "$out/no" 2> "$out/ne"; nr=$?
  if [ $gr = $nr ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL ($PWD) $* < $in (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -6; diff "$out/ge" "$out/ne" | head -4
  fi
}
printf '\0b' > "$out/binin"
ulimit -v 8388608
for in in "$p/y" "$p/x" /dev/null "$out/binin"; do
  for args in "x -" "- x" "- -" "a -" "- a" "--stat x -" "--name-status - x" \
              "--numstat x -" "--name-only x -" "nosuch -" "-- x -" "--no-index x -"; do
    checkin "$in" diff $args
  done
done
for args in "/dev/null x" "x /dev/null" "--stat /dev/null x" "--name-status /dev/null x" \
            "--name-only x /dev/null" "/dev/null /dev/null" "/dev/null a" "a /dev/null"; do
  check diff $args
done
# A named pipe: each command gets its own writer.
mkfifo "$out/pipe" || exit 1
for args in "x $out/pipe" "--stat $out/pipe x"; do
  (echo piped > "$out/pipe" &); timeout 20 git diff $args > "$out/go" 2> "$out/ge"; gr=$?
  (echo piped > "$out/pipe" &); timeout 60 "$ngit" diff $args > "$out/no" 2> "$out/ne"; nr=$?
  if [ $gr = $nr ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL diff $args (pipe, rc $gr/$nr)"
  fi
done
for f in "" --stat --numstat --shortstat --name-only --name-status --patch-with-stat \
         -U1 --quiet -s --no-renames -M90%; do
  for pair in "x y" "a b" "b a" "ra rb" "sa sb" "a c" "c a" "x a" "a/f b/sub" "a b/f" \
              "x x" "a/f a/f" "a/l b/l" "a/empty b/empty2"; do
    check diff $f $pair
  done
done
for args in "x nosuch" "nosuch x" "x" "x y z" "--no-index x" "--cached x y" "-- x y" \
            "--no-index -- x y" "x y --stat" "--exit-code x y" "a/with\ space b/with\ space"; do
  eval "check diff $args"
done
# Outside a repository git_diff_ui_config still reads command-line,
# environment and global config: renames, algorithm (validated with its
# source's fatal line), dirstat (a bad value only warns), rename limit with
# its warning, stat widths; a deleted file's dirstat row is /dev/.  Color
# follows --color, color.diff and color.ui like the repository diff, moved
# lines included; --check with color is refused.
cd "$p" || exit 1
printf '[diff]\n\tdirstat = lines\n\trenames = false\n' > "$out/gcfg"
printf '[diff]\n\talgorithm = bogus\n' > "$out/badalg"
for cfg in diff.renames=false diff.renames=copies diff.algorithm=patience \
  diff.algorithm=bogus diff.dirstat=lines diff.dirstat=bogus diff.renameLimit=1 \
  diff.statNameWidth=6 diff.statGraphWidth=4 color.ui=always color.diff=always \
  diff.colorMoved=plain; do
  for args in "a b" "--stat a b" "--dirstat -p a b" "-M --name-status ra rb" \
    "--stat ra rb" "--color-moved=zebra ra rb"; do
    # shellcheck disable=SC2086
    check -c "$cfg" diff --no-index $args
  done
done
for args in "--color a b" "--color=always --stat a b" "--color --color-moved=plain ra rb" \
  "--color --no-color a b" "--color=bogus a b"; do
  # shellcheck disable=SC2086
  check diff --no-index $args
done
GIT_CONFIG_GLOBAL="$out/gcfg" check diff --no-index --dirstat -p a b
GIT_CONFIG_GLOBAL="$out/badalg" check diff --no-index a b
GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=diff.renames GIT_CONFIG_VALUE_0=false check diff --no-index --stat ra rb
"$ngit" diff --no-index --color --check a b > "$out/no" 2> "$out/ne"; nr=$?
if [ $nr != 0 ] && [ ! -s "$out/no" ] && [ -s "$out/ne" ]; then pass=$((pass + 1))
else fail=$((fail + 1)); echo "FAIL --color --check refusal (rc $nr)"; fi
# Inside a repository: implicit only with a path outside the work tree.
git init -q -b main "$out/r" && cd "$out/r" || exit 1
mkdir -p d/e && echo 1 > d/x && echo 1 > d/e/y && echo 1 > g && echo 1 > main
git add -A && git commit -qm c1 || exit 1
echo 2 > d/x
for dir in . d; do
  cd "$out/r/$dir" || exit 1
  for args in "x $p/x" "--stat x $p/x" "x $p/x --stat" "x $p/x --no-index" \
              "--no-index x e/y" "--no-index ../g x" "--no-index ../g ../main" \
              "main $p/x" "$p/x $p/y" "--no-index $p/a $p/b/f" "--numstat $p/x $p/y" \
              "x y" "x $p/x $p/y" "-- x $p/x" "--name-status $p/a $p/b" \
              "--no-index d/x g" "--no-index $p/a/f ../g"; do
    check diff $args
  done
  for args in "x -" "--no-index x -" "--no-index - ../g" "-- x -" "--no-index - -" \
              "--no-index - $p/a"; do
    checkin "$p/y" diff $args
  done
done
cd "$out/r" && printf 'x -diff\n' > .gitattributes && cd d && check diff x "$p/x"
# No work tree: a bare clone, plus revision diffs through GIT_DIR from outside.
git clone -q --bare "$out/r" "$out/bare.git" && cd "$out/bare.git" || exit 1
git -C "$out/r" commit -qam c2 && git -C "$out/r" push -q "$out/bare.git" main || exit 1
for args in "" HEAD --cached "--cached HEAD~1" "HEAD~1 HEAD" "--stat HEAD~1 HEAD" \
            "HEAD~1..HEAD" "HEAD -- d/x" "--no-index $p/x $p/y" "HEAD~1 $p/x"; do
  check diff $args
done
cd "$p" || exit 1
for args in "HEAD~1 HEAD" "--stat HEAD~1 HEAD" "HEAD"; do
  GIT_DIR="$out/r/.git" check diff $args
done
echo "diff-no-index: $pass passed, $fail failed"
[ $fail = 0 ]
