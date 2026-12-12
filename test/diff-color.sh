#!/bin/sh
# ngit diff --color[=WHEN] and color.diff / color.ui must match git byte
# for byte (and in exit status): work tree, index and tree diffs,
# whitespace errors, a conflicted (combined) diff, stat and summary
# formats, and the option and config precedence (color.diff over
# color.ui) in diff, log and show; show's tag and tree headers; and
# format-patch --color, which colors only the diff of each mail.
# Usage: sh test/diff-color.sh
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
pass=0 fail=0
check() {
  # shellcheck disable=SC2068
  git $@ > "$out/g" 2>&1; gs=$?
  # shellcheck disable=SC2068
  "$ngit" $@ > "$out/n" 2>&1; ns=$?
  if [ $gs = $ns ] && cmp -s "$out/g" "$out/n"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL ($gs/$ns): $*"; diff "$out/g" "$out/n" | head -6 | cat -A; fi
}

git init -q -b main "$out/r" && cd "$out/r" || exit 1
printf 'a\nb\nc\nd\ne\n' > f.txt
printf 'x\ny\n' > g.txt
printf 'a\0b' > bin.dat
git add . && git commit -qm base || exit 1
printf 'a  \nB\n \tc\nd\ne\n\n' > f.txt
printf 'x\n' > g.txt
printf 'new\n' > n.txt
printf 'a\0c' > bin.dat
git add n.txt
for a in "diff --color" "diff --color=always --stat" "diff --color --cached" \
    "diff --color HEAD" "diff --color=always -p --stat --summary HEAD" \
    "diff --color=auto" "diff --no-color" "diff --color=never --color" "diff --color --exit-code" \
    "diff --color --name-status HEAD" "diff --color --numstat HEAD" "diff --color=bogus"; do
  check $a
done
git config color.ui always; check diff; check diff --no-color
git config color.diff never; check diff; check diff --color
check log -p -1; check show; check show --no-color
git config color.ui always; git config --unset color.diff
check log -p -1; check show HEAD^{tree}
git config color.ui never; git config color.diff always
check log -p -1; check show; check log --no-color -1
git config --unset color.diff; git config --unset color.ui
git tag -a -m 'release notes' v1 HEAD && git -c advice.nestedTag=false tag -a -m 'outer' v1o v1
check show --color v1; check show --color v1o; check show --color --oneline v1
check show --color HEAD^{tree} HEAD:f.txt HEAD; check show --color=bogus HEAD
git commit -qam work
git checkout -qb side HEAD~1 && printf 'a\nside\nc\nd\ne\n' > f.txt && git commit -qam side
git merge -q main >/dev/null 2>&1
check diff --color; check diff --color --stat; check diff --color --cached
check log --color=bogus -1
# format-patch colors only with --color (never from config), and only
# its diff: not the headers, a message that looks like a diff, or the
# signature.  Files written with -o are colored too.
git checkout -q -f main && git reset -q --hard && git clean -qfd
printf 'look\n\n---\n f.txt | 3 ++-\ndiff --git a/x b/x\n-- \n+added\n' > "$out/msg"
long=a-directory-name-long-enough/to-push-the-stat/past-seventy-two-columns.txt
mkdir -p "$(dirname "$long")" && seq 1 200 > "$long"
printf 'x  \ny\n\n' > g.txt && printf 'a\0new' > new.dat && git add . && git commit -qF "$out/msg"
printf 'rm\n' >> g.txt && git commit -qam second -m "plain body"
check format-patch --stdout --color -2; check format-patch --stdout -2
check format-patch --stdout --color=auto -1; check format-patch --stdout --color --no-color -1
check format-patch --stdout --color=bogus -1
git config color.ui always; check format-patch --stdout -1; git config --unset color.ui
git config color.diff always; check format-patch --stdout -1; git config --unset color.diff
git format-patch --color -2 -o "$out/pg" >/dev/null; "$ngit" format-patch --color -2 -o "$out/pn" >/dev/null
if [ "$(ls "$out/pg")" = "$(ls "$out/pn")" ] && [ "$(cat "$out"/pg/*)" = "$(cat "$out"/pn/*)" ]; then
  pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL: format-patch --color -o"; fi
# A name with a space ends its ---/+++ line with a tab, printed after the
# reset (diff.c); add, modify, rename and delete such names.
printf 'x\n' > 'sp a.txt' && printf 'y\n' > 'sp b.txt' && git add . && git commit -qm spaces
printf 'x2\n' >> 'sp a.txt' && git mv 'sp b.txt' 'sp c.txt' && printf 'n\n' > 'sp new.txt' && git add . && git commit -qm spaces2
check log --color -p -1; check show --color --stat -p; check diff --color HEAD~1 HEAD
check diff --color -R HEAD~1 HEAD; check log --color -p --graph -2
printf 'w\n' >> 'sp a.txt'; git rm -q 'sp c.txt'; check diff --color; check diff --color --cached
git reset -q --hard
# The blank-at-eof marker lines (a NUL, then "E ") must never leak.
if "$ngit" format-patch --stdout -2 | od -An -c | tr -s ' ' | grep -q '\\0 E'; then
  fail=$((fail + 1)); echo "FAIL: marker leaked"; else pass=$((pass + 1)); fi
echo "diff-color: $pass passed, $fail failed"
[ $fail = 0 ]
