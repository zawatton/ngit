#!/bin/sh
# ngit diff --color[=WHEN] and color.diff / color.ui must match git byte
# for byte (and in exit status): work tree, index and tree diffs,
# whitespace errors, a conflicted (combined) diff, stat and summary
# formats, and the option and config precedence (color.diff over
# color.ui) in diff, log and show; show's tag and tree headers.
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
echo "diff-color: $pass passed, $fail failed"
[ $fail = 0 ]
