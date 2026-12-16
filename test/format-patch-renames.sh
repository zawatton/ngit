#!/bin/sh
# Compare format-patch rename and copy options with Git 2.47.3.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"
git init -q -b main "$out/r" && cd "$out/r" || exit 1
mkdir d
i=1
while [ "$i" -le 20 ]; do printf 'line %s unchanged\n' "$i"; i=$((i + 1)); done > pure
cp pure edited
cp pure threshold
git add . && git commit -qm base || exit 1
git mv pure pure-renamed
sed -i 's/line 10 unchanged/changed line 10/' edited
cp pure-renamed copy-dest
git rm -q threshold
printf 'entirely different\n' > threshold-new
git add . && GIT_AUTHOR_DATE='1700000001 +0000' GIT_COMMITTER_DATE='1700000001 +0000' git commit -qm changes || exit 1

pass=0 fail=0
check() {
  git format-patch --stdout "$@" > "$out/git" 2>&1; gs=$?
  "$ngit" format-patch --stdout "$@" > "$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1));
  else fail=$((fail + 1)); echo "FAIL format-patch $*"; diff -u "$out/git" "$out/ngit" | head -8; fi
}
options='-M -M50% --find-renames --find-renames=50% --no-renames -C -C -C --find-copies-harder'
for config in unset false true copies copy; do
  if [ "$config" = unset ]; then git config --unset diff.renames 2>/dev/null || :;
  else git config diff.renames "$config"; fi
  for opt in $options; do
    check "$opt" -1
    check --stat "$opt" -1
    check --summary "$opt" -1
    check --numstat "$opt" -1
  done
  check -1
  check -1 --no-renames
  check --no-renames -1
  check -C -C --find-copies-harder -1
  check --stdout -1
done
for args in '-M --no-renames' '--no-renames -M' '-C --no-renames' '--no-renames -C' \
            '-M50% --stat' '--stat -M50%' '-C --summary' '--summary -C'; do
  # Intentional word splitting supplies argv options.
  # shellcheck disable=SC2086
  check $args -1
done
for opt in '-M' '--no-renames' '-C' '--find-copies-harder' '--find-renames=50%'; do
  rm -rf "$out/git-dir" "$out/ngit-dir"
  git format-patch -o "$out/git-dir" "$opt" -1 >/dev/null 2>&1; gs=$?
  # shellcheck disable=SC2086
  "$ngit" format-patch -o "$out/ngit-dir" $opt -1 >/dev/null 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && diff -r "$out/git-dir" "$out/ngit-dir" >/dev/null; then pass=$((pass + 1));
  else fail=$((fail + 1)); echo "FAIL output directory $opt"; fi
done
rm -rf "$out/git-dir" "$out/ngit-dir"
git format-patch -o "$out/git-dir" -C -C -1 >/dev/null 2>&1; gs=$?
"$ngit" format-patch -o "$out/ngit-dir" -C -C -1 >/dev/null 2>&1; ns=$?
if [ "$gs" = "$ns" ] && diff -r "$out/git-dir" "$out/ngit-dir" >/dev/null; then pass=$((pass + 1));
else fail=$((fail + 1)); echo "FAIL output directory -C -C"; fi
# diff_opt_find_copies: -C after diff.renames=copies (or a second -C)
# sets find_copies_harder, which diff_setup_done turns back into copy
# detection even after --no-renames.
for config in false true copies; do
  git config diff.renames "$config"
  for args in '--find-copies-harder --no-renames' '--no-renames --find-copies-harder' \
              '-C --no-renames' '--no-renames -C' '-C -C --no-renames' \
              '-M -C' '-C -M' '-C50% --summary' '--find-copies=90% --summary' \
              '-M90% --summary' '--find-renames=10% --summary'; do
    # shellcheck disable=SC2086
    check $args -1
  done
done
git config --unset diff.renames
echo "format-patch-renames: $pass passed, $fail failed"
[ "$fail" = 0 ]
