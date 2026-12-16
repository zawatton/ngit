#!/bin/sh
# Compare format-patch --cover-letter with Git: the cover mail (committer
# From/Date, subject and blurb from branch descriptions, shortlog, series
# diffstat), numbering, output directories and the cover configuration.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME='Cover Writer' GIT_COMMITTER_EMAIL=cover@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0900'
ngit="$root/bin/ngit"
git init -q -b main "$out/r" && cd "$out/r" || exit 1
n=0
commit() {
  n=$((n + 1))
  GIT_AUTHOR_DATE="17000000$n +0000" git commit -q "$@" || exit 1
}
printf 'one\ntwo\n' > a && git add a && commit -m base
printf 'b\n' > b && git add b && commit -m 'add b'
printf 'three\n' >> a && GIT_AUTHOR_NAME=Zed GIT_AUTHOR_EMAIL=zed@example.com \
  commit -am 'change a with a fairly long subject line that needs wrapping in the shortlog output'
git mv b bb && commit -m 'rename b'
GIT_AUTHOR_NAME=Alice GIT_AUTHOR_EMAIL=alice@example.com commit --allow-empty -m '[PATCH v2] prefixed subject'
printf 'c\n' > c && git add c && GIT_AUTHOR_NAME=Zed GIT_AUTHOR_EMAIL=zed@example.com \
  commit -m 'add c' -m 'with a body'
git checkout -q -b side HEAD~2 || exit 1
printf 'side\n' > side && git add side && commit -m 'side work'
git checkout -q main || exit 1
GIT_AUTHOR_DATE='1700000099 +0000' git merge -q --no-ff -m merge side || exit 1
printf 'after\n' >> c && commit -am 'after merge'
git branch -q topic HEAD~1
git tag v1 HEAD~4

pass=0 fail=0
# A leading "-c KEY=VALUE" (no spaces) goes before the subcommand.
pre=
take_config() {
  pre=
  if [ "$1" = -c ]; then pre="-c $2"; fi
}
check() {
  take_config "$@"; [ -n "$pre" ] && shift 2
  # shellcheck disable=SC2086
  git $pre format-patch "$@" > "$out/git" 2>&1; gs=$?
  # shellcheck disable=SC2086
  "$ngit" $pre format-patch "$@" > "$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL format-patch $*"
    diff -u "$out/git" "$out/ngit" | head -12
  fi
}
check_dir() {
  take_config "$@"; [ -n "$pre" ] && shift 2
  rm -rf "$out/patches"
  # shellcheck disable=SC2086
  git $pre format-patch -o "$out/patches" "$@" >"$out/git-list" 2>&1; gs=$?
  sed 's|.*/||' "$out/git-list" > "$out/git-names"
  rm -rf "$out/git-dir"
  if [ -d "$out/patches" ]; then cp -R "$out/patches" "$out/git-dir"; else mkdir "$out/git-dir"; fi
  rm -rf "$out/patches"
  # shellcheck disable=SC2086
  "$ngit" $pre format-patch -o "$out/patches" "$@" >"$out/ngit-list" 2>&1; ns=$?
  [ -d "$out/patches" ] || mkdir "$out/patches"
  sed 's|.*/||' "$out/ngit-list" > "$out/ngit-names"
  if [ "$gs" = "$ns" ] && cmp -s "$out/git-names" "$out/ngit-names" &&
     diff -r "$out/git-dir" "$out/patches" >/dev/null; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL output directory format-patch $*"
    diff -u "$out/git-list" "$out/ngit-list" | head -8
    diff -r "$out/git-dir" "$out/patches" | head -12
  fi
}
# Refusals that git accepts: ngit must fail loudly, not print a wrong cover.
check_refused() {
  take_config "$@"; [ -n "$pre" ] && shift 2
  # shellcheck disable=SC2086
  if "$ngit" $pre format-patch "$@" >"$out/ngit" 2>&1; then
    fail=$((fail + 1)); echo "FAIL not refused: format-patch $*"
  elif grep -q 'not supported' "$out/ngit"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL refusal message: format-patch $*"; head -3 "$out/ngit"
  fi
}

ranges='-1 -2 -3 -9 HEAD~1 HEAD~3 HEAD~3..HEAD v1 v1..main topic~2..topic main~2..main HEAD^! HEAD..HEAD'
for range in $ranges; do
  check --stdout --cover-letter "$range"
  check_dir --cover-letter "$range"
done
for opts in '-n' '-N' '-k' '--no-numbered' '-n -N'; do
  for range in -1 -3; do
    # shellcheck disable=SC2086
    check --stdout --cover-letter $opts "$range"
  done
done
check --stdout --cover-letter --no-cover-letter -2
check --stdout --no-cover-letter --cover-letter -2
check --stdout --cover-letter -2 -- a
check --stdout --cover-letter -4 -- c bb
check_dir --cover-letter -4 -- c
for args in '-3' '-1' '-k -2'; do
  # shellcheck disable=SC2086
  git format-patch --cover-letter --output="$out/git.mbox" $args >/dev/null 2>&1
  # shellcheck disable=SC2086
  "$ngit" format-patch --cover-letter --output="$out/ngit.mbox" $args >/dev/null 2>&1
  if grep -q 'BLURB HERE' "$out/git.mbox" && cmp -s "$out/git.mbox" "$out/ngit.mbox"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL format-patch --cover-letter --output $args"
  fi
done
check --stdout --cover-letter -k -3

# format.coverLetter, overridden by the command line.
for value in true false auto yes 0; do
  for range in -1 -3; do
    check -c "format.coverLetter=$value" --stdout "$range"
    check -c "format.coverLetter=$value" --stdout --no-cover-letter "$range"
    check -c "format.coverLetter=$value" --stdout --cover-letter "$range"
  done
  check_dir -c "format.coverLetter=$value" -3
done

# Branch descriptions and --cover-from-description modes.
desc_short='Short series title

First paragraph of the blurb
continues here.

Second paragraph.   '
desc_long='This first paragraph is a rather long one that goes on well past the one hundred byte limit for auto
so auto keeps it as the message.

Tail.'
desc_one='Only a subject line'
for desc in "$desc_short" "$desc_long" "$desc_one"; do
  git config branch.main.description "$desc"
  git config branch.topic.description "$desc"
  for mode in default none message subject auto; do
    for range in -2 HEAD~2 main~2..main topic~2..topic 'main -2' HEAD~2..HEAD; do
      # shellcheck disable=SC2086
      check --stdout --cover-letter --cover-from-description="$mode" $range
    done
    check -c "format.coverFromDescription=$mode" --stdout --cover-letter -2
    check -c "format.coverFromDescription=none" --stdout --cover-letter \
      --cover-from-description "$mode" -2
  done
  check --stdout --cover-letter v1..main
  check --stdout --cover-letter HEAD~1^..HEAD
done
printf 'From a file\n\nBody from the file.\n' > "$out/desc"
check --stdout --cover-letter --description-file="$out/desc" -2
check --stdout --cover-letter --description-file "$out/desc" \
  --cover-from-description=subject -2
check --stdout --cover-letter --cover-from-description=bogus -2
check --stdout --cover-from-description=bogus -2
check -c format.coverFromDescription=bogus --stdout -1
git config --unset branch.main.description
git config --unset branch.topic.description

# Detached HEAD has no branch description.
git config branch.main.description 'Not used when detached'
git checkout -q --detach HEAD || exit 1
check --stdout --cover-letter -2
check --stdout --cover-letter HEAD~2
check --stdout --cover-letter main~2..main
git checkout -q main || exit 1
git config --unset branch.main.description

# Non-ASCII identities and subjects, a mailmap, and a series of twelve.
printf 'x\n' > x && git add x &&
  GIT_AUTHOR_NAME="$(printf 'Jos\303\251 M\303\274ller')" GIT_AUTHOR_EMAIL=jose@example.com \
  commit -m "$(printf 'caf\303\251 subject')"
check --stdout --cover-letter -2
check --stdout --cover-letter -1
GIT_COMMITTER_NAME="$(printf 'Cr\303\251ateur')"
check --stdout --cover-letter -3
GIT_COMMITTER_NAME='Cover Writer'
printf 'Real Zed <zed@example.com>\n' > .mailmap
check --stdout --cover-letter -9
rm .mailmap
i=0
while [ $i -lt 11 ]; do
  i=$((i + 1)); printf '%s\n' "$i" >> many && git add many && commit -m "many $i"
done
check --stdout --cover-letter -12
check_dir --cover-letter -12
check --stdout --cover-letter -n -k -2

git mv many many-renamed && commit -m 'rename many'
cp many-renamed many-copy && printf 'more\n' >> x && git add many-copy x && commit -m 'copy many'
# Rename detection reaches the series diffstat (show_diffstat copies the
# diff options): the range renames b and creates c, so copies differ too.
for value in false true copies; do
  for opts in '' '-M' '--no-renames' '-C' '-C -C' '--find-copies-harder' '-M90%'; do
    # shellcheck disable=SC2086
    check -c "diff.renames=$value" --stdout --cover-letter $opts -2
  done
done

# Options whose effect on the cover diffstat is not ported.
check_refused --stdout --cover-letter --stat -2
check_refused --stdout --cover-letter -M --stat -2
check_refused --stdout --cover-letter --color=always -2
check_refused -c format.coverLetter=true --stdout --numstat -2

echo "format-patch-cover: $pass passed, $fail failed"
[ "$fail" = 0 ]
