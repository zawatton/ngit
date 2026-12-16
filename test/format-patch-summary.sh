#!/bin/sh
# Compare format-patch diff summaries and numeric stats with Git, including
# their placement in mail bodies and output-directory file names.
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
printf 'one\ntwo\n' > old && git add old && git commit -qm base || exit 1
git mv old renamed
chmod +x renamed
printf '\000binary\377\n' > blob
git add renamed blob && GIT_AUTHOR_DATE='1700000001 +0000' GIT_COMMITTER_DATE='1700000001 +0000' git commit -qm 'rename mode and binary' || exit 1
git checkout -q -b side HEAD^ || exit 1
printf 'side\n' > side && git add side && GIT_AUTHOR_DATE='1700000002 +0000' GIT_COMMITTER_DATE='1700000002 +0000' git commit -qm 'side addition' || exit 1
git checkout -q main || exit 1
printf 'three\n' >> renamed && git add renamed && GIT_AUTHOR_DATE='1700000003 +0000' GIT_COMMITTER_DATE='1700000003 +0000' git commit -qm 'text change' || exit 1
GIT_AUTHOR_DATE='1700000004 +0000' GIT_COMMITTER_DATE='1700000004 +0000' \
  git merge -q --no-ff -m merge side || exit 1

pass=0 fail=0
check() {
  git format-patch --stdout "$@" > "$out/git" 2>&1; gs=$?
  "$ngit" format-patch --stdout "$@" > "$out/ngit" 2>&1; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL format-patch $*"
    diff -u "$out/git" "$out/ngit" | head -8
  fi
}
check_dir() {
  rm -rf "$out/patches"
  git format-patch -o "$out/patches" "$@" >"$out/git-list" 2>&1; gs=$?
  sed 's|.*/||' "$out/git-list" > "$out/git-names"
  rm -rf "$out/git-dir"
  cp -R "$out/patches" "$out/git-dir"
  rm -rf "$out/patches"
  "$ngit" format-patch -o "$out/patches" "$@" >"$out/ngit-list" 2>&1; ns=$?
  sed 's|.*/||' "$out/ngit-list" > "$out/ngit-names"
  if [ "$gs" = "$ns" ] && cmp -s "$out/git-names" "$out/ngit-names" &&
     diff -r "$out/git-dir" "$out/patches" >/dev/null; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL output directory format-patch $*"
    diff -u "$out/git-list" "$out/ngit-list" | head -8
  fi
}

# Exercise all pairs and triples so each switch is tested alone and in
# combination, with commits on both sides of a merge in the selected range.
opts='--stat --numstat --summary --no-stat'
for a in $opts; do
  for b in $opts; do
    for c in $opts; do
      check "$a" "$b" "$c" -M -2
    done
  done
done
for arg in '--stat-width=60' '--stat-name-width=24' '--stat-graph-width=12' \
           '--stat-count=1' '--stat=60,24,1' '--numstat' '--summary' \
           '--stat --numstat' '--stat --summary' '--numstat --summary' \
           '--stat --no-stat' '--no-stat --summary' '--no-stat --numstat'; do
  # Intentional word splitting passes each option as a separate argv item.
  # shellcheck disable=SC2086
  check -M $arg -2
  # shellcheck disable=SC2086
  check_dir -M $arg -2
done
for format in --stat --numstat --summary --no-stat; do
  for range in 'HEAD~2..HEAD' 'HEAD~3..HEAD'; do
    check -M "$format" "$range"
    check -p -M "$format" "$range"
  done
done
# builtin/log.c: -p alone is --no-stat; a later --stat brings the stat back.
for args in '-p' '-p --stat' '--stat -p' '-p --summary' '-p --numstat'; do
  # shellcheck disable=SC2086
  check $args -1
  # shellcheck disable=SC2086
  check $args -2
done
for format in --stat --numstat --summary --no-stat; do
  check "$format" -M -1
  check "$format" -M -2
  check_dir "$format" -M -2
done
for format in --stat --numstat --summary --no-stat; do
  check_dir "$format" -M 'HEAD~3..HEAD'
done
# diff.c:diff_flush separates the stats from the patch after numstat,
# shortstat, dirstat by lines, or a non-empty summary, but not after a
# plain dirstat.
for args in '--dirstat --numstat' '--dirstat --shortstat' '--dirstat --summary' \
            '--dirstat=lines --summary' '--dirstat=lines' '--dirstat=files --numstat' \
            '--dirstat --numstat --summary' '--dirstat=0' '--dirstat=0 --summary' \
            '--dirstat=files,0 --shortstat' '--dirstat --shortstat --summary'; do
  for range in -1 -3 -5; do
    # shellcheck disable=SC2086
    check $args -M $range
  done
done
# format-patch leaves the stat widths at 0, so diff.statNameWidth and
# diff.statGraphWidth do not apply (log.c never calls init_diffstat_widths).
for cfg in diff.statNameWidth=4 diff.statGraphWidth=2; do
  for args in '--stat' '--numstat --stat' '--stat --summary' '--stat-width=60'; do
    git -c "$cfg" format-patch --stdout $args -M -3 > "$out/git" 2>&1; gs=$?
    "$ngit" -c "$cfg" format-patch --stdout $args -M -3 > "$out/ngit" 2>&1; ns=$?
    if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit"; then pass=$((pass + 1))
    else fail=$((fail + 1)); echo "FAIL -c $cfg format-patch $args"; diff -u "$out/git" "$out/ngit" | head -8; fi
  done
done
echo "format-patch-summary: $pass passed, $fail failed"
[ "$fail" = 0 ]
