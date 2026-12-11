#!/bin/sh
# Compare clustered short-option parsing with Git.
# Usage: TMPDIR=/outside/repository sh test/short-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/base" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "short-options: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  git -C "$out/base" "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" -C "$out/base" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
  fi
}
check_ngit_diff_reject() {
  label=$1; expected=$2; shift 2
  "$ngit" -C "$out/base" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  printf 'unsupported diff option %s\n' "$expected" >"$out/expected"
  if [ "$nr" -eq 128 ] && [ ! -s "$out/no" ] && cmp -s "$out/expected" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: expected exit 128 and unsupported diff option $expected (rc $nr)"
    diff "$out/expected" "$out/ne" | head -6
  fi
}
check_git_accepts_diff_option() {
  label=$1; shift
  git -C "$out/base" diff "$@" >"$out/go" 2>"$out/ge"; gr=$?
  if [ "$gr" -eq 0 ]; then pass=$((pass + 1)); else
    fail=$((fail + 1)); echo "FAIL $label: Git rejected option (rc $gr)"
    cat "$out/ge"
  fi
}
check_pair_in() {
  fixture=$1; label=$2; shift 2
  g="$out/$pass-git" n="$out/$pass-ngit"
  cp -a "$fixture" "$g" && cp -a "$fixture" "$n" || exit 1
  git -C "$g" "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" -C "$n" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  git -C "$g" status --porcelain=v1 -uall >"$out/gs" || exit 1
  git -C "$n" status --porcelain=v1 -uall >"$out/ns" || exit 1
  git -C "$g" show-ref >"$out/gr" || exit 1
  git -C "$n" show-ref >"$out/nr" || exit 1
  git -C "$g" rev-parse HEAD >"$out/gh" || exit 1
  git -C "$n" rev-parse HEAD >"$out/nh" || exit 1
  git -C "$g" symbolic-ref -q HEAD >"$out/gsh"; gshr=$?
  git -C "$n" symbolic-ref -q HEAD >"$out/nsh"; nshr=$?
  git -C "$g" ls-files --stage >"$out/gi" || exit 1
  git -C "$n" ls-files --stage >"$out/ni" || exit 1
  git --git-dir="$g/.git/peer" show-ref >"$out/gpr"; gprc=$?
  git --git-dir="$n/.git/peer" show-ref >"$out/npr"; nprc=$?
  wt_match=1
  if [ -d "$g/temp-wt" ] && [ -d "$n/temp-wt" ]; then
    git -C "$g/temp-wt" rev-parse HEAD >"$out/gwh" || exit 1
    git -C "$n/temp-wt" rev-parse HEAD >"$out/nwh" || exit 1
    git -C "$g/temp-wt" symbolic-ref -q HEAD >"$out/gws"; gwsc=$?
    git -C "$n/temp-wt" symbolic-ref -q HEAD >"$out/nws"; nwsc=$?
    git -C "$g/temp-wt" status --porcelain=v1 -uall >"$out/gwt" || exit 1
    git -C "$n/temp-wt" status --porcelain=v1 -uall >"$out/nwt" || exit 1
    if [ "$gwsc" = "$nwsc" ] && cmp -s "$out/gwh" "$out/nwh" &&
       cmp -s "$out/gws" "$out/nws" && cmp -s "$out/gwt" "$out/nwt"; then
      wt_match=1
    else
      wt_match=0
    fi
  elif [ -d "$g/temp-wt" ] || [ -d "$n/temp-wt" ]; then
    wt_match=0
  fi
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne" &&
     cmp -s "$out/gs" "$out/ns" && cmp -s "$out/gr" "$out/nr" && cmp -s "$out/gh" "$out/nh" &&
     [ "$gshr" = "$nshr" ] && cmp -s "$out/gsh" "$out/nsh" &&
     cmp -s "$out/gi" "$out/ni" &&
     [ "$gprc" = "$nprc" ] && cmp -s "$out/gpr" "$out/npr" &&
     [ "$wt_match" = 1 ] &&
     diff -qr --exclude=.git "$g" "$n" >/dev/null; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
    diff "$out/gs" "$out/ns" | head -6
  fi
  rm -rf "$g" "$n"
}
check_pair() { label=$1; shift; check_pair_in "$out/base" "$label" "$@"; }
check_worktree_remove() {
  label=$1; shift
  g="$out/$pass-git" n="$out/$pass-ngit"
  cp -a "$out/base" "$g" && cp -a "$out/base" "$n" || exit 1
  git -C "$g" worktree add --detach "$g/temp-wt" HEAD >/dev/null 2>&1 || exit 1
  "$ngit" -C "$n" worktree add --detach "$n/temp-wt" HEAD >/dev/null 2>&1 || exit 1
  git -C "$g" "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" -C "$n" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  git -C "$g" status --porcelain=v1 -uall >"$out/gs" || exit 1
  git -C "$n" status --porcelain=v1 -uall >"$out/ns" || exit 1
  git -C "$g" show-ref >"$out/gr" || exit 1
  git -C "$n" show-ref >"$out/nr" || exit 1
  git -C "$g" symbolic-ref -q HEAD >"$out/gsh"; gshr=$?
  git -C "$n" symbolic-ref -q HEAD >"$out/nsh"; nshr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne" &&
     cmp -s "$out/gs" "$out/ns" && cmp -s "$out/gr" "$out/nr" &&
     [ "$gshr" = "$nshr" ] && cmp -s "$out/gsh" "$out/nsh" &&
     diff -qr --exclude=.git "$g" "$n" >/dev/null; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
    diff "$out/gs" "$out/ns" | head -6
  fi
  rm -rf "$g" "$n"
}
git init -q -b main "$out/base" || exit 1
printf 'one\n' >"$out/base/file.txt"
printf 'old\n' >"$out/base/old.txt"
printf 'dash base\n' >"$out/base/-dash.txt"
printf 'space \n' >"$out/base/whitespace.txt"
printf 'binary\000base\377\n' >"$out/base/binary.dat"
printf 'ignored\n' >"$out/base/.gitignore"
printf 'ignored content\n' >"$out/base/ignored.txt"
printf '[probe]\n\tkey = value\n' >"$out/base/options.config"
printf 'after\n' >"$out/base/apply.txt"
git -C "$out/base" add -A && git -C "$out/base" commit -qm base || exit 1
git -C "$out/base" branch side || exit 1
git init --bare -q "$out/base/.git/peer" || exit 1
git -C "$out/base" remote add peer .git/peer || exit 1
printf 'two\n' >"$out/base/file.txt"
printf 'dash changed\n' >"$out/base/-dash.txt"
mv "$out/base/old.txt" "$out/base/new.txt"
printf 'space\n' >"$out/base/whitespace.txt"
printf 'binary\000changed\376\n' >"$out/base/binary.dat"
printf 'staged\n' >"$out/base/staged.txt"
git -C "$out/base" add -A && git -C "$out/base" commit -qm second || exit 1
git -C "$out/base" tag V1 && git -C "$out/base" tag v2 || exit 1
printf 'stash content\n' >>"$out/base/file.txt"
printf 'stash-only\n' >"$out/base/stash-only.txt"
git -C "$out/base" stash push -qumfixture || exit 1
printf 'working tree\n' >"$out/base/file.txt"
printf 'untracked\n' >"$out/base/untracked.txt"
printf 'needle\n' >"$out/base/match.txt"
git -C "$out/base" add match.txt || exit 1
printf 'worktree after stash\n' >"$out/base/file.txt"
printf 'unstaged addition\n' >"$out/base/untracked.txt"
printf 'base\n' >"$out/base/mf-base"
printf 'ours\n' >"$out/base/mf-ours"
printf 'theirs\n' >"$out/base/mf-theirs"
cat >"$out/base/change.patch" <<'EOF'
diff --git a/apply.txt b/apply.txt
--- a/apply.txt
+++ b/apply.txt
@@ -1 +1 @@
-before
+after
EOF
cp -a "$out/base" "$out/cleanbase" || exit 1
git -C "$out/cleanbase" reset --hard -q HEAD &&
  git -C "$out/cleanbase" clean -dfx >/dev/null || exit 1

check 'diff -zp' diff -zp
check 'diff -sp' diff -sp
check 'diff -pU1' diff -pU1
check 'diff -pU1p matches Git value parsing' diff -pU1p
check 'diff --no-index -U1p matches Git value parsing' diff --no-index -U1p "$out/base/file.txt" "$out/base/old.txt"
check 'diff --no-index -zQp matches Git unknown-option parsing' diff --no-index -zQp "$out/base/file.txt" "$out/base/old.txt"
check 'diff --no-index -pU1' diff --no-index -pU1 "$out/base/file.txt" "$out/base/old.txt"
check 'diff -U1p' diff -U1p
check_ngit_diff_reject 'diff -R follows HEAD rejection' -R diff -R
check_ngit_diff_reject 'diff -w follows HEAD rejection' -w diff -w
check_ngit_diff_reject 'diff -b follows HEAD rejection' -b diff -b
check_ngit_diff_reject 'diff -a follows HEAD rejection' -a diff -a
check_ngit_diff_reject 'diff -pR rejects first unsupported cluster letter' -R diff -pR
check_ngit_diff_reject 'diff -pb rejects first unsupported cluster letter' -b diff -pb
check_ngit_diff_reject 'diff -pa rejects first unsupported cluster letter' -a diff -pa
check_ngit_diff_reject 'diff -wb rejects first unsupported cluster letter' -w diff -wb
check_ngit_diff_reject 'diff --ignore-all-space follows HEAD rejection' --ignore-all-space diff --ignore-all-space
check_ngit_diff_reject 'diff --no-index -R follows HEAD rejection' -R diff --no-index -R "$out/base/file.txt" "$out/base/old.txt"
check_ngit_diff_reject 'diff --no-index -pR rejects first unsupported cluster letter' -R diff --no-index -pR "$out/base/file.txt" "$out/base/old.txt"
check_ngit_diff_reject 'diff --no-index -wb rejects first unsupported cluster letter' -w diff --no-index -wb "$out/base/file.txt" "$out/base/old.txt"
check_ngit_diff_reject 'diff --no-index -a follows HEAD rejection' -a diff --no-index -a "$out/base/file.txt" "$out/base/old.txt"
check_ngit_diff_reject 'diff --no-index --ignore-all-space follows HEAD rejection' --ignore-all-space diff --no-index --ignore-all-space "$out/base/file.txt" "$out/base/old.txt"
check_git_accepts_diff_option 'Git accepts --color-moved' --color-moved -- file.txt
check_ngit_diff_reject 'diff --color-moved remains unsupported in ngit' --color-moved diff --color-moved
check_git_accepts_diff_option 'Git accepts --cc' --cc
check_ngit_diff_reject 'diff --cc remains unsupported in ngit' --cc diff --cc
check 'log -sp -1' log -sp -1
check 'log -ps -1' log -ps -1
check 'log -pU1 -1' log -pU1 -1
"$ngit" -C "$out/base" log -pz -1 >"$out/no" 2>"$out/ne"; nr=$?
printf 'fatal: unrecognized argument: -pz\n' >"$out/expected"
if [ "$nr" -eq 128 ] && [ ! -s "$out/no" ] && cmp -s "$out/expected" "$out/ne"; then
  pass=$((pass + 1))
else
  fail=$((fail + 1)); echo "FAIL log -pz -1 follows HEAD rejection (rc $nr)"
  diff "$out/expected" "$out/ne" | head -6
fi
check 'log -1p' log -1p
check 'log -n1p' log -n1p
check 'log -p1' log -p1
check 'log -pn1' log -pn1
check 'status -suno' status -suno
check 'grep -nie c' grep -nie c
check 'grep -ni' grep -ni needle
check 'grep explicit pattern before another cluster' grep -e needle -nie c
check 'branch -av' branch -av
check 'ls-files -sc' ls-files -sc
check 'ls-tree -rt HEAD' ls-tree -rt HEAD
check 'cat-file -tt HEAD' cat-file -tt HEAD
check 'cat-file -sp HEAD' cat-file -sp HEAD
check 'show -sq' show -sq
check 'show -qs' show -qs
check 'show -qp' show -qp HEAD
check 'show -pq matches Git option ordering error' show -pq HEAD
check 'shortlog -sn HEAD' shortlog -sn HEAD
check 'tag -ln' tag -ln
check 'tag -il V*' tag -il 'V*'
check_pair 'commit -qam x' commit -qam x
check_pair 'add -nA' add -nA
check_pair 'checkout -qb zz' checkout -qb zz
check_pair 'rm -nrf tracked.txt' rm -nrf file.txt
check_pair 'mv -nv tracked.txt other.txt' mv -nv file.txt other.txt
check_pair 'clean -ndeignored.txt' clean -ndeignored.txt
check_pair 'restore -qWsHEAD' restore -qWsHEAD -- file.txt
check_pair 'restore -SW' restore -SW -- file.txt
check_pair 'restore -WS' restore -WS -- file.txt
check_pair 'reset -qq paths' reset -qq -- file.txt
check_pair 'stash push -qumnote' stash push -qumnote
check_pair 'stash default push -qumnote' stash -qumnote
check 'stash show -pu' stash show -pu
check 'stash show -up' stash show -up
check_pair 'merge -qnmnote side' merge -qnmnote side
check_pair_in "$out/cleanbase" 'cherry-pick -nx HEAD' cherry-pick -nx HEAD
check 'blame -swL1,1' blame -swL1,1 HEAD -- file.txt
check 'blame -sL with separate line-range operand' blame -sL 1,1 HEAD -- file.txt
check 'blame -sL missing line-range operand' blame -sL
check_pair 'worktree add -dd temp-wt HEAD' worktree add -dd temp-wt HEAD
check_worktree_remove 'worktree remove -ff' worktree remove -ff temp-wt
check 'worktree remove -fff nonexistent' worktree remove -fff nonexistent
check_pair 'merge-file -pq' merge-file -pq mf-ours mf-base mf-theirs
check 'config -lf options.config' config -lf options.config
check 'prune -nv' prune -nv
check 'ls-remote -qt .' ls-remote -qt .
check_pair 'switch -qc newbranch' switch -qc newbranch
check_pair 'init -qb initbranch nested-init' init -qb initbranch nested-init
check_pair 'repack -adq' repack -adq
check_pair 'clone -qnbside . clone' clone -qnbside . clone
check_pair 'fetch -qt .' fetch -qt .
check_pair 'push -uq peer HEAD:topic' push -uq peer HEAD:topic
check_pair 'pull -qr . main' pull -qr . main
check 'apply -Rp1 --check change.patch' apply -Rp1 --check change.patch
check_pair_in "$out/cleanbase" 'revert -nn' revert -nn HEAD
check_pair 'rm -nr' rm -nr new.txt
check_pair 'clean -nd' clean -nd
check_pair 'clean -ndx' clean -ndx
check 'cluster with unknown letter' diff -zQp
check 'add cluster with unknown letter' add -nZ
check 'commit missing operand at cluster end' commit -qam
check 'diff literal dash path' diff -p -- -dash.txt
check_pair 'format-patch -Noout HEAD^' format-patch -Noout HEAD^

# cmd_config_actions stops option parsing at the first operand, so a
# value that starts with a dash is stored, not parsed as a switch cluster.
check_config() {
  label=$1; shift
  g="$out/cfg-git" n="$out/cfg-ngit"
  rm -rf "$g" "$n"
  git init -q "$g" && git init -q "$n" || exit 1
  git -C "$g" config "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" -C "$n" config "$@" >"$out/no" 2>"$out/ne"; nr=$?
  git -C "$g" config --local --list >"$out/gl" 2>&1
  git -C "$n" config --local --list >"$out/nl" 2>&1
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne" &&
     cmp -s "$out/gl" "$out/nl"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: config $* (rc $gr/$nr)"
    diff "$out/ge" "$out/ne" | head -4
    diff "$out/gl" "$out/nl" | head -4
  fi
}
check_config 'config value looking like a cluster' user.name -abc
check_config 'config numeric negative value' a.b -12
check_config 'config value looking like -l' a.b -l
check_config 'config --add negative value' --add a.c -12
check_config 'config -l cluster still an option' -l

printf 'short-options: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
