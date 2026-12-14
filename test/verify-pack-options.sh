#!/bin/sh
# Compare verify-pack option output and diagnostics with Git 2.47.3.
# Usage: TMPDIR=/outside/repository taskset -c 20 sh test/verify-pack-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside this repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the NeLisp executable}"
: "${NGIT_NELISP_ROOT:?set NGIT_NELISP_ROOT to the NeLisp source tree}"
ulimit -v 8388608 || exit 1
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/ngit-verify-pack.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null HOME="$out"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
git init -q -b main "$out/repo" || exit 1
cd "$out/repo" || exit 1
awk 'BEGIN { for (i=0; i<3000; i++) printf "stable line %04d with enough bytes to delta\n", i }' >file || exit 1
git add file && git commit -qm one || exit 1
sed '1500s/stable/changed/' file >"$out/changed" && mv "$out/changed" file || exit 1
git add file && git commit -qm two || exit 1
git gc -q || exit 1
idx=$(printf '%s\n' "$out"/repo/.git/objects/pack/*.idx)
[ -f "$idx" ] || { echo 'verify-pack-options: missing index' >&2; exit 1; }

pass=0 fail=0
check() {
  label=$1; shift
  git verify-pack "$@" "$idx" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" verify-pack "$@" "$idx" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    cmp "$out/go" "$out/no" || :
    cmp "$out/ge" "$out/ne" || :
  fi
}

check_target() {
  label=$1; target=$2; shift 2
  git verify-pack "$@" "$target" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" verify-pack "$@" "$target" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    cmp "$out/go" "$out/no" || :
    cmp "$out/ge" "$out/ne" || :
  fi
}

check_sha256() {
  label=$1; shift
  git -C "$out/sha256" verify-pack "$@" "$shaidx" >"$out/go" 2>"$out/ge"; gr=$?
  (cd "$out/sha256" && "$ngit" verify-pack "$@" "$shaidx") >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    cmp "$out/go" "$out/no" || :
    cmp "$out/ge" "$out/ne" || :
  fi
}

check default
check verbose -v
check verbose-long --verbose
check no-verbose --no-verbose
check stat-short -s
check stat-long --stat-only
check stat-verbose -sv
check option-terminator --
check_target pack-path "${idx%.idx}.pack" --
cp "$idx" "$out/repo/-verify-pack.idx" || exit 1
cp "${idx%.idx}.pack" "$out/repo/-verify-pack.pack" || exit 1
check_target dash-prefixed-path ./-verify-pack.idx --
check no-stat-only -s --no-stat-only
check verbose-then-no-verbose -v --no-verbose
check no-verbose-then-verbose --no-verbose --verbose
check sha1-equals --object-format=sha1
check sha1-separated --object-format sha1
check no-object-format --no-object-format
"$ngit" verify-pack --object-format=unknown "$idx" >"$out/no" 2>"$out/ne"; nr=$?
if [ "$nr" -ne 0 ] && grep -F "unknown hash algorithm 'unknown'" "$out/ne" >/dev/null; then
  pass=$((pass + 1))
else
  fail=$((fail + 1)); echo 'FAIL unknown-format: ngit did not reject an unknown hash algorithm'
fi
"$ngit" verify-pack --not-a-verify-pack-option "$idx" >"$out/no" 2>"$out/ne"; nr=$?
if [ "$nr" -ne 0 ] && grep -F 'unsupported verify-pack option --not-a-verify-pack-option' "$out/ne" >/dev/null; then
  pass=$((pass + 1))
else
  fail=$((fail + 1)); echo 'FAIL unsupported-option: ngit did not preserve the unsupported-option error'
fi

# SHA-256 mode covers explicit selection and the repository's default hash.
git init -q --object-format=sha256 -b main "$out/sha256" || exit 1
printf 'sha256 object\n' >"$out/sha256/file" || exit 1
git -C "$out/sha256" add file && git -C "$out/sha256" commit -qm sha256 || exit 1
git -C "$out/sha256" gc -q || exit 1
shaidx=$(printf '%s\n' "$out"/sha256/.git/objects/pack/*.idx)
[ -f "$shaidx" ] || { echo 'verify-pack-options: missing SHA-256 index' >&2; exit 1; }
check_sha256 sha256-default -v
check_sha256 sha256-explicit --object-format=sha256 -v

printf 'verify-pack-options: %s passed, %s failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
