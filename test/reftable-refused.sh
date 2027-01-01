#!/bin/sh
# A reftable repository must be refused before anything is read or written.
# Usage: test/reftable-refused.sh NGIT
set -u
N=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
T=$(mktemp -d) || exit 1
trap 'rm -rf "$T"' EXIT
cd "$T" || exit 1
export GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@b GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@b
g=/usr/bin/git
want="fatal: ref storage format 'reftable' is not supported by ngit"
$g init -q --ref-format=reftable r && $g -C r commit -q --allow-empty -m x || exit 1
$g init -q s && $g -C s commit -q --allow-empty -m y || exit 1
sum() { (cd r && find . -type f | sort | xargs md5sum | md5sum); }
before=$(sum)
fail=0 total=0
check() { # DIR LINE-MATCH STATUS ARGS...
    dir=$1 status=$2; shift 2
    total=$((total+1))
    out=$(cd "$dir" && "$N" "$@" 2>&1); s=$?
    case $out in *"$want"*) : ;; *) s=nomessage ;; esac
    [ "$s" = "$status" ] || { echo "FAIL ($dir) $*: $s: $out"; fail=$((fail+1)); }
}
for c in status log "branch x" "rev-parse HEAD" "config user.name q" "add ." init for-each-ref \
         "symbolic-ref HEAD" "update-ref HEAD HEAD" gc "worktree list" "pack-refs --all" \
         "ls-files" "update-index --refresh" "rev-parse --git-dir"; do
    # shellcheck disable=SC2086
    check r 128 $c
done
check . 128 clone r c
check . 128 ls-remote r
check s 128 fetch ../r
check s 128 push ../r HEAD:refs/heads/z
[ "$before" = "$(sum)" ] || { echo "FAIL the repository changed"; fail=$((fail+1)); }
[ ! -e c ] || { echo "FAIL clone left a directory"; fail=$((fail+1)); }
echo "reftable-refused: $total cases, $fail failed"
[ "$fail" = 0 ]
