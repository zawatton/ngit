#!/bin/sh
# apply --whitespace=fix against Git under configured whitespace rules,
# and the guards that keep unsupported rendering modes loud:
# --submodule=log|diff and --no-index word diff.

set -eu
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/.." && pwd)
sh "$root/tools/build-elc.sh"
ulimit -v 8388608
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
GIT_CONFIG_NOSYSTEM=1
GIT_CONFIG_GLOBAL=/dev/null
export GIT_CONFIG_NOSYSTEM GIT_CONFIG_GLOBAL
ngit="$root/bin/ngit"
passed=0
failed=0

repo="$tmp/r"
git init -q "$repo"
cd "$repo"
git config user.name T
git config user.email t@example.com
awk 'BEGIN { for (i = 1; i <= 20; i++) print "line number " i " with some text" }' > a
printf 'a\n\tb\nc\n' > w
git add . && git commit -q -m one
{ awk 'NR > 10' a; awk 'NR <= 10' a; } > a.new && mv a.new a
git commit -q -a -m moved

# ws_fix_copy and ws_check under the default rules: compare the file,
# stderr and exit status with Git for every --whitespace mode.
apply_case() {
    mode=$1
    body=$2
    printf "$body" > w
    git diff > "$tmp/p.diff"
    git checkout -q w
    set +e
    git apply --whitespace="$mode" "$tmp/p.diff" 2> "$tmp/g.err"
    echo "rc=$?" >> "$tmp/g.err"
    cp w "$tmp/g.w"
    git checkout -q w
    "$ngit" apply --whitespace="$mode" "$tmp/p.diff" 2> "$tmp/n.err"
    echo "rc=$?" >> "$tmp/n.err"
    set -e
    if cmp -s w "$tmp/g.w" && cmp -s "$tmp/g.err" "$tmp/n.err"; then
        passed=$((passed + 1))
    else
        failed=$((failed + 1))
        echo "FAIL apply --whitespace=$mode [$body]"
        diff "$tmp/g.err" "$tmp/n.err" || true
    fi
    git checkout -q w
}

for mode in fix warn error nowarn; do
    for line in ' \tc' '  \t b  ' '        \tx' '         \ty' '\t \tz\r' ' \t' \
                '  \t\t q \t ' 'x\r' '  y' '\t' 'a \t b ' 'x \r'; do
        apply_case "$mode" "a\n$line\nc\n"
    done
    apply_case "$mode" 'a\nx\r\ny\r\nc\n'
    apply_case "$mode" 'a\nx\r\ny \nc\n'
done

# ngit keeps an error where it would otherwise differ from Git.
reject() {
    label=$1
    expect=$2
    shift 2
    set +e
    "$ngit" "$@" > "$tmp/out" 2> "$tmp/err"
    rc=$?
    set -e
    if [ "$rc" -eq 128 ] && grep -qF "$expect" "$tmp/err"; then
        passed=$((passed + 1))
    else
        failed=$((failed + 1))
        echo "FAIL $label (rc $rc)"
        cat "$tmp/err"
    fi
}

same() {
    label=$1
    shift
    set +e
    git "$@" > "$tmp/g.out" 2>&1
    g=$?
    "$ngit" "$@" > "$tmp/n.out" 2>&1
    n=$?
    set -e
    if [ "$g" -eq "$n" ] && cmp -s "$tmp/g.out" "$tmp/n.out"; then
        passed=$((passed + 1))
    else
        failed=$((failed + 1))
        echo "FAIL $label (git=$g ngit=$n)"
    fi
}

same_apply() {
    label=$1
    shift
    git checkout -q w
    set +e
    git "$@" > "$tmp/g.out" 2> "$tmp/g.err"
    g=$?
    cp w "$tmp/g.w"
    git checkout -q w
    "$ngit" "$@" > "$tmp/n.out" 2> "$tmp/n.err"
    n=$?
    set -e
    if [ "$g" -eq "$n" ] && cmp -s "$tmp/g.out" "$tmp/n.out" && \
       cmp -s "$tmp/g.err" "$tmp/n.err" && cmp -s "$tmp/g.w" w; then
        passed=$((passed + 1))
    else
        failed=$((failed + 1))
        echo "FAIL $label (git=$g ngit=$n)"
        diff "$tmp/g.err" "$tmp/n.err" || true
        diff "$tmp/g.w" w || true
    fi
    git checkout -q w
}

for mode in "" =default =zebra =blocks =dimmed-zebra; do
    same "color-moved$mode with colour" diff --color=always --color-moved$mode HEAD~1 HEAD
    same "color-moved$mode without colour" diff --color-moved$mode HEAD~1 HEAD
    same "color-moved$mode reset" diff --color=always --color-moved$mode --no-color-moved HEAD~1 HEAD
done
same "color-moved=plain with colour" diff --color=always --color-moved=plain HEAD~1 HEAD
same "color-moved=zebra then plain" diff --color=always --color-moved=zebra --color-moved=plain HEAD~1 HEAD
reject "submodule=log" "unsupported diff option --submodule=log" diff --submodule=log HEAD~1 HEAD
reject "submodule=diff" "unsupported diff option --submodule=diff" diff --submodule=diff HEAD~1 HEAD
same "submodule=short" diff --submodule=short HEAD~1 HEAD
printf 'p q\n' > "$tmp/o1"
printf 'p r s\n' > "$tmp/o2"
reject "no-index word-diff" "unsupported diff option --word-diff" diff --no-index --word-diff "$tmp/o1" "$tmp/o2"
reject "no-index color-words" "unsupported diff option --color-words" diff --no-index --color-words "$tmp/o1" "$tmp/o2"
same "no-index plain" diff --no-index "$tmp/o1" "$tmp/o2"

printf 'a\n\tb  \nc\n' > w
git diff > "$tmp/p.diff"
git checkout -q w
same_apply "fix with core.whitespace" \
    -c core.whitespace=tab-in-indent apply --whitespace=fix "$tmp/p.diff"
same_apply "fix with apply.whitespace and core.whitespace" \
    -c apply.whitespace=fix -c core.whitespace=trailing-space apply "$tmp/p.diff"
git checkout -q w
printf 'a\n\tb\nc\n\n\n' > w
git diff > "$tmp/p.diff"
git checkout -q w
same_apply "fix with new blank line at EOF" apply --whitespace=fix "$tmp/p.diff"

echo "diff-apply-guards: $passed passed, $failed failed"
[ "$failed" -eq 0 ]
