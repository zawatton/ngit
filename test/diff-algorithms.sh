#!/bin/sh
# Compare complete ngit diff output and status with Git for xdiff algorithms.

set -eu
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/.." && pwd)
cd "$root"
sh "$root/tools/build-elc.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM

GIT_CONFIG_NOSYSTEM=1
GIT_CONFIG_GLOBAL=/dev/null
export GIT_CONFIG_NOSYSTEM GIT_CONFIG_GLOBAL

awk 'BEGIN { for (i = 1; i <= 400; i++) print i }' > "$tmp/min-old"
awk 'BEGIN { for (i = 1; i <= 400; i++) print ((i * 137) % 400) + 1 }' > "$tmp/min-new"
passed=0
failed=0
checks=0

compare() {
    label=$1
    shift
    set +e
    git diff --no-index "$@" > "$tmp/git.out" 2> "$tmp/git.err"
    git_rc=$?
    bin/ngit diff --no-index "$@" > "$tmp/ngit.out" 2> "$tmp/ngit.err"
    ngit_rc=$?
    set -e
    checks=$((checks + 1))
    if [ "$git_rc" -eq "$ngit_rc" ] && cmp -s "$tmp/git.out" "$tmp/ngit.out" && cmp -s "$tmp/git.err" "$tmp/ngit.err"; then
        passed=$((passed + 1))
    else
        failed=$((failed + 1))
        echo "FAIL $label (git=$git_rc ngit=$ngit_rc)"
        diff -u "$tmp/git.out" "$tmp/ngit.out" | head -n 12 || true
        diff -u "$tmp/git.err" "$tmp/ngit.err" | head -n 8 || true
    fi
}

for algorithm in myers minimal patience histogram; do
    for indent in yes no; do
        for pair in discovery-3 discovery-6 discovery-49; do
            old="test/xdiff-algorithm-fixtures/$pair-old"
            new="test/xdiff-algorithm-fixtures/$pair-new"
            for ctx in 0 1 2 3 5; do
                if [ "$indent" = yes ]; then
                    compare "$algorithm/$indent/$pair/U$ctx" -U"$ctx" \
                        --diff-algorithm="$algorithm" "$old" "$new"
                else
                    compare "$algorithm/$indent/$pair/U$ctx" -U"$ctx" \
                        --no-indent-heuristic --diff-algorithm="$algorithm" "$old" "$new"
                fi
            done
        done
    done
done

# This shuffled sequence distinguishes Myers from minimal while keeping the
# expensive 400-line case to two end-to-end comparisons.
compare minimal/400-line -U3 --diff-algorithm=minimal "$tmp/min-old" "$tmp/min-new"
compare myers/400-line -U3 --diff-algorithm=myers "$tmp/min-old" "$tmp/min-new"

# Exercise algorithm flag aliases and anchored dispatch through the CLI.
compare alias/minimal -U3 --minimal test/xdiff-algorithm-fixtures/discovery-49-old test/xdiff-algorithm-fixtures/discovery-49-new
compare alias/patience -U3 --patience test/xdiff-algorithm-fixtures/discovery-49-old test/xdiff-algorithm-fixtures/discovery-49-new
compare alias/histogram -U3 --histogram test/xdiff-algorithm-fixtures/discovery-49-old test/xdiff-algorithm-fixtures/discovery-49-new
compare anchored/a -U3 --anchored=a test/xdiff-algorithm-fixtures/discovery-3-old test/xdiff-algorithm-fixtures/discovery-3-new
compare anchored/multiple -U3 --anchored=anchor-alpha --anchored=anchor-beta \
    test/xdiff-algorithm-fixtures/anchors-old test/xdiff-algorithm-fixtures/anchors-new
compare invalid-algorithm -U3 --diff-algorithm=not-an-algorithm test/xdiff-algorithm-fixtures/discovery-3-old test/xdiff-algorithm-fixtures/discovery-3-new


# Repository commands: word diff, -I, moved-line colouring, config, and the
# shared log/show/format-patch paths (diff.c diff_opt_* callbacks).
repo_compare() {
    label=$1
    shift
    set +e
    (cd "$tmp/repo" && git "$@") > "$tmp/git.out" 2> "$tmp/git.err"
    git_rc=$?
    (cd "$tmp/repo" && "$root/bin/ngit" "$@") > "$tmp/ngit.out" 2> "$tmp/ngit.err"
    ngit_rc=$?
    set -e
    checks=$((checks + 1))
    if [ "$git_rc" -eq "$ngit_rc" ] && cmp -s "$tmp/git.out" "$tmp/ngit.out" && cmp -s "$tmp/git.err" "$tmp/ngit.err"; then
        passed=$((passed + 1))
    else
        failed=$((failed + 1))
        echo "FAIL $label (git=$git_rc ngit=$ngit_rc)"
        diff -u "$tmp/git.out" "$tmp/ngit.out" | head -n 12 || true
        diff -u "$tmp/git.err" "$tmp/ngit.err" | head -n 8 || true
    fi
}

mkdir "$tmp/repo"
(
    cd "$tmp/repo"
    git init -q
    git config user.name T
    git config user.email t@example.com
    printf 'alpha beta gamma\nfoo(bar, baz);\nx = 1 + 2;\nkeep line\n# comment one\nlast words here\n' > a.txt
    awk 'BEGIN { for (i = 1; i <= 12; i++) print "moved block line " i }' > m.txt
    printf 'head\nmiddle\ntail\n' > n.txt
    git add . && GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000' git commit -q -m one
    printf 'alpha BETA gamma delta\nfoo(qux, baz);\nx = 10 + 2;\nkeep line\n# comment two\nwords here last\n' > a.txt
    { printf 'head\n'; awk 'BEGIN { for (i = 1; i <= 12; i++) print "moved block line " i }'; printf 'middle\ntail\n'; } > n.txt
    printf 'replacement\n' > m.txt
    git add . && GIT_AUTHOR_DATE='1700000100 +0000' GIT_COMMITTER_DATE='1700000100 +0000' git commit -q -m two
    printf 'alpha beta  gamma\nfoo(bar,baz);\n' > a.txt
) > /dev/null

for cmd in "diff HEAD~1 HEAD" "log -p -1" "show HEAD" "format-patch -1 --stdout"; do
    for opt in --word-diff --word-diff=plain --word-diff=porcelain --word-diff=color \
               --word-diff=none --color-words "--color-words=[a-z]+" \
               "--word-diff-regex=[^[:space:]]" "--word-diff-regex=[a-z]+|[0-9]+" \
               -I'^#' "--ignore-matching-lines=moved" -I'^#' \
               --color-moved=plain "--color-moved=plain --color-moved-ws=ignore-all-space" \
               "--color-moved=no" --no-color-moved --histogram --patience; do
        # shellcheck disable=SC2086
        repo_compare "$cmd/$opt" $cmd $opt
    done
done
repo_compare worktree/word-diff diff --word-diff
repo_compare worktree/color-words diff --color-words
repo_compare worktree/porcelain diff --word-diff=porcelain
repo_compare worktree/ws-regex diff "--word-diff-regex=[^ ]+"
repo_compare config/wordRegex -c "diff.wordRegex=[a-z]+" diff --word-diff HEAD~1 HEAD
repo_compare config/algorithm -c diff.algorithm=histogram diff HEAD~1 HEAD
repo_compare config/algorithm-bad -c diff.algorithm=bogus diff HEAD~1 HEAD
repo_compare config/indent -c diff.indentHeuristic=false diff HEAD~1 HEAD
repo_compare color-moved-always diff --color=always --color-moved=plain HEAD~1 HEAD
repo_compare color-moved-config -c diff.colorMoved=plain diff --color=always HEAD~1 HEAD
repo_compare stat-word diff --stat --word-diff HEAD~1 HEAD
repo_compare I-exit diff -I'.*' --exit-code HEAD~1 HEAD
repo_compare I-quiet diff -I'^#' --quiet HEAD~1 HEAD
repo_compare word-diff-bad diff --word-diff=bogus HEAD~1 HEAD

echo "$passed passed, $failed failed ($checks complete-output comparisons)"
[ "$failed" -eq 0 ]
