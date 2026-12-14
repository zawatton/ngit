#!/bin/sh
# apply --whitespace=fix against Git under configured whitespace rules,
# and the guards that keep unsupported rendering modes loud:
# --submodule=log|diff, --no-index word diff, and history --line-prefix
# with -z; --color-moved-ws diagnostics follow diff.c.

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

# diff.c:parse_color_moved_ws diagnostics, for the option and the config.
for v in "bogus,no" "ignore-all-space," "no,allow-indentation-change" \
         " ignore-space-change , allow-indentation-change" \
         "allow-indentation-change,no,ignore-all-space" IGNORE-ALL-SPACE \
         "allow-indentation-change,ignore-space-change" bogus; do
    for cmd in "diff HEAD~1 HEAD" "log -1 -p" "show" "format-patch --stdout -1"; do
        # shellcheck disable=SC2086
        same "color-moved-ws=$v $cmd" $cmd --color=always --color-moved "--color-moved-ws=$v"
    done
done
for v in bogus "bogus,no" "allow-indentation-change,ignore-all-space" " ignore-space-change"; do
    for cmd in "diff HEAD~1 HEAD" "log -1 -p" "show" "format-patch --stdout -1"; do
        # shellcheck disable=SC2086
        same "diff.colorMovedWS=$v $cmd" -c "diff.colorMovedWS=$v" $cmd
    done
done
git config diff.colorMovedWS bogus
same "diff.colorMovedWS in file" diff HEAD~1 HEAD
same "diff.colorMovedWS in file, log" log -1 -p
git config --unset diff.colorMovedWS

# diff.c:parse_color_moved and git_diff_ui_config errors for bad values.
for cmd in "diff HEAD~1 HEAD" "log -1 -p" "show" "format-patch --stdout -1" "log -1"; do
    # shellcheck disable=SC2086
    same "color-moved=Bogus $cmd" $cmd --color=always --color-moved=Bogus
    # shellcheck disable=SC2086
    same "diff.colorMoved=bogus $cmd" -c diff.colorMoved=bogus $cmd
done
git config diff.colorMoved bogus
same "diff.colorMoved in file" diff HEAD~1 HEAD
same "diff.colorMoved in file, log" log -1 -p
git config --unset diff.colorMoved

# diff/log put --line-prefix around -z records' NULs; ngit refuses.
for opts in "--raw" "--name-only" "--name-status" "--numstat" "--raw -p"; do
    # shellcheck disable=SC2086
    reject "diff $opts -z --line-prefix" "unsupported argument --line-prefix with -z" diff HEAD~1 HEAD $opts -z --line-prefix=XX
done
for opts in "-p" "--stat" "--summary"; do
    # shellcheck disable=SC2086
    same "diff $opts -z --line-prefix" diff HEAD~1 HEAD $opts -z --line-prefix=XX
done
for cmd in "log -1 --raw -pz" "log -1 --raw -zp" "show --raw -pz"; do
    # shellcheck disable=SC2086
    reject "$cmd --line-prefix" "unsupported argument --line-prefix with -z" $cmd --line-prefix=XX
done
for cmd in "log -1 --raw" "log -1 --name-only" "log -2 -p" "show --raw"; do
    # shellcheck disable=SC2086
    reject "$cmd -z --line-prefix" "unsupported argument --line-prefix with -z" $cmd -z --line-prefix=XX
    # shellcheck disable=SC2086
    same "$cmd --line-prefix" $cmd --line-prefix=XX
done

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

# Moved-indent matching with a per-file whitespace tab width
# (diff.c:fill_es_indent_data via ws.c:whitespace_rule): ngit refuses it.
tw="$tmp/tw"
git init -q "$tw"
cd "$tw"
git config user.name T
git config user.email t@example.com
printf 'head\n\tfirst moved line here\n\t\tsecond moved line here\n\tthird moved line here\n\t\tfourth moved line here\ntail\n' > a.c
printf 'other\n' > b.c
printf 'a.c whitespace=tabwidth=4\n' > .gitattributes
git add . && git commit -q -m one
printf 'head\ntail\n' > a.c
printf 'other\n    first moved line here\n        second moved line here\n    third moved line here\n        fourth moved line here\n' > b.c
git commit -q -a -m two
aic="--color=always --color-moved=zebra --color-moved-ws=allow-indentation-change"
for cmd in "diff HEAD~1 HEAD" "log -1 -p" "show" "format-patch --stdout -1"; do
    # shellcheck disable=SC2086
    reject "$cmd per-file tabwidth" "with a whitespace attribute tab width" $cmd $aic
done
for extra in "--no-prefix" "--src-prefix=p/q/ --dst-prefix=x/y/" "--color-moved=plain" "--color-moved=blocks" "--color-moved=dimmed-zebra"; do
    # shellcheck disable=SC2086
    reject "per-file tabwidth $extra" "with a whitespace attribute tab width" diff HEAD~1 HEAD $aic $extra
done
# shellcheck disable=SC2086
same "core.whitespace tabwidth matches" -c core.whitespace=tabwidth=4 diff HEAD~1 HEAD $aic
# shellcheck disable=SC2086
same "unaffected path" diff HEAD~1 HEAD $aic -- b.c
git config core.whitespace tabwidth=4
# shellcheck disable=SC2086
same "repository tabwidth matches" log -1 -p $aic

echo "diff-apply-guards: $passed passed, $failed failed"
[ "$failed" -eq 0 ]
