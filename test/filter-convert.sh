#!/bin/sh
# Run the same commands on files with filter, ident and working-tree-encoding
# attributes with Git and ngit from the same path, and compare output, exit
# status, index and every file.  Usage: filter-convert.sh [PATTERN]
# FILTER_JOBS sets the number of cases run at a time (default 4).
set -u
ulimit -v 8388608
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(dirname -- "$here")
export GIT_CONFIG_NOSYSTEM=1 GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.org \
    GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org \
    GIT_AUTHOR_DATE='1700000000 +0900' GIT_COMMITTER_DATE='1700000000 +0900' LC_ALL=C.UTF-8
umask 022

if [ "${1-}" = --case ]; then
    work=${2:?} number=${3:?}
    line=$(sed -n "${number}p" "$work/cases")
    base=$work/$number
    for side in git ngit; do
        mkdir -p "$base/run"
        cp -a "$work/fixture/." "$base/run/"
        if [ "$side" = git ]; then tool=git; else tool=$root/bin/ngit; fi
        (
            cd "$base/run/repo" || exit 99
            HOME=$base/run/home F=$base/run/bin
            export HOME F tool
            G() { "$tool" "$@"; }
            # Copied files have new times; both sides start with a fresh index.
            find . -name .git -prune -o -type f -exec touch -d 2020-01-01 {} +
            git update-index -q --refresh
            : >"$base/run/log"
            eval "$line"
            echo "status $?"
        ) >"$base/$side.out" 2>"$base/$side.err" </dev/null
        (
            cd "$base/run" || exit 99
            # How often a filter runs depends on file times (racily clean
            # index entries), so each distinct request counts once.
            LC_ALL=C sort -u log
            # Filters are off here, so only the stored state is shown.
            git -C repo ls-files -s
            git -C repo for-each-ref
            find . -type f ! -path '*/.git/*' ! -path './bin/*' ! -path ./log | LC_ALL=C sort |
                while IFS= read -r file; do printf '== %s\n' "$file"; od -An -c "$file"; done
        ) >"$base/$side.tree" 2>&1
        mv "$base/run" "$base/$side.run"
    done
    for kind in out err tree; do
        if ! cmp -s "$base/git.$kind" "$base/ngit.$kind"; then
            { printf 'FAIL %s: %s\n' "$kind" "$line"
              diff -a "$base/git.$kind" "$base/ngit.$kind" | head -n "${FILTER_LINES:-12}"
            } >>"$base/failed"
        fi
    done
    exit 0
fi

sh "$root/tools/build-elc.sh" || exit 1
work=$(mktemp -d) || exit 1
trap 'rm -rf "${work:?}"' EXIT
fixture=$work/fixture
mkdir -p "$fixture/home" "$fixture/bin"
export HOME="$fixture/home" F="$fixture/bin"
cp "$here/filter-process.py" "$fixture/bin/process.py"
# A one-shot filter that records its call and its argument.
cat >"$fixture/bin/up" <<'SH'
#!/bin/sh
echo "$@" >>"$F/../log"
case $1 in clean) tr a-z A-Z ;; smudge) tr A-Z a-z ;; esac
SH
# A pointer filter like Git LFS: the content goes to a store.
cat >"$fixture/bin/pointer" <<'SH'
#!/bin/sh
store=$F/../store; mkdir -p "$store"
case $1 in
    clean) cat >"$store/new"; id=$(sha256sum <"$store/new" | cut -d' ' -f1)
        mv "$store/new" "$store/$id"; printf 'pointer %s\n' "$id" ;;
    smudge) read -r _ id; cat "$store/$id" ;;
esac
SH
chmod 755 "$fixture/bin/up" "$fixture/bin/pointer"
(
    set -e
    cd "$fixture"
    git init -q -b main repo
    cd repo
    # Filters are named in the repository; the cases choose the attributes.
    git config filter.up.clean '"$F/up" clean %f'
    git config filter.up.smudge '"$F/up" smudge %f'
    git config filter.ptr.clean '"$F/pointer" clean'
    git config filter.ptr.smudge '"$F/pointer" smudge'
    git config filter.ptr.required true
    git config filter.bad.clean false
    git config filter.bad.smudge false
    git config filter.req.clean false
    git config filter.req.smudge false
    git config filter.req.required true
    git config filter.gone.clean /no/such/program
    git config filter.gone.smudge /no/such/program
    git config filter.half.smudge 'tr A-Z a-z'
    git config filter.halfreq.smudge cat
    git config filter.halfreq.required true
    git config filter.part.clean 'head -c 3'
    git config filter.proc.process 'python3 "$F/process.py"'
    git config filter.procreq.process 'python3 "$F/process.py"'
    git config filter.procreq.required true
    git config filter.nostart.process 'head -c 40 >/dev/null; exit 3'
    git config filter.nostartreq.process 'head -c 40 >/dev/null; exit 3'
    git config filter.nostartreq.required true
    printf '%s\n' '*.up filter=up' '*.ptr filter=ptr' '*.proc filter=proc' '*.id ident' \
        '*.sj working-tree-encoding=SHIFT_JIS' '*.u16 working-tree-encoding=UTF-16' >.gitattributes
    printf 'HELLO UP\n' >a.up
    printf 'x $Id$ y\n$Id$ $Id$\nno $Id\n' >a.id
    printf 'plain\n' >plain
    mkdir d; printf 'DEEP\n' >d/b.up
    git add .gitattributes plain a.id
    # Store the canonical forms without running a filter.
    for f in a.up d/b.up; do
        git update-index --add --cacheinfo "100644,$(git hash-object -w --no-filters "$f"),$f"
    done
    git commit -qm one
    rm a.up a.id d/b.up; git checkout -q -- .
    git branch side
    git tag v1
) || exit 1
rm -f "$fixture/log"

grep -v '^#' "$here/filter-convert.cases" | grep -e "${1-.}" >"$work/cases"
total=$(wc -l <"$work/cases")
seq "$total" | xargs -P "${FILTER_JOBS:-4}" -n 1 sh "$0" --case "$work"
failed=0
for number in $(seq "$total"); do
    if [ ! -f "$work/$number/ngit.tree" ]; then
        echo "FAIL not run: $number"
        failed=$((failed + 1))
    elif [ -f "$work/$number/failed" ]; then
        failed=$((failed + 1))
        cat "$work/$number/failed"
    fi
done
echo "filter-convert: $((total - failed)) passed, $failed failed"
[ "$total" -gt 0 ] && [ "$failed" -eq 0 ]
