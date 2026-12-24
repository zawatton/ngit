#!/bin/sh
# Run the shell lines of test/plumbing-NAME.cases with Git and ngit from the
# same path, and compare output, exit status, objects, references, index and
# files.  Usage: plumbing.sh NAME [PATTERN]; PLUMBING_JOBS cases run at a time.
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
    case "$work" in /*/ngit-plumbing.*) ;; *) exit 99 ;; esac
    case "$number" in ''|*[!0-9]*) exit 99 ;; esac
    [ -f "$work/cases" ] && [ -d "$work/fixture/repo/.git" ] || exit 99
    line=$(sed -n "${number}p" "$work/cases")
    base=$work/$number
    for side in git ngit; do
        mkdir -p "$base/run" || exit 99
        cp -a "$work/fixture/." "$base/run/" || exit 99
        if [ "$side" = git ]; then tool=git; else tool=$root/bin/ngit; fi
        (
            cd "$base/run/repo" || exit 99
            HOME=$base/run/home
            export HOME tool
            G() { "$tool" "$@"; }
            # Copied files have new times; both sides start with a fresh index.
            find . -name .git -prune -o -type f -exec touch -d 2020-01-01 {} +
            git update-index -q --refresh
            eval "$line"
            echo "status $?"
        ) >"$base/$side.out" 2>"$base/$side.err" </dev/null || exit 99
        (
            cd "$base/run" || exit 99
            for repo in repo bare.git; do
                git -C $repo ls-files -s -t 2>&1
                git -C $repo for-each-ref
                git -C $repo symbolic-ref -q HEAD
                git -C $repo cat-file --batch-all-objects --batch-check
                (cd $repo && find . -path '*logs/*' -type f | LC_ALL=C sort | xargs -r head -n 50)
            done
            find . -type f ! -path '*/.git/*' ! -path './bare.git/*' | LC_ALL=C sort |
                while IFS= read -r file; do printf '== %s\n' "$file"; od -An -c "$file"; done
        ) >"$base/$side.tree" 2>&1 || exit 99
        mv "$base/run" "$base/$side.run" || exit 99
    done
    for kind in out err tree; do
        if ! cmp -s "$base/git.$kind" "$base/ngit.$kind"; then
            { printf 'FAIL %s: %s\n' "$kind" "$line"
              diff -a "$base/git.$kind" "$base/ngit.$kind" | head -n "${PLUMBING_LINES:-12}"
            } >>"$base/failed"
        fi
    done
    exit 0
fi

name=${1:?usage: plumbing.sh NAME [PATTERN]}
sh "$root/tools/build-elc.sh" || exit 1
temp_parent=$(CDPATH= cd -- "${TMPDIR:-/tmp}" && pwd -P) || exit 1
work=$(mktemp -d "$temp_parent/ngit-plumbing.XXXXXX") || exit 1
trap 'rm -rf "${work:?}"' EXIT
fixture=$work/fixture
mkdir -p "$fixture/home" || exit 1
export HOME="$fixture/home"
(
    set -e
    cd "$fixture" || exit 1
    git init -q -b main repo
    cd repo
    at() { export GIT_AUTHOR_DATE="$1 +0900" GIT_COMMITTER_DATE="$1 +0900"; }
    seq 1 30 >file; seq 1 20 >moved; printf 'a\0b\n' >bin.dat; printf 'x\n' >"$(printf '\303\251')"
    mkdir -p dir/sub; echo one >dir/one; echo two >dir/sub/two; echo keep >dir/keep
    ln -s file link; printf '#!/bin/sh\n' >run; chmod +x run
    printf '*.o\n/build/\n!keep.o\n' >.gitignore; printf '*.log\n' >dir/.gitignore
    git add .; git commit -qm 'first commit'; git tag v1
    at 1700000100; seq 2 31 >file; git mv moved dir/renamed; echo 21 >>dir/renamed; chmod -x run
    printf 'a\0c\n' >bin.dat; git commit -qam 'second commit' -m 'Body text.
Signed-off-by: A <a@example.org>'
    git branch side; git branch clean; git branch conflict
    at 1700000200; git rm -q dir/one; echo new >dir/new; git add .; git commit -qm 'third commit'
    git tag -a -m 'tag v3' v3
    at 1700000300; git checkout -q clean; echo c >clean; git add .; git commit -qm 'clean change'
    at 1700000400; git checkout -q conflict; sed -i 1s/.*/theirs/ file; echo mod >dir/one; git commit -qam 'conflicting change'
    at 1700000500; git checkout -q main; sed -i 1s/.*/ours/ file; git commit -qam 'our change'
    at 1700000600; git checkout -q -b merged main; git merge -q -m 'merge clean' clean; git checkout -q main
    git notes add -m 'note one' v1; git notes add -m 'note two' main
    git config core.logAllRefUpdates true
    cd ..; git clone -q --bare repo bare.git
)
[ "$?" -eq 0 ] || exit 1

grep -v '^#' "$here/plumbing-$name.cases" | grep -e "${2-.}" >"$work/cases"
total=$(wc -l <"$work/cases")
[ "$total" -gt 0 ] || exit 1
seq "$total" | xargs -P "${PLUMBING_JOBS:-4}" -n 1 sh "$0" --case "$work" || exit 1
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
echo "plumbing $name: $((total - failed)) passed, $failed failed"
[ "$total" -gt 0 ] && [ "$failed" -eq 0 ]
