#!/bin/sh
# Run the same init and clone commands with Git and ngit from the same path and
# compare output, exit status and every created file.  Usage:
#   init-clone.sh [PATTERN]     run the cases whose text matches PATTERN
# INIT_CLONE_JOBS sets the number of cases run at a time (default 4).
set -u
ulimit -v 8388608
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(dirname -- "$here")

export GIT_CONFIG_NOSYSTEM=1 GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.org \
    GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org \
    GIT_AUTHOR_DATE='1700000000 +0900' GIT_COMMITTER_DATE='1700000000 +0900' LC_ALL=C.UTF-8
umask 022

# List everything a command left behind.  Pack and index bytes may differ
# between correct implementations, so only their presence counts.
snapshot() {
    find . -mindepth 1 ! -path './src/*' ! -path './.home/*' -printf '%y %m %p %l\n' |
        sed 's/pack-[0-9a-f]*\./pack-X./' | LC_ALL=C sort
    find . -type f ! -path './src/*' ! -path '*/objects/??/*' ! -path '*/pack/*' \
        ! -name index | LC_ALL=C sort | while IFS= read -r file; do
        printf '== %s\n' "$file"
        case $file in
            */objects/info/packs) sed 's/pack-[0-9a-f]*/pack-X/' "$file" ;;
            *) cat "$file" ;;
        esac
    done
}

if [ "${1-}" = --case ]; then
    work=${2:?} number=${3:?}
    line=$(sed -n "${number}p" "$work/cases")
    base=$work/$number
    for side in git ngit; do
        # Both sides run at the same path, then the result is moved away.
        mkdir -p "$base/run"
        cp -a "$work/fixture/." "$base/run/"
        if [ "$side" = git ]; then tool=git; else tool=$root/bin/ngit; fi
        (
            cd "$base/run" || exit 99
            HOME=$base/run/.home
            export HOME tool
            G() { "$tool" "$@"; }
            shared_init_workflow() {
                umask "$2"
                G init -q -b main --shared="$1" new &&
                cd new &&
                echo first >f &&
                G add f &&
                G commit -qm first &&
                G branch topic/nested &&
                G tag -a -m tag tags/nested &&
                echo second >>f &&
                G stash push -q &&
                find .git -printf '%y %m %p %l\n' | LC_ALL=C sort &&
                G pack-refs --all &&
                G -c pack.writeReverseIndex=false -c repack.updateServerInfo=false repack -adq &&
                G -c pack.writeReverseIndex=false -c fetch.unpackLimit=1 \
                    fetch -q ../src/repo main:refs/heads/fetched
            }
            eval "$line"
            echo "status $?"
        ) >"$base/$side.out" 2>"$base/$side.err" </dev/null
        (cd "$base/run" && snapshot) >"$base/$side.tree" 2>&1
        chmod -R u+rwx "$base/run"
        mv "$base/run" "$base/$side.run"
    done
    for kind in out err tree; do
        if ! cmp -s "$base/git.$kind" "$base/ngit.$kind"; then
            { printf 'FAIL %s: %s\n' "$kind" "$line"
              diff "$base/git.$kind" "$base/ngit.$kind" | head -n "${INIT_CLONE_LINES:-12}"
            } >>"$base/failed"
        fi
    done
    exit 0
fi

sh "$root/tools/build-elc.sh" || exit 1
work=$(mktemp -d) || exit 1
trap 'rm -rf "${work:?}"' EXIT
fixture=$work/fixture
mkdir -p "$fixture/.home" "$fixture/tpl/hooks" "$fixture/tpl/sub" "$fixture/full"
export HOME="$fixture/.home"
(
    set -e
    cd "$fixture"
    git init -q -b main src/repo
    cd src/repo
    echo one >a; mkdir d; echo two >d/b
    git add .; git commit -qm one
    git tag -a -m tag v1
    git branch topic
    echo three >>a; git commit -qam two
    git tag light
    cd ../..
    git -C src/repo bundle create ../source.bundle --all
    git clone -q --bare src/repo src/bare.git
    git init -q -b trunk src/empty
    git clone -q src/repo src/detached; git -C src/detached checkout -q --detach HEAD~1
    git clone -q --depth 1 "file://$PWD/src/repo" src/shallow
    git clone -qs src/repo src/alternate
    git clone -qs src/repo src/relative-alternate
    printf '%s\n' '../../../repo/.git/objects' >src/relative-alternate/.git/objects/info/alternates
    git -C src/repo worktree add -q --detach ../linked topic
    # The cases copy this tree and chmod the results before cleanup.
    # Keep the worktree's objects inside each copy.
    printf 'gitdir: ../repo/.git/worktrees/linked\n' >src/linked/.git
    printf '../../../../linked/.git\n' >src/repo/.git/worktrees/linked/gitdir
    printf 'gitdir: repo/.git\n' >src/gitfile
    for copy in bare.git detached shallow; do
        git -C "src/$copy" config remote.origin.url /nowhere
    done
    printf '#!/bin/sh\nexit 0\n' >tpl/hooks/pre-commit; chmod 755 tpl/hooks/pre-commit
    echo mine >tpl/description; echo dot >tpl/.hidden; echo x >tpl/sub/file
    ln -s sub/file tpl/link
    printf '[core]\n\tcommentChar = %%\n[user]\n\tname = Template\n' >tpl/config
    echo x >full/x; echo x >file
) || exit 1

grep -v '^#' "$here/init-clone.cases" | grep -e "${1-.}" >"$work/cases"
total=$(wc -l <"$work/cases")
seq "$total" | xargs -P "${INIT_CLONE_JOBS:-4}" -n 1 sh "$0" --case "$work"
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
echo "init-clone: $((total - failed)) passed, $failed failed"
[ "$total" -gt 0 ] && [ "$failed" -eq 0 ]
