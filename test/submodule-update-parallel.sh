#!/bin/sh
# Run "submodule update" over many submodules with Git and ngit at the same
# path and compare output, exit status and repository state.  ngit checks
# submodules out side by side; nothing of that may show.
# Usage: submodule-update-parallel.sh [PATTERN]
set -u
ulimit -v 8388608
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(dirname -- "$here")
export GIT_CONFIG_NOSYSTEM=1 GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.org \
    GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org \
    GIT_AUTHOR_DATE='1700000000 +0900' GIT_COMMITTER_DATE='1700000000 +0900' LC_ALL=C.UTF-8
umask 022

# Print the configuration, links, references, index and files below ".".
dump() {
    find . \( -name objects -o -name hooks \) -prune -o \( -type f -o -type l \) ! -name index -print |
        LC_ALL=C sort | while IFS= read -r file; do
        printf '== %s\n' "$file"
        if [ -L "$file" ]; then readlink "$file"; else cat "$file"; fi
    done
    find . -name .git -print | LC_ALL=C sort | while IFS= read -r dot; do
        dir=${dot%/.git}
        printf '=== %s\n' "$dir"
        git -C "$dir" rev-parse HEAD 2>&1
        git -C "$dir" ls-files -s 2>&1
    done
}

work=$(mktemp -d "${TMPDIR:-/tmp}/ngit-subpar.XXXXXX") || exit 1
work=$(CDPATH= cd -- "$work" && pwd -P) || exit 1
fixture=$work/fixture
mkdir -p "$fixture" || exit 1
(
    cd "$fixture" || exit 1
    export GIT_CONFIG_GLOBAL=/dev/null
    al() { git -c protocol.file.allow=always -c init.defaultBranch=main "$@"; }
    repository() {
        al init -q "$1" && echo "$1" >"$1/f" && printf 'f filter=noisy\n' >"$1/.gitattributes" &&
            git -C "$1" add . && git -C "$1" commit -qm "$1"
    }
    repository leaf || exit 1
    repository sup || exit 1
    for n in 1 2 3 4 5 6 7 8 9 10 11 12; do
        repository lib$n || exit 1
    done
    # lib6 has a submodule; lib8 has a gitlink that no .gitmodules names.
    al -C lib6 submodule --quiet add ../leaf deep/leaf && git -C lib6 commit -qm leaf || exit 1
    git -C lib8 update-index --add --cacheinfo "160000,$(git -C leaf rev-parse HEAD),stray" &&
        git -C lib8 commit -qm stray || exit 1
    for n in 1 2 3 4 5 6 7 8 9 10 11 12; do
        al -C sup submodule --quiet add ../lib$n mods/lib$n || exit 1
    done
    al -C sup submodule --quiet add ../leaf 'sp ace/日本' && git -C sup commit -qm subs &&
        al clone -q sup work
) || exit 1
# The fixture moves with each case, so nothing in it may hold an absolute path.
find "$fixture" -name config -path '*.git*' | while IFS= read -r file; do
    sed -i "s|url = $fixture/|url = ../|" "$file"
done

# Helpers of the cases: $r is the directory of the running case.
# advance N...: add a commit to libN and record it; "fetch" makes it local.
cat >"$work/helpers" <<'EOH'
new() { for n; do echo "new $n" >"$r/lib$n/f"; git -C "$r/lib$n" commit -qam new; done; }
record() { for n; do git update-index --cacheinfo "160000,$(git -C "$r/lib$n" rev-parse HEAD),mods/lib$n"; done; }
fetch() { for n; do git -C "mods/lib$n" fetch -q; done; }
advance() { new "$@"; fetch "$@"; record "$@"; }
start() { cd work && git submodule update --init -q; }
EOH

cat >"$work/cases" <<'EOC'
cd work && G submodule update --init; G submodule update --init; G submodule update
cd work && G submodule update --init --jobs 1; G submodule update --jobs 1
cd work && G submodule update --init --jobs 8; G submodule update --jobs 8
cd work && G -c submodule.fetchJobs=1 submodule update --init
start; advance 2 3 4 7 9 11 12; G submodule update; G submodule update
start; advance 2 3 4 7 9 11 12; G submodule update --jobs 8
start; advance 2 3 4 7 9; G submodule update --jobs 1
start; advance 2 3 4; new 5; record 5; advance 7; G submodule update
start; advance 1 2 3 4 5; echo mine >mods/lib3/f; G submodule update; G submodule update --force
start; advance 1 2 3 4 5; echo mine >mods/lib11/f; echo mine >mods/lib3/f; G submodule update --jobs 8 -q
start; advance 1 2 5; git update-index --cacheinfo 160000,0123456789012345678901234567890123456789,mods/lib3; G submodule update >../o 2>../e; echo $?; cat ../o; grep 'did not contain' ../e; rm ../o ../e
start; advance 1 2 5; git update-index --cacheinfo 160000,0123456789012345678901234567890123456789,mods/lib3; G submodule update --no-fetch
start; advance 1 2 5; echo 'gitdir: nowhere' >mods/lib3/.git; G submodule update 2>../e; echo $?; rm ../e
start; advance 1 2 5; echo nothing >.git/modules/mods/lib3/HEAD; G submodule update 2>../e; echo $?; rm ../e
start; advance 1 2 5; mv .git/modules/mods/lib3 ../gone; G submodule update 2>../e; echo $?; rm ../e
start; advance 1 2 5; : >.git/modules/mods/lib3/index.lock; G submodule update >../o 2>../e; echo $?; cat ../o; tail -n 1 ../e; rm ../o ../e
start; advance 1 2 3 5; git config submodule.mods/lib2.update none; git config submodule.mods/lib3.update merge; G submodule update
start; advance 1 2 3 5; git config submodule.mods/lib2.update rebase; git config submodule.mods/lib3.update '!echo run'; G submodule update
start; advance 1 2 3 5; git config submodule.mods/lib3.update bogus; G submodule update
start; advance 1 2 3 5; git config submodule.mods/lib3.update '!exit 3 #'; G submodule update
cd work && G submodule update --init --recursive; G submodule update --recursive
cd work && G submodule update --init --recursive --jobs 8; advance 1 2 6 7; G submodule update --recursive --force
start; advance 1 2 8 9; G submodule update --init --recursive
G clone --recurse-submodules sup c1; G -C c1 submodule update
G clone -q --recurse-submodules --jobs=8 sup c2
cd work && git config --global core.hooksPath "$r/hk" && mkdir "$r/hk" && printf '#!/bin/sh\npwd >>"%s/order"\n' "$r" >"$r/hk/post-checkout" && chmod +x "$r/hk/post-checkout" && G submodule update --init; cat ../order
start; advance 1 2 3; printf '#!/bin/sh\necho hook\npwd >>"%s/order"\n' "$r" >.git/modules/mods/lib2/hooks/post-checkout; chmod +x .git/modules/mods/lib2/hooks/post-checkout; G submodule update; cat ../order
cd work && git config --global filter.noisy.smudge 'echo smudge 日本 %f >&2; cat' && G submodule update --init; advance 1 2 3 4; G submodule update
cd work && G submodule update --init --quiet; advance 2 4; G submodule update --quiet; G submodule update --force
cd work && mkdir d && cd d && G submodule update --init; G submodule update --force ../mods
cd work && printf '[SUBMODULE "mods/lib3"]\n\tURL = ../lib3\n[Submodule "mods/lib10"]\n\tActive = true\n[core]\n\tabbrev = 12' >>.git/config && G submodule update --init; cat .git/config
cd work && printf '[submodule "mods/lib1"]\n[x "y"]\n\ta = 1\n\n# tail\n\n' >>.git/config && G submodule init && git config --remove-section submodule.mods/lib4; G submodule update --init; cat .git/config
cd work && printf '\n# last\n\n\n' >>.git/config && G submodule update --init; cat .git/config
cd work && git config -f .gitmodules submodule.mods/lib2.update merge && git config submodule.mods/lib1.url ../lib1 && G submodule update --init; cat .git/config
EOC

failed=0 total=0 number=0
while IFS= read -r line; do
    number=$((number + 1))
    case "$line" in *"${1-}"*) ;; *) continue ;; esac
    total=$((total + 1))
    base=$work/$number
    for side in git ngit; do
        mkdir -p "$base/run" || exit 99
        cp -a "$work/fixture/." "$base/run/" || exit 99
        if [ "$side" = git ]; then tool=git; else tool=$root/bin/ngit; fi
        (
            cd "$base/run" || exit 99
            r=$base/run
            GIT_CONFIG_GLOBAL=$r/gitconfig
            export GIT_CONFIG_GLOBAL r
            printf '[protocol "file"]\n\tallow = always\n' >gitconfig
            . "$work/helpers"
            G() { "$tool" "$@"; }
            eval "$line"
            echo "status $?"
        ) >"$base/$side.out" 2>"$base/$side.err" </dev/null || exit 99
        (cd "$base/run" && GIT_CONFIG_GLOBAL=/dev/null dump) >"$base/$side.tree" 2>&1
        mv "$base/run" "$base/$side.run" || exit 99
    done
    # Parallel clones report in the order they finish.
    case "$line" in *jobs*|*fetchJobs*)
        for side in git ngit; do
            { grep -av '^Cloning into \|^done\.$' "$base/$side.err"
              grep -a '^Cloning into \|^done\.$' "$base/$side.err" | LC_ALL=C sort
            } >"$base/sorted"
            mv "$base/sorted" "$base/$side.err"
        done ;;
    esac
    ok=1
    for kind in out err tree; do
        if ! cmp -s "$base/git.$kind" "$base/ngit.$kind"; then
            ok=0
            printf 'FAIL %s: %s\n' "$kind" "$line"
            diff -a "$base/git.$kind" "$base/ngit.$kind" | head -n "${SUBMODULE_LINES:-12}"
        fi
    done
    [ $ok = 1 ] || failed=$((failed + 1))
done <"$work/cases"

# Children of ngit must not inherit the pipes of other children (Git's do).
case "descriptors" in *"${1-}"*)
    total=$((total + 1))
    mkdir "$work/fd" && cp -a "$work/fixture/." "$work/fd/" || exit 99
    printf '%s\n' \
        'for f in /proc/self/fd/*; do' \
        '    case ${f##*/} in 0|1|2) continue ;; esac' \
        '    case $(readlink $f) in pipe:*) echo "$f" >>"$1/leak" ;; esac' \
        'done' \
        'echo ran >>"$1/ran"' \
        'cat' >"$work/list-pipes"
    printf '[protocol "file"]\n\tallow = always\n[filter "noisy"]\n\tsmudge = sh %s %s\n' \
        "$work/list-pipes" "$work" >"$work/fd/gitconfig"
    if (cd "$work/fd/work" && GIT_CONFIG_GLOBAL=$work/fd/gitconfig "$root/bin/ngit" \
            submodule update --init --jobs 8 >/dev/null 2>&1) &&
        [ -s "$work/ran" ] && [ ! -e "$work/leak" ]; then :; else
        echo "FAIL descriptors: a child of a checkout holds a pipe"; failed=$((failed + 1))
    fi ;;
esac
echo "submodule-update-parallel: $((total - failed))/$total passed ($work)"
[ $failed = 0 ]
