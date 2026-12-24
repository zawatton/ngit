#!/bin/sh
# Run submodule add, update and clone --recurse-submodules cases with Git and
# ngit at the same path, and compare output, exit status and repository state.
# Usage: submodule-update.sh [PATTERN]; SUBMODULE_JOBS cases run at a time.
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
        git -C "$dir" ls-files -s 2>&1
        git -C "$dir" status --porcelain 2>&1
    done
}

if [ "${1-}" = --case ]; then
    work=${2:?} number=${3:?}
    case "$work" in /*/ngit-subup.*) ;; *) exit 99 ;; esac
    case "$number" in ''|*[!0-9]*) exit 99 ;; esac
    line=$(sed -n "${number}p" "$work/cases")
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
            G() { "$tool" "$@"; }
            eval "$line"
            echo "status $?"
        ) >"$base/$side.out" 2>"$base/$side.err" </dev/null || exit 99
        (cd "$base/run" && GIT_CONFIG_GLOBAL=/dev/null dump) >"$base/$side.tree" 2>&1
        mv "$base/run" "$base/$side.run" || exit 99
    done
    for kind in out err tree; do
        if ! cmp -s "$base/git.$kind" "$base/ngit.$kind"; then
            { printf 'FAIL %s: %s\n' "$kind" "$line"
              diff -a "$base/git.$kind" "$base/ngit.$kind" | head -n "${SUBMODULE_LINES:-12}"
            } >>"$base/failed"
        fi
    done
    exit 0
fi

work=$(mktemp -d "${TMPDIR:-/tmp}/ngit-subup.XXXXXX") || exit 1
work=$(CDPATH= cd -- "$work" && pwd -P) || exit 1
fixture=$work/fixture
mkdir -p "$fixture" || exit 1
(
    cd "$fixture" || exit 1
    export GIT_CONFIG_GLOBAL=/dev/null
    al() { git -c protocol.file.allow=always -c init.defaultBranch=main "$@"; }
    for name in leaf mid top sup; do
        al init -q $name && echo $name >$name/f && git -C $name add f &&
            git -C $name commit -qm $name || exit 1
    done
    al -C mid submodule --quiet add ../leaf deep/leaf && git -C mid commit -qm leaf &&
        al -C top submodule --quiet add ../mid mid && git -C top commit -qm mid &&
        al clone -q top work
) || exit 1

# The fixture moves with each case, so nothing in it may hold an absolute path.
find "$fixture" -name config -path '*.git*' | while IFS= read -r file; do
    sed -i "s|url = $fixture/|url = ../|" "$file"
done

# $r is the directory of the running case; "up" adds a commit to leaf.
cat >"$work/cases" <<'EOC'
cd work && G submodule update; G submodule update mid; G submodule update --init; G submodule update
cd work && G submodule update --init --recursive; G submodule update --recursive
cd work && G -c protocol.file.allow=never submodule update --init
cd work && GIT_CONFIG_GLOBAL=/dev/null G submodule update --init
cd work && G submodule update --init --recursive -q; git -C ../leaf commit -q --allow-empty -m up; G submodule update --remote --recursive
cd work && G submodule update --init --recursive -q; echo dirty >>mid/f; git -C mid/deep/leaf checkout -q main; G submodule update --recursive; G submodule update --recursive --force
cd work && G submodule update --init -q; echo two >../mid/f; git -C ../mid commit -qam two; git -C mid fetch -q; git update-index --cacheinfo 160000,$(git -C ../mid rev-parse HEAD),mid; echo x >mid/f; G submodule update; G submodule update --merge; G submodule update --rebase; G submodule update --force
cd work && G submodule update --init -q; git -C ../mid commit -q --allow-empty -m new; git update-index --cacheinfo 160000,$(git -C ../mid rev-parse HEAD),mid; G submodule update; G submodule update
cd work && G submodule update --init -q; git update-index --cacheinfo 160000,0123456789012345678901234567890123456789,mid; G submodule update >/dev/null 2>../err; echo $?; tail -n 1 ../err; rm ../err
cd work && G submodule update --init -q; git -C mid commit -q --allow-empty -m l; G submodule update --merge; git -C mid commit -q --allow-empty -m l2; G submodule update --rebase; G submodule update
cd work && G submodule update --init -q; git config submodule.mid.update '!echo run'; git -C mid commit -q --allow-empty -m l; G submodule update; git config submodule.mid.update none; G submodule update; G submodule update --checkout; git config submodule.mid.update '!exit 3 #'; git -C mid commit -q --allow-empty -m l; G submodule update; git config submodule.mid.update bogus; G submodule update
cd work && git config -f .gitmodules submodule.mid.update '!touch ../pwned'; G submodule update --init; ls ..
cd work && git config submodule.mid.url $r/nothere; git config submodule.mid.active true; G submodule update --init
cd work && git -C ../mid config -f .gitmodules submodule.deep/leaf.url ../nothere && git -C ../mid commit -qam bad && git update-index --cacheinfo 160000,$(git -C ../mid rev-parse HEAD),mid && G submodule update --init --recursive
cd work && mkdir sub && cd sub && G submodule update --init --recursive ../mid; G submodule update nomatch ../mid; G submodule update --remote ../mid; G -C .. submodule update --init --recursive
cd work && h=$(git rev-parse HEAD:mid) && git update-index --force-remove mid && printf '160000 %s 1\tmid\n160000 %s 2\tmid\n' $h $h | git update-index --index-info && G submodule update --init
cd work && printf '[submodule "../evil"]\n\tpath = mid\n\turl = ../mid\n' >.gitmodules && G submodule update --init
cd work && printf '[submodule "mid"]\n\tpath = mid\n\turl = -evil\n' >.gitmodules && G submodule update --init
cd work && G submodule update --init -q mid; G submodule update --init -q; rmdir mid 2>/dev/null; mv mid ../moved; ln -s ../moved mid; G submodule update; G submodule update --init
cd work && G submodule update --init -q && rm -r mid && mkdir mid && echo z >mid/z && G submodule update; G submodule update --require-init
cd work && G submodule update --init -q; git worktree add -q ../linked 2>&1; cd ../linked && G submodule update --init --recursive
cd work && G submodule update --filter=blob:none; echo $?; G submodule update -x; G submodule update --depth x
cd work && G submodule update --init --depth 1 --recursive --jobs 3 --no-recommend-shallow --reference $r/mid
G clone --recurse-submodules top c1; G -C c1 submodule update
G clone -q --recurse-submodules=mid top 'c 2'
G clone --recursive --shallow-submodules --remote-submodules --jobs=2 "file://$r/top" c3
G clone -c submodule.active=foo --recurse-submodules --no-local top c4
GIT_CONFIG_GLOBAL=/dev/null G clone --recurse-submodules top c5
G clone --no-checkout --recurse-submodules top c6; G clone --also-filter-submodules top c7; G clone --bare --recurse-submodules top c8
cd sup && G submodule add ../leaf && G submodule add ../mid 'sp ace/日本' && G submodule add -q $r/leaf abs; G submodule add ../leaf
cd sup && G submodule add leaf x; G submodule add ../nothere x; G submodule add ../leaf ../x; G submodule add; G submodule add --depth
cd sup && echo 'ig/' >.gitignore && G submodule add ../leaf ig/a; G submodule add -f ../leaf ig/a
cd sup && git init -q empty && G submodule add ./empty; mkdir plain && echo p >plain/p && G submodule add ../leaf plain; git clone -q ../leaf ex && G submodule add ../leaf ex
cd sup && G submodule add --name n ../leaf one && G submodule add --name n ../leaf two; G submodule add -f --name n ../leaf two; git rm -qrf one; G submodule add --name n ../leaf three; G submodule add -f --name n ../leaf three; G submodule add --name ../bad ../leaf four
cd sup && G submodule add -b main ../leaf b && G submodule add -b nob ../leaf nob; G submodule add --branch main --depth=1 "file://$r/leaf" d
cd sup && git config submodule.active 'act/*' && G submodule add ../leaf act/1 && G submodule add ../leaf no/1
cd sup && mkdir sb && cd sb && G submodule add ../../leaf y; G submodule add $r/leaf y; G submodule add --reference ../../leaf $r/leaf z
cd sup && ln -s ../target .gitmodules && G submodule add ../leaf one >/dev/null 2>&1; echo $?; rm -f ../target
cd sup && G submodule add ../mid m && G submodule add ../leaf m/x; G submodule add --name m/x ../leaf y; G submodule add ../leaf .gitmodules
mkdir 'new 新' && cd 'new 新' && git init -q . && G submodule add ../leaf && G submodule add ../mid "q'uote" && G submodule update --init --recursive
git init -q -b main none && cd sup && G submodule add ../none e; G submodule add --name 'a b' ../leaf 'x y'; G -C .. -C sup submodule update
mkdir h && printf '#!/bin/sh\necho "hook $* $(basename "$PWD")" >&2\n' >h/post-checkout && chmod +x h/post-checkout && git config -f gitconfig core.hooksPath "$r/h" && G clone --recurse-submodules top c9
cd work && G submodule update --init -q && git -C ../mid checkout -q -b side && git -C ../mid commit -q --allow-empty -m side && git -C ../mid checkout -q main && git config -f .gitmodules submodule.mid.branch side && G submodule update --remote; git config submodule.mid.branch .; G submodule update --remote; git config submodule.mid.branch nob; G submodule update --remote
cd work && G submodule update --init --single-branch --dissociate --progress --recursive >/dev/null 2>&1; echo $?; git -C mid config --get-all remote.origin.fetch
cd work && mkdir -p mid && echo keep >mid/mine && G submodule update --init; cat mid/mine
cd work && G submodule update --init -q && echo local >mid/f && git -C ../mid commit -q --allow-empty -m n && G submodule update --remote; cat mid/f
git -C leaf config uploadpack.allowReachableSHA1InWant true; G clone --recurse-submodules --reference "$r/top" top c10; G clone -q --recurse-submodules --reference-if-able "$r/top" top c11; cat c11/.git/modules/mid/config
EOC

count=$(wc -l <"$work/cases")
number=0 list=
while [ "$number" -lt "$count" ]; do
    number=$((number + 1))
    case "$(sed -n "${number}p" "$work/cases")" in *"${1-}"*) list="$list $number" ;; esac
done
printf '%s\n' $list | xargs -P "${SUBMODULE_JOBS:-2}" -I {} sh "$0" --case "$work" {} || exit 1
failed=0 total=0
for number in $list; do
    total=$((total + 1))
    if [ -f "$work/$number/failed" ]; then
        failed=$((failed + 1))
        cat "$work/$number/failed"
    fi
done
printf '%s cases, %s failed (%s)\n' "$total" "$failed" "$work"
[ "$failed" = 0 ]
