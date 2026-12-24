#!/bin/sh
# Run each case with Git and with ngit on a copy of one submodule fixture at
# the same path, and compare stdout, stderr, status and the repository state.
# Usage: submodule-porcelain.sh [PATTERN]; CASES=FILE replaces the case list.
set -u
ulimit -v 8388608
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(dirname -- "$here")
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=Test \
    GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org \
    GIT_AUTHOR_DATE='1700000000 +0900' GIT_COMMITTER_DATE='1700000000 +0900' LC_ALL=C.UTF-8
umask 022

if [ "${1-}" = --case ]; then
    work=${2:?} number=${3:?}
    case "$work" in /*/ngit-submod.*) ;; *) exit 99 ;; esac
    line=$(sed -n "${number}p" "$work/cases")
    base=$work/$number
    for side in git ngit; do
        mkdir -p "$base" || exit 99
        rm -rf "${work:?}/run-$number"
        cp -a "$work/fixture" "$work/run-$number" || exit 99
        if [ "$side" = git ]; then tool=git; else tool=$root/bin/ngit; fi
        (
            cd "$work/run-$number/repo" || exit 99
            HOME=$work/run-$number/home
            export HOME tool
            G() { "$tool" "$@"; }
            find . -name .git -prune -o -type f -exec touch -d 2020-01-01 {} +
            git update-index -q --refresh >/dev/null 2>&1
            eval "$line"
            echo "status $?"
        ) >"$base/$side.out" 2>"$base/$side.err" </dev/null
        (
            cd "$work/run-$number/repo" || exit 99
            git ls-files -s -t 2>&1
            git for-each-ref
            git cat-file -p HEAD
            cat .gitmodules .git/config .git/MERGE_MSG 2>&1
            find . -name .git -type f | LC_ALL=C sort | xargs -r head
            find .git/modules -name config 2>/dev/null | LC_ALL=C sort | xargs -r head -n 30
            find . \( -name .git -prune \) -o -print | LC_ALL=C sort
            find . -name .git -prune -o -type f -print | LC_ALL=C sort | tr '\n' '\0' | xargs -0 -r head -n 20
        ) >"$base/$side.tree" 2>&1
    done
    rm -rf "${work:?}/run-$number"
    for kind in out err tree; do
        if ! cmp -s "$base/git.$kind" "$base/ngit.$kind"; then
            { printf 'FAIL %s: %s\n' "$kind" "$line"
              diff -a "$base/git.$kind" "$base/ngit.$kind" | head -n "${PLUMBING_LINES:-10}"
            } >>"$base/failed"
        fi
    done
    : >"$base/done"
    exit 0
fi

sh "$root/tools/build-elc.sh" || exit 1
temp_parent=$(CDPATH= cd -- "${TMPDIR:-/tmp}" && pwd -P) || exit 1
work=$(mktemp -d "$temp_parent/ngit-submod.XXXXXX") || exit 1
trap 'rm -rf "${work:?}"' EXIT
sh "$here/make-submodule-fixture.sh" "$work/fixture" >/dev/null || exit 1
# The fixture is copied for each run: make its absolute URLs keep working.
if [ -n "${CASES-}" ]; then
    grep -v '^#' "$CASES" | grep -v '^$' >"$work/cases"
else
    sed -n '/^__CASES__$/,$p' "$0" | sed 1d | grep -v '^#' | grep -v '^$' >"$work/cases"
fi
[ "$(wc -l <"$work/cases")" -gt 0 ] || { echo "no cases" >&2; exit 1; }
[ $# -eq 0 ] || { grep -e "$1" "$work/cases" >"$work/some"; mv "$work/some" "$work/cases"; }
total=$(wc -l <"$work/cases")
seq 1 "$total" | xargs -r -P "${SUBMODULE_JOBS:-2}" -I '{}' sh "$0" --case "$work" '{}'
failed=0
i=1
while [ "$i" -le "$total" ]; do
    if [ -f "$work/$i/failed" ]; then
        cat "$work/$i/failed"; failed=$((failed + 1))
    elif [ ! -f "$work/$i/done" ]; then
        echo "FAIL did not run: case $i"; failed=$((failed + 1))
    fi
    i=$((i + 1))
done
echo "submodule-porcelain: $((total - failed))/$total passed"
[ "$failed" -eq 0 ]
exit $?
__CASES__
G status
echo x >>sm/l; G status
echo x >sm/new; G status
echo x >>sm/l; echo y >sm/new; (cd sm && git commit -qam x); G status
echo x >sm/inner/new; G status
echo x >sm/inner/new; G status --porcelain=v2
echo x >sm/inner/new; G status --porcelain
echo x >>sm/l; echo y >sm/new; G status -s
echo x >sm/new; G status -s
(cd sm && git checkout -q HEAD~1); G status -s
(cd sm && git checkout -q HEAD~1); G diff
(cd sm && git checkout -q HEAD~1); G diff --submodule
(cd sm && git checkout -q HEAD~1); G diff --submodule=log
(cd sm && git checkout -q HEAD~1); echo x >sm/new; echo y >>sm/l; G diff --submodule=diff
G log --submodule -p -2
G log --submodule=diff -p -2
G show --submodule=log HEAD~1
G format-patch --submodule=log -1 --stdout
echo x >sm/new; G -c diff.ignoreSubmodules=none diff
echo x >sm/new; G diff --ignore-submodules=dirty
echo x >>sm/l; G -c submodule.sm.ignore=all status
echo x >>sm/l; git config -f .gitmodules submodule.sm.ignore all; G status
echo x >>sm/l; git config -f .gitmodules submodule.sm.ignore dirty; G diff
echo x >>sm/l; git config diff.ignoreSubmodules all; G status
echo x >>sm/l; G -c diff.ignoreSubmodules=all commit -m x
G rm sm
G rm --cached sm
echo x >>sm/l; G rm sm
echo x >>sm/l; G rm -f sm
G rm -r dir
G rm 'dir/s m'
git submodule absorbgitdirs -q; G mv sm sm2
G mv sm sm2
G mv dir d2
G mv 'dir/s m' 'dir/t'
G ls-files --recurse-submodules
G ls-files --recurse-submodules -s
G grep --recurse-submodules l
G -c submodule.recurse=true grep i
G grep --recurse-submodules --cached i
G grep --recurse-submodules i HEAD
G grep --recurse-submodules --untracked i
G archive HEAD | tar t
git rm -q --cached sm; G add sm
git submodule deinit -q -f sm; G add sm
git submodule deinit -q -f sm; echo x >sm/new; G add sm/new
echo x >sm/new; G add sm/new
echo x >sm/new; G add .
git init -q nest; (cd nest && git commit -q --allow-empty -m n); G clean -nd; G clean -fd; G clean -ffd
git init -q nest; G add nest
G stash list; echo x >>sm/l; G stash
(cd sm && git checkout -q HEAD~1); G stash; G status; G stash pop
(cd sm && git checkout -q HEAD~1); git add sm; echo x >sm/u; echo y >'dir/s m/u'; git config submodule.sm.ignore all; G diff --cached; G diff; G log --oneline --raw -2; G show --stat; G diff HEAD~1 HEAD; G diff-index --cached HEAD; G status -s; G status
(cd sm && git checkout -q HEAD~1); git add sm; echo x >>sm/l; git config diff.ignoreSubmodules all; G diff --cached; G diff; G log --oneline -p -1; G diff-tree -p HEAD~1 HEAD; G diff-index --cached HEAD; G diff-files; G status -s; G commit --dry-run --short; G commit -m c
(cd sm && git checkout -q HEAD~1); echo x >sm/u; G diff-files -p; G diff-index -p HEAD; G status -s --ignore-submodules=all; G status -s --ignore-submodules=dirty; G status -s --ignore-submodules; G status --porcelain=v2 --ignore-submodules=untracked
(cd sm && git checkout -q HEAD~1); git add sm; G status --ignore-submodules=all; G commit --dry-run; G diff --cached --ignore-submodules=all
echo x >sm/u; echo y >>'dir/s m/i'; G -c diff.ignoreSubmodules=none diff; G diff-files --ignore-submodules=none; G diff --ignore-submodules=untracked --exit-code; G diff-files --quiet; G diff-index --quiet HEAD --
echo x >sm/u; G status -uno; G status -s -uno; G diff
(cd sm && git config status.showUntrackedFiles no); echo x >sm/u; G status; G diff
rm -rf sm; G status; G diff --ignore-submodules=all; G status --ignore-submodules=all
rm -rf sm; git config submodule.sm.ignore all; G status; G diff-files
git config submodule.sm.ignore bogus; echo x >>sm/l; G status -s
git config -f .gitmodules submodule.sm.ignore all; (cd sm && git checkout -q HEAD~1); git add sm; G status; G commit -m c
git config submodule.sm.ignore all; (cd sm && git checkout -q HEAD~1); G commit -a -m c; G status
G status --ignore-submodules=bogus
(cd sm && git checkout -q HEAD~1); echo x >sm/untracked; echo y>>sm/l; G diff --submodule=log; G diff --submodule=log --color; G diff --submodule=log -R; G -c diff.ignoreSubmodules=none diff --submodule=log
(cd sm && git checkout -q HEAD~1); echo y>>sm/l; G diff --submodule=diff --color; G diff --submodule=diff -R; G -c diff.submodule=diff diff; G -c diff.submodule=log diff HEAD~1
(cd sm && git checkout -qb side HEAD~1; echo z>>l; git commit -qam 'side change'); G diff --submodule=log; G diff --submodule=diff; G diff --submodule=log --stat -p
git update-index --cacheinfo 160000,1111111111111111111111111111111111111111,sm; G diff --cached --submodule=log; G diff --submodule=diff; G diff --cached --submodule=diff
git rm -q --cached 'dir/s m'; G diff --cached --submodule=log; G diff --cached --submodule=diff
git rm -qf sm; G diff --cached --submodule=log; G diff --cached --submodule=diff; G status
git rm -qf --cached sm; G diff --cached --submodule=diff; G diff --cached --submodule=log --color
G log --submodule=log --graph -p; G log -p --submodule=diff --color -2; G -c diff.submodule=log show HEAD~1; G -c diff.submodule=log format-patch -2 --stdout
(cd sm && git checkout -q HEAD~1); G stash show -p --submodule; G diff-index -p --submodule=log HEAD; G diff-files --submodule=log -p; G diff-tree --submodule=diff -p -r HEAD~1 HEAD
(cd sm && git checkout -q HEAD~1); git add sm; git commit -qm back; G log -p --submodule=log -2; G -c diff.submodule=log diff-tree -p HEAD~1 HEAD
(cd sm && git checkout -q HEAD~1); git add sm; git stash -q; G stash show -p --submodule=log; G -c diff.submodule=diff stash show -p
rm sm/.git; rm -r sm; echo hi > sm; git add sm; G diff --cached --submodule=log; G diff --cached --submodule=diff
git submodule deinit -q -f sm; (cd . ); G diff --submodule=diff HEAD~1; G log -1 -p --submodule=log
echo y>>sm/inner/i; G diff --submodule=diff; G diff --submodule=log; G status --porcelain=v2
G rm sm; git status -s
G rm sm/; git diff --cached
G rm --cached sm; git status -s
G rm -r dir; git diff --cached
G rm -n sm
G rm -q 'dir/s m'; git status -s
G rm -r .
G rm sm 'dir/s m'; git diff --cached
echo x >>sm/l; G rm sm; G rm -f sm; git status -s
echo x >sm/u; G rm sm; G rm --cached sm
echo x >sm/inner/u; G rm sm
echo x >>sm/l; G rm --cached sm
(cd sm && git checkout -q HEAD~1); G rm sm; G rm --cached sm
(cd sm && git checkout -q HEAD~1); git add sm; G rm sm; G rm --cached sm; G rm -f sm
echo '#x' >>.gitmodules; G rm sm; G rm --cached sm; G mv sm s2
echo '#x' >>.gitmodules; git add .gitmodules; G rm sm; git diff --cached
rm -r sm; G rm sm; git status -s
git config -f .gitmodules submodule.sm.path other; git add .gitmodules; G rm sm; git status -s
rm sm/.git; mv .git/modules/sm sm/.git; git config -f sm/.git/config --unset core.worktree; G rm sm; cat .git/modules/sm/config; cat .git/modules/sm/modules/inner/config
rm sm/.git; mv .git/modules/sm sm/.git; git config -f sm/.git/config --unset core.worktree; echo x >>sm/l; G rm sm; cat sm/.git sm/inner/.git; git -C sm/inner status -s
git clone -q ../inner emb; git update-index --add --cacheinfo 160000,$(git -C emb rev-parse HEAD),emb; G rm emb; G rm -f emb; G rm --cached emb
git clone -q ../inner emb; git update-index --add --cacheinfo 160000,$(git -C emb rev-parse HEAD),emb; G mv emb emb2; git status -s; git -C emb2 log --oneline
ln -s ../x sm/link; mkdir ../x; echo keep >../x/f; G rm -f sm; cat ../x/f
rm -r sm; ln -s ../x sm; mkdir ../x; echo keep >../x/f; G rm -f sm; cat ../x/f
G mv sm sm2; git status -s; cat sm2/.git sm2/inner/.git; git -C sm2 status -s; git -C sm2/inner status -s
G mv sm sm2/; G mv sm dir; git status -s
G mv sm dir/; git status -s; cat dir/sm/.git; git -C dir/sm/inner log --oneline
G mv dir d2; git status -s; git -C 'd2/s m' log --oneline; cat 'd2/s m/.git'
G mv 'dir/s m' 'dir/日本'; git status -s; cat .gitmodules; git -C 'dir/日本' status -s
G mv -n sm sm2; G mv -v sm sm2
G mv -v dir d2
G mv sm sm/x; G mv sm a; G mv 'dir/s m' dir/keep; G mv dir sm
cd dir && G mv 's m' ../top && git status -s
cd dir && G rm 's m' && git status -s
cd sm && G rm inner; git status -s
cd sm && G mv inner i2; git status -s; cat i2/.git .gitmodules
git submodule deinit -q -f sm; G mv sm sm3; G rm -f sm3; git status -s
G ls-files --recurse-submodules; G ls-files --recurse-submodules -s; G ls-files --recurse-submodules -z
G ls-files --recurse-submodules -m; G ls-files --recurse-submodules -o; G ls-files --recurse-submodules -u; G ls-files --recurse-submodules --error-unmatch
G ls-files --recurse-submodules -- sm; G ls-files --recurse-submodules -- sm/l 's*/inner' dir
cd sm && G ls-files --recurse-submodules; cd ../dir && G ls-files --recurse-submodules; G ls-files --recurse-submodules --full-name
G -c submodule.recurse=true ls-files
git config submodule.sm.active false; G ls-files --recurse-submodules; G grep --recurse-submodules l
git submodule deinit -q -f sm; G ls-files --recurse-submodules -s; G grep --recurse-submodules i HEAD; G grep --recurse-submodules --cached i
git config submodule.active .; rm -r sm; G ls-files --recurse-submodules; G grep --recurse-submodules --cached i; G grep --recurse-submodules i HEAD
G grep --recurse-submodules l; G grep --recurse-submodules --cached i; G grep --recurse-submodules i HEAD; G grep --recurse-submodules i HEAD~1
G -c submodule.recurse=true grep i; G -c submodule.recurse=true grep --no-recurse-submodules i
G grep --untracked --recurse-submodules i; G -c submodule.recurse=true grep --untracked i
G grep --recurse-submodules -n l -- sm; G grep --recurse-submodules -c l -- 's*/l'; G grep --recurse-submodules -l i -- dir
G grep --recurse-submodules --heading --break -n i HEAD~1 -- dir sm
G grep --recurse-submodules -q zzz; G grep --recurse-submodules -L zz; G grep --recurse-submodules -h -e i1 --and --not -e zz -p
echo more >>sm/l; echo untr >sm/u; G grep --recurse-submodules -e more -e untr; G grep --recurse-submodules -C1 l2; G grep --recurse-submodules -W i2
cd sm && G grep --recurse-submodules i; G grep --recurse-submodules --full-name i; cd ../dir && G grep --recurse-submodules i
G grep --recurse-submodules -F -e '[' HEAD
echo x >sm/new; G add sm/new
echo x >sm/inner/new; G add sm/inner/new
git submodule deinit -q -f sm; echo x >sm/new; G add sm/new
echo x >sm/new; G add -A; git status -s
echo x >sm/new; G add .; git status -s
echo x >>sm/l; G add sm/; git status -s
(cd sm && git checkout -q HEAD~1); G add sm; git status -s
(cd sm && git checkout -q HEAD~1); G add -u; git status -s
git submodule deinit -q -f sm; G add sm; G add -A; git status -s
cd dir && G add ../sm/nothing
git init -q nest; (cd nest && git commit -q --allow-empty -m n); G clean -nd; G clean -fd; G clean -ffd
git init -q nest; (cd nest && git commit -q --allow-empty -m n); G add nest; git status -s
git init -q nest; G add nest
echo u >sm/u; G clean -nd; G clean -ffdx; git -C sm status -s
git submodule deinit -q -f sm; G clean -nffd; G clean -ffd
git rm -q --cached sm; G clean -nd; G clean -fd; G clean -nffd
(cd sm && git checkout -q HEAD~1); G commit -a -m m; git ls-files -s sm
(cd sm && git checkout -q HEAD~1); git add sm; G commit -m m
(cd sm && git checkout -q HEAD~1); G commit -m m sm
(cd sm && git checkout -q HEAD~1); G stash; git status -s; git -C sm rev-parse HEAD; G stash pop; git status -s
(cd sm && git checkout -q HEAD~1); git add sm; G stash; git status -s; G stash pop; git status -s
git checkout -qb b; (cd sm && git checkout -q HEAD~1); git commit -qam back; git checkout -q main; echo z >>a; git commit -qam z; G merge b -m m; git ls-files -s sm
git checkout -qb b; (cd sm && git checkout -q HEAD~1); git commit -qam back; git checkout -q main; G merge b; git ls-files -s sm
git checkout -qb b; (cd sm && git checkout -q HEAD~1); git commit -qam back; git checkout -q main; echo z >>a; git commit -qam z; G cherry-pick b; git ls-files -s sm
git checkout -qb b; (cd sm && git checkout -q HEAD~1); git commit -qam back; git checkout -q main; echo z >>a; git commit -qam z; G rebase b; git ls-files -s sm
git checkout -qb b HEAD~1; (cd sm && git checkout -qb s1 HEAD~1 && echo q >q && git add q && git commit -qm q); git commit -qam side; git checkout -q main; git submodule -q update; G merge b; git ls-files -s sm; git status -s
git checkout -qb b; (cd sm && git checkout -qb s1 && echo q >q && git add q && git commit -qm q); git commit -qam ahead; git checkout -q main; git submodule -q update; echo z >>a; git commit -qam z; G merge b; git ls-files -s sm
git checkout -qb b; (cd sm && git checkout -qb s1 && echo q >q && git add q && git commit -qm q); git commit -qam ahead; (cd sm && echo r >r && git add r && git commit -qm r); git commit -qam ahead2; git checkout -q main; git submodule -q update; (cd sm && git checkout -q s1); G merge b; git ls-files -s sm
# Data from strangers, and unusual places.
git config -f .gitmodules submodule.../x.path sm; git config -f .gitmodules submodule.../x.url ../lib; G ls-files --recurse-submodules; G status -s; G diff --submodule=log
mv .gitmodules gm; ln -s gm .gitmodules; git add .gitmodules; echo x >>sm/l; G status -s; G ls-files --recurse-submodules
(cd sm && git checkout -q HEAD~1); git worktree add -q ../wt; cd ../wt && G status && G diff --submodule=log && G ls-files --recurse-submodules
(cd sm && git checkout -q HEAD~1); cd .. && G -C repo diff --submodule=log && G -C repo/dir status -s
git init -q empty && cd empty && G status && G diff --submodule=log && G ls-files --recurse-submodules && G grep --recurse-submodules x
# rm must not lose files inside a submodule.
echo x >sm/u; G rm -n sm; G rm sm; ls sm
echo x >sm/u; G rm -n --cached sm; G rm -n -f sm
git -C sm config status.showUntrackedFiles no; echo x >sm/u; G rm -n sm; G rm sm; ls sm
git config status.showUntrackedFiles no; echo x >sm/u; G rm -n sm; G rm sm; ls sm
echo x >sm/inner/u; G rm -n sm; G rm sm; ls sm/inner
echo x >'dir/s m/u'; G rm -r -n dir; G rm -r dir; ls 'dir/s m'
git config submodule.sm.ignore all; echo x >sm/u; G rm -n sm; G rm sm; ls sm
git config diff.ignoreSubmodules all; echo x >sm/u; G rm sm; ls sm
git submodule deinit -q -f sm; echo x >sm/u; G rm -n sm; G rm sm; ls sm
rm sm/.git; G rm -n sm; G rm sm; ls sm
echo '*.ig' >>.git/modules/sm/info/exclude; echo x >sm/a.ig; G rm -n sm
