#!/bin/sh
# rm and mv of embedded nested repositories and other submodule follow-ups:
# cases for the harness of submodule-porcelain.sh.
# Usage: submodule-finish.sh [PATTERN]
set -u
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cases=$(mktemp "${TMPDIR:-/tmp}/ngit-finish.XXXXXX") || exit 1
trap 'rm -f "$cases"' EXIT
# @I@ embeds the git directory of sm/inner, @S@ then that of sm; @C@ adds a
# commit in sm/inner that exists nowhere else; @L@ shows what survived.
I='rm sm/inner/.git; mv .git/modules/sm/modules/inner sm/inner/.git; git config -f sm/inner/.git/config --unset core.worktree'
S='rm sm/.git; mv .git/modules/sm sm/.git; git config -f sm/.git/config --unset core.worktree'
C='(cd sm/inner \&\& echo u >>i \&\& git commit -qam unpushed)'
L='for d in .git/modules/sm .git/modules/sm/modules/inner sm/.git sm/inner/.git sm2/inner/.git d/sm/inner/.git; do if test -d $d; then echo "$d: $(GIT_WORK_TREE=. git --git-dir=$d log --all --format=%s | head -n 3)"; fi; done'
sed -n '/^__CASES__$/,$p' "$0" | sed 1d |
    sed -e "s~@I@~$I~g" -e "s~@S@~$S~g" -e "s~@C@~$C~g" -e "s~@L@~$L~g" >"$cases" || exit 1
CASES=$cases sh "$here/submodule-porcelain.sh" "$@"
exit $?
__CASES__
@I@; @C@; G rm sm; G rm -f sm; @L@
@I@; @S@; @C@; G rm sm; @L@
@I@; @S@; @C@; G rm -f sm; @L@; git status -s
@I@; @S@; @C@; (cd sm && git commit -qam inner); G rm sm; @L@
@I@; @S@; @C@; (cd sm && git commit -qam inner); git add sm; git commit -qm m; G rm sm; git status -s; @L@
@I@; @S@; @C@; G rm --cached sm; @L@
@I@; @S@; @C@; G rm -f --cached sm; @L@
@I@; @S@; G rm -n sm; @L@
@I@; @S@; G rm -q sm; git status -s; @L@
@I@; @S@; echo x >sm/inner/untracked; G rm sm; G rm -f sm; @L@
@I@; @S@; echo '*.o' >>sm/.git/info/exclude; echo x >sm/y.o; G rm sm; @L@; git status -s
@I@; @S@; echo x >>sm/l; G rm sm; G rm -f sm; @L@
@I@; @S@; echo x >>sm/l; (cd sm && git add l); G rm sm; @L@
@I@; @S@; @C@; G mv sm sm2; git status -s; @L@; git -C sm2/inner log --format=%s -1; cat .gitmodules
@I@; @C@; G mv sm sm2; cat sm2/.git; git -C sm2/inner log --format=%s -1; git -C sm2 status -s; @L@
@I@; @S@; @C@; mkdir d; git mv sm d/sm; G mv d d2; git status -s; git -C d2/sm/inner log --format=%s -1
@I@; @C@; mkdir d; git mv sm d/sm; G mv d d2; git status -s; cat d2/sm/.git; git -C d2/sm/inner log --format=%s -1
rm sm/.git; G rm -f sm; git status -s
ln -s nowhere sm/x; rm -r sm; ln -s nowhere sm; G rm -f sm; ls -l sm
git -C sm submodule -q deinit -f inner; G mv sm sm2; find sm2 -name .git; git status -s
rm -r sm/inner; mkdir sm/inner; G mv sm sm2; cat sm2/inner/.git; grep worktree .git/modules/sm/modules/inner/config
git -C sm config submodule.inner.active false; G mv sm sm2; cat sm2/inner/.git; grep worktree .git/modules/sm/modules/inner/config
git -C sm config -f .gitmodules --remove-section submodule.inner; G mv sm sm2; cat sm2/inner/.git; grep worktree .git/modules/sm/modules/inner/config
@S@; echo x >>sm/l; (cd sm && git commit -qam n); echo y >>sm/l; G rm sm; cat sm/l; @L@
@S@; (cd sm && git commit -q --allow-empty -m n); echo y >sm/untracked; G rm sm; cat sm/untracked
@S@; (cd sm && git commit -q --allow-empty -m n); echo y >>sm/l; (cd sm && git add l); G rm sm; git -C sm diff --cached --stat
@S@; (cd sm && git commit -q --allow-empty -m n); echo y >>sm/inner/i; G rm sm; cat sm/inner/i
@S@; (cd sm && git commit -q --allow-empty -m n); echo y >sm/inner/untracked; G rm sm; cat sm/inner/untracked
@S@; (cd sm && git config status.showUntrackedFiles no && git commit -q --allow-empty -m n); echo y >sm/untracked; G rm sm; cat sm/untracked
@I@; @S@; @C@; echo y >sm/inner/untracked; G rm sm; cat sm/inner/untracked
@S@; (cd sm && git commit -q --allow-empty -m n); G rm sm; @L@
git config status.submoduleSummary bogus; G status
git config status.submoduleSummary 1k; (cd sm && git commit -q --allow-empty -m e); G status
rm -r sm; echo f >sm; G status; G status -s; G diff; G status --porcelain=2
rm -r sm; ln -s 'dir/s m' sm; G status; G status -s; G diff; G diff --cached; G ls-files -m
rm -r sm; ln -s nowhere sm; G status -s; G diff
rm -r 'dir/s m'; ln -s ../sm 'dir/s m'; G status; G status -s
G grep -n i1 HEAD --recurse-submodules -- sm/inner
G grep -n --recurse-submodules i1 HEAD -- sm/inner/i
G grep -n --recurse-submodules . HEAD -- 'sm/'
G grep -n --recurse-submodules i1 HEAD -- sm sm/inner/i
G grep -n --recurse-submodules i1 HEAD -- '*i'
G grep -n --recurse-submodules i1 HEAD -- 'sm/in*' ':(glob)sm/**'
G grep -n --recurse-submodules . HEAD -- ':!sm'
git submodule deinit -q -f sm; G diff --submodule=diff HEAD~1; G log -1 -p --submodule=log
(cd sm && git checkout -q HEAD~1); G stash; git status -s; git -C sm rev-parse HEAD; G stash pop; git status -s
(cd sm && git checkout -q HEAD~1); git config -f .gitmodules submodule.sm.ignore none; git commit -qam i; G stash; git status -s
(cd sm && git checkout -q HEAD~1); git config -f .gitmodules submodule.sm.ignore bogus; G stash; git status -s
(cd sm && git checkout -q HEAD~1); git config submodule.sm.ignore none; G stash; git status -s
(cd sm && git checkout -q HEAD~1); git config submodule.sm.ignore bogus; G stash
(cd sm && git checkout -q HEAD~1); git add sm; G stash; git status -s; G stash pop; git status -s
(cd sm && git checkout -q HEAD~1); git add sm; git config -f .gitmodules submodule.sm.ignore bogus; G stash --staged; git status -s
(cd sm && git checkout -q HEAD~1); git add sm; git config -f .gitmodules submodule.../x.path sm; G stash --staged; git status -s
(cd sm && git checkout -q HEAD~1); git config -f .gitmodules submodule.sm.ignore dirty; G stash; G stash list
echo x >>sm/l; git config -f .gitmodules submodule.sm.ignore none; G stash; git status -s
echo x >sm/u; git config -f .gitmodules submodule.sm.ignore untracked; G stash; echo y >>a; G stash push -- sm a; git status -s
rm .gitmodules; (cd sm && git checkout -q HEAD~1); G stash; git status -s
(cd sm && git checkout -q HEAD~1); echo x >>a; G stash; git diff-tree -r stash^2 stash; git status -s
git update-index --cacheinfo 160000,1111111111111111111111111111111111111111,sm; G diff-index -p HEAD; G diff HEAD; G diff --submodule=short HEAD
c=$(git rev-parse HEAD:sm); printf '0 %040d\tsm\n160000 %s 1\tsm\n160000 %s 2\tsm\n' 0 $c $c | git update-index --index-info; G diff --raw; G diff-files; G diff
printf '0 %040d\tsm\n160000 54fa8099b65dda9758aac98c5b2f9f40c0ac952a 1\\tsm\\n160000 54fa8099b65dda9758aac98c5b2f9f40c0ac952a 2\\tsm\\n160000 1111111111111111111111111111111111111111 3\\tsm\\n' 0 | git update-index --index-info; G status --porcelain=v2; echo u>sm/untracked; echo >>sm/l; G status --porcelain=v2
printf '0 %040d\tsm\n160000 54fa8099b65dda9758aac98c5b2f9f40c0ac952a 1\\tsm\\n160000 1111111111111111111111111111111111111111 2\\tsm\\n160000 54fa8099b65dda9758aac98c5b2f9f40c0ac952a 3\\tsm\\n' 0 | git update-index --index-info; G status --porcelain=v2; echo u>sm/untracked; echo >>sm/l; G status --porcelain=v2
printf '0 %040d\tsm\n160000 54fa8099b65dda9758aac98c5b2f9f40c0ac952a 2\\tsm\\n160000 1111111111111111111111111111111111111111 3\\tsm\\n' 0 | git update-index --index-info; G status --porcelain=v2; echo u>sm/untracked; echo >>sm/l; G status --porcelain=v2
printf '0 %040d\tsm\n160000 1111111111111111111111111111111111111111 1\\tsm\\n160000 1111111111111111111111111111111111111111 3\\tsm\\n' 0 | git update-index --index-info; echo u>sm/untracked; G status --porcelain=v2
printf '0 %040d\tsm\n100644 b68fde2a051d9af2fe3ff4c96c0898e5a3212e4d 2\\tsm\\n160000 1111111111111111111111111111111111111111 3\\tsm\\n' 0 | git update-index --index-info; echo u>sm/untracked; G status --porcelain=v2
