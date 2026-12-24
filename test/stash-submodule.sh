#!/bin/sh
# stash and the ignore settings of submodules: cases for the harness of
# submodule-porcelain.sh.  A stash must not change a submodule or lose changes.
# Usage: stash-submodule.sh [PATTERN]
set -u
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cases=$(mktemp "${TMPDIR:-/tmp}/ngit-stash-sub.XXXXXX") || exit 1
trap 'rm -f "$cases"' EXIT
# @N@ makes a commit in sm; @D@ also leaves changes in it; @H@ keeps
# .gitmodules in HEAD only; @L@ shows what is left in sm and the stash.
N='(cd sm \&\& git commit -q --allow-empty -m n)'
D='(cd sm \&\& git commit -q --allow-empty -m n \&\& echo y >>l \&\& echo u >u)'
H='git update-index --force-remove .gitmodules; rm .gitmodules'
L='git status -s; git -C sm status -s; git -C sm log --format=%s -1; git stash list; git diff stash^ stash --stat 2>\&1'
sed -n '/^__CASES__$/,$p' "$0" | sed 1d |
    sed -e "s~@N@~$N~g" -e "s~@D@~$D~g" -e "s~@H@~$H~g" -e "s~@L@~$L~g" >"$cases" || exit 1
CASES=$cases sh "$here/submodule-porcelain.sh" "$@"
exit $?
__CASES__
@D@; git config submodule.sm.ignore all; echo x >>a; G stash; @L@; G stash pop; git status -s
@D@; git config submodule.sm.ignore none; echo x >>a; G stash; @L@; G stash pop; git status -s
@D@; git config -f .gitmodules submodule.sm.ignore dirty; G stash -u; @L@; G stash pop; git status -s
@D@; git config diff.ignoreSubmodules all; echo x >>a; G stash push -u; @L@
@D@; git add sm; git config submodule.sm.ignore all; G stash; @L@; G stash apply --index; git status -s
@D@; git add sm; echo x >>a; G stash push --keep-index; @L@
@D@; git add sm; G stash push --staged; @L@
@D@; git config submodule.sm.ignore all; G stash push -- sm; @L@
@D@; echo x >>a; G stash create >/dev/null; git status -s; git -C sm status -s
@D@; echo x >>a; cd sm && G stash; git status -s; cat l u; git stash list
@D@; git config -f .gitmodules submodule.sm.ignore bogus; echo x >>a; G stash; @L@
@D@; git config submodule.sm.ignore none; git commit -qam m 2>/dev/null; @H@; G stash; @L@
@D@; git config -f .gitmodules submodule.sm.ignore none; git commit -qm i .gitmodules; @H@; G stash; @L@
@D@; git config -f .gitmodules submodule.sm.ignore none; git commit -qm i .gitmodules; @H@; git add sm; G stash push --staged -- sm; @L@
git config -f .gitmodules submodule.sm.ignore all; git commit -qm i .gitmodules; rm .gitmodules; git update-index --force-remove .gitmodules; @N@; G status -s; G diff
git commit -q --allow-empty -m i; @H@; G submodule status
git commit -q --allow-empty -m i; @H@; G submodule init; G submodule sync
