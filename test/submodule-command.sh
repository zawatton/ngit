#!/bin/sh
# Compare "submodule" (all but add and update) with Git: run each case with
# both programs at the same path and compare output, exit status,
# configuration, gitfiles, git directories and work tree files.
# Usage: submodule-command.sh [PATTERN]
set -u
ulimit -v 8388608
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(dirname -- "$here")
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=Test \
    GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=Test \
    GIT_COMMITTER_EMAIL=test@example.org GIT_AUTHOR_DATE='1700000000 +0900' \
    GIT_COMMITTER_DATE='1700000000 +0900' LC_ALL=C.UTF-8
umask 022

state() {
    find . -name .git | LC_ALL=C sort | while IFS= read -r entry; do
        if [ -f "$entry" ]; then printf '== gitfile %s\n' "$entry"; cat "$entry"
        else printf '== gitdir %s\n' "$entry"; fi
    done
    find . \( -name config -o -name .gitmodules \) -type f | LC_ALL=C sort |
        while IFS= read -r file; do printf '== %s\n' "$file"; cat "$file"; done
    find . -name HEAD -type f -path '*.git*' ! -path '*logs*' | LC_ALL=C sort |
        while IFS= read -r file; do printf '== %s\n' "$file"; cat "$file"; done
    find . -name .git -prune -o ! -path './up*' ! -path './*.git/*' -print | LC_ALL=C sort |
        while IFS= read -r file; do
            if [ -L "$file" ]; then printf 'link %s %s\n' "$file" "$(readlink "$file")"
            elif [ -d "$file" ]; then printf 'dir %s\n' "$file"
            else printf 'file %s %s\n' "$file" "$(cksum <"$file")"; fi
        done
    git -C super ls-files -s 2>&1
}

if [ "${1-}" = --case ]; then
    work=${2:?} number=${3:?}
    case "$work" in /*/ngit-submodule.*) ;; *) exit 99 ;; esac
    case "$number" in ''|*[!0-9]*) exit 99 ;; esac
    [ -f "$work/cases" ] || exit 99
    line=$(sed -n "${number}p" "$work/cases")
    base=$work/$number
    exec_path=$(git --exec-path)
    for side in git ngit; do
        mkdir -p "$base" || exit 99
        cp -a "$work/fixture/." "$work/$number/run" || exit 99
        if [ "$side" = git ]; then tool=git; else tool=$root/bin/ngit; fi
        (
            cd "$base/run/super" || exit 99
            G() { "$tool" "$@"; }
            # Copied files have new times.
            find . -name .git -prune -o -type f -exec touch -d 2020-01-01 {} +
            git update-index -q --refresh
            git submodule -q foreach --recursive 'git update-index -q --refresh'
            eval "$line"
            echo "status $?"
        ) >"$base/$side.out" 2>"$base/$side.err" </dev/null
        (cd "$base/run" && state) >"$base/$side.state" 2>&1
        mv "$base/run" "$base/$side.run" || exit 99
    done
    for kind in out err state; do
        for side in git ngit; do
            sed -e "s|$exec_path/git-submodule|git-submodule|g" \
                -e "s|$root/bin/git-submodule|git-submodule|g" \
                "$base/$side.$kind" >"$base/$side.$kind.n"
        done
        if ! cmp -s "$base/git.$kind.n" "$base/ngit.$kind.n"; then
            { printf 'FAIL %s: %s\n' "$kind" "$line"
              diff -a "$base/git.$kind.n" "$base/ngit.$kind.n" | head -n "${PLUMBING_LINES:-12}"
            } >>"$base/failed"
        fi
    done
    exit 0
fi

sh "$root/tools/build-elc.sh" || exit 1
temp_parent=$(CDPATH= cd -- "${TMPDIR:-/tmp}" && pwd -P) || exit 1
work=$(mktemp -d "$temp_parent/ngit-submodule.XXXXXX") || exit 1
trap 'rm -rf "${work:?}"' EXIT
fixture=$work/fixture
mkdir -p "$fixture" || exit 1
(
    set -e
    cd "$fixture"
    g() { git -c protocol.file.allow=always -c init.defaultBranch=main "$@"; }
    mk() {
        g init -q "$1"
        cd "$1"
        echo "$1" >file; g add .; g commit -qm "$1 one"
        echo two >>file; g commit -qam "$1 two"; g tag -a -m t v1
        echo three >>file; g commit -qam "$1 three"
        cd "$fixture"
    }
    mk up/leaf; mk up/mid; mk up/plain
    (cd up/mid && g submodule --quiet add ../leaf inner && g commit -qm 'add inner')
    g init -q super
    cd super
    mkdir dir; echo s >s; echo d >dir/d; g add .; g commit -qm base
    g submodule --quiet add ../up/plain sm1
    g submodule --quiet add ../up/mid dir/sm2
    g submodule --quiet add ../up/plain "a b'c"
    g submodule --quiet add ../up/plain 日本
    g submodule --quiet update --init --recursive
    g commit -qm subs
) >/dev/null || exit 1

# A submodule whose git directory is in its work tree, with a commit of its own.
old='rm sm1/.git; mv .git/modules/sm1 sm1/.git; git config -f sm1/.git/config --unset core.worktree'
old="$old; git -C sm1 commit -q --allow-empty -m unpushed"
inner='rm dir/sm2/inner/.git; mv .git/modules/dir/sm2/modules/inner dir/sm2/inner/.git'
inner="$inner; git config -f dir/sm2/inner/.git/config --unset core.worktree"
inner="$inner; git -C dir/sm2/inner commit -q --allow-empty -m unpushed"
back='git -C sm1 checkout -q HEAD~1'
new='(cd sm1 && git checkout -q HEAD~2 && echo b >b && git add b && git commit -qm "back one" -m body)'
cat >"$work/cases" <<CASES
G submodule -h
G submodule -q -h
G submodule --bogus
G submodule bogus
G submodule --
G submodule --cached init
G submodule -q --cached status nosuch
G submodule status --bogus
G submodule status -- --bogus
G submodule foreach --bogus
G submodule set-url -h
G submodule summary -n x
G submodule summary --summary-limit=
G submodule absorbgitdirs -h
G submodule absorbgitdirs --bogus
G submodule set-url a
G submodule set-branch -b x
G submodule set-branch sm1
G submodule set-branch -b x -d sm1
G submodule deinit
G submodule deinit --all sm1
G -C .git submodule status
G init -q ../empty && G -C ../empty submodule status && G -C ../empty submodule init && G -C ../empty submodule foreach true
G init -q --bare ../bare && G -C ../bare submodule status
GIT_DIR=\$PWD/.git G submodule status
G submodule
G submodule --cached
G submodule status --recursive
G -C dir submodule status --recursive
cd dir && G submodule status sm2 ../sm1
$back; G submodule status; G submodule status --cached; G submodule -q status
git -C sm1 tag -d v1 >/dev/null; G submodule status
rm -rf sm1/.git; G submodule status sm1; G submodule foreach true
git update-index --index-info <<E; G submodule status; G submodule summary; G submodule summary --files
git config -f .gitmodules --remove-section submodule.sm1; G submodule status; G submodule foreach true; G submodule init
git worktree add -q ../wt && G -C ../wt submodule status && G -C ../wt submodule init
git config --remove-section submodule.sm1; G submodule status; G submodule init; G submodule init; cat .git/config
git config --remove-section submodule.sm1; G -C dir submodule init ../sm1
git config --remove-section submodule.sm1; git config submodule.active dir/sm2; G submodule init; G submodule status
git config --remove-section submodule.sm1; git config -f .gitmodules submodule.sm1.update merge; G -q submodule init 2>/dev/null; G submodule -q init; G config submodule.sm1.update
git config --remove-section submodule.sm1; git config remote.origin.url host:a/b; G submodule init sm1; G config submodule.sm1.url
git config --remove-section submodule.sm1; git config -f .gitmodules submodule.sm1.url ../../../x; git config remote.origin.url rel; G submodule init sm1
git config --remove-section submodule.sm1; git config -f .gitmodules submodule.sm1.url plain/u; G submodule init sm1; G config submodule.sm1.url
git config -f .gitmodules --unset submodule.sm1.url; git config --remove-section submodule.sm1; G submodule init
git config remote.origin.url ../rem/super; G submodule sync --recursive
git config remote.origin.url ssh://h/a/b; G -C dir submodule sync --recursive
G submodule -q sync
git config --remove-section submodule.sm1; G submodule sync sm1
G submodule set-url sm1 ../new/url
G -C dir submodule set-url dir/sm2 ../x
G submodule set-url nosuch u
G submodule -q set-url "a b'c" ../日本
mv .gitmodules ../gm; ln -s ../gm .gitmodules; G submodule set-url sm1 ../z
rm .gitmodules; G submodule set-url sm1 ../z
G submodule set-branch -b dev sm1; G submodule set-branch --default sm1; G submodule set-branch -d sm1
G submodule foreach 'echo "n=\$name sm=\$sm_path d=\$displaypath s=\$sha1 t=\$toplevel p=\$path \$PWD"'
G -C dir submodule foreach --recursive 'echo \$name \$sm_path \$displaypath'
G submodule foreach echo '\$name' 'a b'
G submodule foreach pwd
G submodule foreach nosuchcommand x
G submodule foreach 'exit 3'
G submodule foreach --recursive 'test \$name != inner'
G submodule -q foreach 'echo \$GIT_PROTOCOL_FROM_USER [\$GIT_DIR] [\$GIT_WORK_TREE]'
printf 'l1\nl2\n' | G submodule foreach 'read x; echo got \$x'
G submodule foreach
G submodule absorbgitdirs
$old; G submodule absorbgitdirs; git -C sm1 log --oneline
$inner; G -C dir submodule absorbgitdirs; git -C dir/sm2/inner log --oneline
$old; mkdir -p .git/modules/sm1; echo x >.git/modules/sm1/keep; G submodule absorbgitdirs sm1; git -C sm1 log --oneline
$old; git -C sm1 worktree add -q ../../other; G submodule absorbgitdirs sm1
$old; git config -f .gitmodules --remove-section submodule.sm1; G submodule absorbgitdirs sm1
echo 'gitdir: /nonexistent' >sm1/.git; G submodule absorbgitdirs sm1
G submodule deinit sm1; cat .git/config; G submodule deinit sm1; G submodule status
G submodule -q deinit sm1
G -C dir submodule deinit sm2
G submodule deinit --all
echo u >sm1/untracked; G submodule deinit sm1; cat sm1/untracked
echo u >sm1/untracked; G submodule deinit -f sm1
echo m >>sm1/file; G submodule deinit sm1; cat sm1/file
$back; G submodule deinit sm1
$back; git add sm1; G submodule deinit sm1
$back; git add sm1; git -C sm1 checkout -q HEAD~1; G submodule deinit sm1
echo '*.ig' >.git/modules/sm1/info/exclude; echo i >sm1/x.ig; G submodule deinit sm1
touch dir/sm2/inner/untracked; G submodule deinit dir/sm2
echo m >>dir/sm2/inner/file; G submodule deinit dir/sm2; cat dir/sm2/inner/file
$old; G submodule deinit sm1; git -C .git/modules/sm1 log --oneline HEAD
$old; echo u >sm1/untracked; G submodule deinit sm1; cat sm1/untracked; git -C sm1 log --oneline
$inner; G submodule deinit dir/sm2; git -C .git/modules/dir/sm2/modules/inner log --oneline HEAD
rm -rf sm1; G submodule deinit sm1
rm -r sm1; echo z >sm1; G submodule deinit -f sm1
rm sm1/.git; echo mine >sm1/file; G submodule deinit sm1; cat sm1/file
mv sm1 ../moved; ln -s ../moved sm1; G submodule status; G submodule deinit -f sm1; cat ../moved/file
mv sm1 ../moved; ln -s ../moved sm1; G submodule sync; G submodule foreach true; G submodule absorbgitdirs
mv dir ../md; ln -s ../md dir; G submodule status; G submodule deinit -f dir/sm2; cat ../md/sm2/file
$new; G submodule summary
$new; G -C dir submodule summary -n 1
$new; G submodule summary --cached; G submodule summary --files; git add sm1; G submodule summary --cached
$new; G submodule summary --summary-limit=2 HEAD~1; G submodule summary --summary-limit 0
$new; G submodule summary HEAD sm1; G submodule summary -- nosuch
git rm -q sm1; G submodule summary; G submodule summary --cached
git rm -q --cached sm1; rm -rf sm1; echo blob >sm1; git add sm1; G submodule summary
git update-index --cacheinfo 160000,1111111111111111111111111111111111111111,sm1; G submodule summary --cached; G submodule summary
$back; G submodule summary --for-status; G submodule summary --cached --files
git worktree add -q ../wt && git -C ../wt -c protocol.file.allow=always submodule -q update --init && G -C ../wt submodule status && G -C ../wt submodule deinit sm1 && G -C ../wt submodule status
git worktree add -q ../wt && git -C ../wt -c protocol.file.allow=always submodule -q update --init && rm ../wt/sm1/.git && mv .git/worktrees/wt/modules/sm1 ../wt/sm1/.git && git config -f ../wt/sm1/.git/config --unset core.worktree && G -C ../wt submodule absorbgitdirs && cat ../wt/sm1/.git ../wt/.git
G -C dir submodule summary -- ../sm1; G submodule summary HEAD~1 dir
G init -q ../unborn && cd ../unborn && git update-index --add --cacheinfo 160000,\$(git -C ../super/sm1 rev-parse HEAD),mod && G submodule status; G submodule summary; G submodule summary --cached
git -C sm1 merge -q --no-ff -m merged HEAD~0 2>/dev/null; (cd sm1 && git checkout -q -b side HEAD~1 && git commit -q --allow-empty -m side && git checkout -q main && git merge -q -m 'merge side' side) ; G submodule summary; G submodule summary -n 1
git config -f .gitmodules submodule.a/../../b.path sm1; G submodule status
git config -f .gitmodules submodule.sm1.url -- -oops; git config --remove-section submodule.sm1; G submodule init sm1; G submodule sync sm1; cat .git/config
git config -f .gitmodules submodule.sm1.path -- -oops; G submodule status
git config -f .gitmodules submodule.sm1.update '!touch pwn'; git config --remove-section submodule.sm1; G submodule init sm1; ls
$old; git config -f .gitmodules submodule.sm1.path gone; git config -f .gitmodules submodule.dir/sm2/inside.path sm1; G submodule absorbgitdirs sm1; git -C sm1 log --oneline
git config advice.rmHints false; echo m >>sm1/file; G submodule deinit sm1
G submodule status 'dir/*' :/ && G submodule init ':(exclude)sm1' && G submodule sync sm1 nosuch
$back; git config -f .gitmodules submodule.sm1.ignore all; G submodule summary --for-status; G submodule summary; git config submodule.sm1.ignore none; G submodule summary --for-status
git config submodule.sm1.ignore all; git rm -q --cached sm1; G submodule summary --for-status --cached
CASES
# The unmerged case needs three index entries for one gitlink.
awk -v info="$(cd "$fixture/super" && a=$(git -C sm1 rev-parse HEAD) && b=$(git -C sm1 rev-parse HEAD~1) &&
    c=$(git -C sm1 rev-parse HEAD~2) &&
    printf '0 %040d\tsm1\\n160000 %s 1\tsm1\\n160000 %s 2\tsm1\\n160000 %s 3\tsm1' 0 "$c" "$b" "$a")" '
    /^git update-index --index-info/ { print; n = split(info, l, /\\n/); for (i = 1; i <= n; i++) print l[i]; print "E"; next }
    { print }' "$work/cases" >"$work/cases.all" || exit 1
# A case is one line; a here-document is written with printf instead.
awk '/<<E; / { split($0, p, /<<E; /); rest = p[2]; text = "";
        while ((getline l) > 0 && l != "E") { gsub(/\t/, "\\t", l); text = text l "\\n" }
        print "printf \047" text "\047 | git update-index --index-info; " rest; next }
    { print }' "$work/cases.all" >"$work/cases"

count=$(wc -l <"$work/cases")
selected=
i=0
while [ "$i" -lt "$count" ]; do
    i=$((i + 1))
    sed -n "${i}p" "$work/cases" | grep -q -- "${1-}" && selected="$selected $i"
done
printf '%s\n' $selected | xargs -P 2 -I @N@ sh "$here/submodule-command.sh" --case "$work" @N@ || exit 1
failed=0 total=0
for number in $selected; do
    total=$((total + 1))
    [ -f "$work/$number/ngit.state" ] || { mkdir -p "$work/$number"; echo "FAIL not run: case $number" >"$work/$number/failed"; }
    [ -f "$work/$number/failed" ] || continue
    failed=$((failed + 1))
    cat "$work/$number/failed"
done
# "deinit -f" keeps the git directory of a nested submodule, where Git
# deletes it together with its commits.
keep=$work/keep
cp -a "$fixture/." "$keep" || exit 1
total=$((total + 1))
if ! (cd "$keep/super" && eval "$inner" && "$root/bin/ngit" submodule deinit -f dir/sm2 >/dev/null 2>&1 &&
      GIT_WORK_TREE=. git --git-dir=.git/modules/dir/sm2/modules/inner log -1 --format=%s HEAD | grep -qx unpushed); then
    echo "FAIL: deinit -f lost a nested git directory"
    failed=$((failed + 1))
fi
echo "submodule-command: $((total - failed)) passed, $failed failed"
[ "$failed" -eq 0 ]
