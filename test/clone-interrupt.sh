#!/bin/sh
# An interrupted clone removes what it created and nothing else.
set -eu
ulimit -v 8388608
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
sh "$root/tools/build-elc.sh"
work=$(mktemp -d)
trap 'rm -rf "${work:?}"' EXIT
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=Test \
    GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org
cd "$work"
git init -q -b main src
echo one >src/f; git -C src add .; git -C src commit -qm one
# The service blocks after the clone has made its directories.
printf '#!/bin/sh\necho $$ >"%s/ready"\nexec sleep 20\n' "$work" >stall; chmod 755 stall
# The checkout blocks on an attributes file that never ends.
mkfifo attributes
passed=0 failed=0
result() {
    if [ "$2" = "$3" ]; then passed=$((passed + 1))
    else failed=$((failed + 1)); printf 'FAIL %s\n  expected %s\n  actual   %s\n' "$1" "$2" "$3"; fi
}
# interrupt SIGNAL ARGS...: clone, send SIGNAL once a helper runs, show what is left.
interrupt() {
    signal=$1; shift
    rm -f ready
    env --default-signal=INT "$root/bin/ngit" clone -q "$@" 2>err &
    pid=$!
    tries=0
    while [ ! -s ready ] && [ $tries -lt 200 ]; do sleep 0.05; tries=$((tries + 1)); done
    [ -s ready ] || echo "helper did not start"
    kill -"$signal" $pid
    status=0; wait $pid || status=$?
    kill -0 "$(cat ready)" 2>/dev/null && echo "helper still runs"
    echo "$status" $(find . -mindepth 1 -maxdepth 2 ! -path './src*' ! -name ready ! -name err \
        ! -name stall ! -name attributes | LC_ALL=C sort)
}
for signal in "TERM 143" "INT 130" "HUP 129"; do
    code=${signal#* } signal=${signal% *}
    result "$signal new" "$code" "$(interrupt "$signal" -u "$work/stall" "file://$work/src" new)"
    result "$signal bare" "$code" "$(interrupt "$signal" --bare -u "$work/stall" "file://$work/src" new)"
done
mkdir empty
result "existing directory" "143 ./empty" "$(interrupt TERM -u "$work/stall" "file://$work/src" empty)"
result "separate git directory" "143 ./empty" \
    "$(interrupt TERM --separate-git-dir=store -u "$work/stall" "file://$work/src" new)"
result "separate existing" "143 ./empty" \
    "$(interrupt TERM --separate-git-dir=empty -u "$work/stall" "file://$work/src" "sp ace 日本")"
result "work tree" "143 ./empty" \
    "$(GIT_WORK_TREE=wt interrupt TERM -u "$work/stall" "file://$work/src" new)"
rmdir empty
mkdir keep; echo x >keep/x
status=0; "$root/bin/ngit" clone -q src keep 2>/dev/null || status=$?
result "occupied directory" "128 x" "$status $(ls keep)"
rm keep/x; rmdir keep
sh -c 'exec 3>attributes; echo $$ >ready.new; mv ready.new ready; exec sleep 20' &
writer=$!
result "checkout" "143 helper still runs ./new ./new/.git" \
    "$(interrupt TERM -c "core.attributesFile=$work/attributes" src new | tr '\n' ' ' |
       sed 's/^\(helper still runs\) 143/143 \1/; s/ $//')"
kill $writer
result "checkout message" "warning: Clone succeeded, but checkout failed." "$(grep '^warning: Clone' err)"
result "checkout repository" "one" "$(git -C new log --format=%s)"
echo "clone-interrupt: $passed passed, $failed failed"
[ "$failed" -eq 0 ]
