#!/bin/sh
set -eu
ulimit -v 8388608
if [ "${1-}" != --affinity ]; then
    exec taskset -c 0-7,16-23 sh "$0" --affinity
fi
root=$(cd "$(dirname "$0")/.." && pwd)
git=$(command -v git)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/bin"
for tool in dirname python3; do
    ln -s "$(command -v "$tool")" "$tmp/bin/$tool"
done
ngit() { PATH="$tmp/bin" "$root/bin/ngit" "$@"; }
export NGIT_TEST_PROGRAM="$root/bin/ngit" NGIT_TEST_PATH="$tmp/bin"
cat >"$tmp/serve" <<'EOF'
#!/bin/sh
PATH="$NGIT_TEST_PATH" exec "$NGIT_TEST_PROGRAM" "$@"
EOF
chmod +x "$tmp/serve"
"$git" init -q -b main "$tmp/source"
"$git" -C "$tmp/source" config user.name Smoke
"$git" -C "$tmp/source" config user.email smoke@example.test
printf 'payload\n' >"$tmp/source/payload"
"$git" -C "$tmp/source" add payload
"$git" -C "$tmp/source" commit -qm one
oid=$("$git" -C "$tmp/source" rev-parse HEAD:payload)
fanout=$(printf '%s' "$oid" | cut -c1-2)
suffix=$(printf '%s' "$oid" | cut -c3-)
object=".git/objects/$fanout/$suffix"
ngit clone -q --local "$tmp/source" "$tmp/linked"
ngit clone -q --no-hardlinks "$tmp/source" "$tmp/copied"
test "$tmp/source/$object" -ef "$tmp/linked/$object"
test ! "$tmp/source/$object" -ef "$tmp/copied/$object"
cmp "$tmp/source/$object" "$tmp/copied/$object"
"$git" -C "$tmp/linked" fsck --strict
"$git" -C "$tmp/copied" fsck --strict
for protocol in 0 2; do
    "$git" -c protocol.version="$protocol" ls-remote "$tmp/source" >"$tmp/expected"
    ngit -c protocol.version="$protocol" ls-remote "file://$tmp/source" >"$tmp/actual"
    cmp "$tmp/expected" "$tmp/actual"
    "$git" -c protocol.version="$protocol" clone -q --no-local \
        -u "$tmp/serve upload-pack" "$tmp/source" "$tmp/git-$protocol"
    ngit -c protocol.version="$protocol" clone -q --no-local \
        "file://$tmp/source" "$tmp/ngit-$protocol"
done
"$git" -C "$tmp/source" config uploadpack.allowFilter true
for filter in blob:none blob:limit=1 tree:0; do
    "$git" -c protocol.version=2 clone -q --no-local --no-checkout --filter="$filter" \
        -u "$tmp/serve upload-pack" "$tmp/source" "$tmp/filter-$filter"
    "$git" -C "$tmp/filter-$filter" fsck --strict
    "$git" -C "$tmp/filter-$filter" rev-list --objects --missing=print HEAD | grep -q '^?'
done
"$git" -C "$tmp/source" commit --allow-empty -qm two
head=$("$git" -C "$tmp/source" rev-parse HEAD)
for protocol in 0 2; do
    "$git" -C "$tmp/git-$protocol" -c protocol.version="$protocol" fetch -q \
        --upload-pack="$tmp/serve upload-pack" origin
    ngit -C "$tmp/ngit-$protocol" -c protocol.version="$protocol" fetch -q origin
    for client in git ngit; do
        dir="$tmp/$client-$protocol"
        test "$("$git" -C "$dir" rev-parse refs/remotes/origin/main)" = "$head"
        "$git" -C "$dir" fsck --strict
    done
done

for protocol in 0 2; do
    for client in git ngit; do
        remote="$tmp/receive-$client-$protocol"
        "$git" init -q --bare "$remote"
        "$git" -C "$remote" config receive.advertisePushOptions true
        if [ "$client" = git ]; then
            "$git" -C "$tmp/source" -c protocol.version="$protocol" push -q --atomic -o smoke=1 \
                --receive-pack="$tmp/serve receive-pack" "$remote" HEAD:refs/heads/main HEAD:refs/heads/topic
        else
            ngit -C "$tmp/source" -c protocol.version="$protocol" push -q --atomic -o smoke=1 \
                "file://$remote" HEAD:refs/heads/main HEAD:refs/heads/topic
        fi
        test "$("$git" -C "$remote" rev-parse refs/heads/main)" = "$head"
        test "$("$git" -C "$remote" rev-parse refs/heads/topic)" = "$head"
        ngit -C "$tmp/source" push -q "$remote" :refs/heads/topic
        test -z "$("$git" -C "$remote" for-each-ref refs/heads/topic)"
        "$git" -C "$remote" fsck --strict
    done
done
for protocol in 0 2; do
    dest="$tmp/shallow-ngit-$protocol"
    ngit -c protocol.version="$protocol" clone -q --depth=1 "file://$tmp/source" "$dest"
    test "$("$git" -C "$dest" rev-list --count HEAD)" = 1
    "$git" -C "$dest" fsck --strict
    ngit -C "$dest" -c protocol.version="$protocol" fetch -q --unshallow
    test "$("$git" -C "$dest" rev-list --count HEAD)" = 2
    test ! -e "$dest/.git/shallow"
    "$git" -C "$dest" fsck --strict
    dest="$tmp/shallow-git-$protocol"
    "$git" -c protocol.version="$protocol" clone -q --depth=1 \
        -u "$tmp/serve upload-pack" "file://$tmp/source" "$dest"
    test "$("$git" -C "$dest" rev-list --count HEAD)" = 1
    "$git" -C "$dest" fsck --strict
done
ngit clone -q --shared "$tmp/source" "$tmp/shared"
ngit clone -q --reference="$tmp/shared" --dissociate "file://$tmp/source" "$tmp/dissociated"
test -s "$tmp/shared/.git/objects/info/alternates"
test ! -e "$tmp/dissociated/.git/objects/info/alternates"
"$git" -C "$tmp/shared" fsck --strict
"$git" -C "$tmp/dissociated" fsck --strict
git_exec=$("$git" --exec-path)
ngit clone -q --no-local --upload-pack="$git_exec/git-upload-pack" "$tmp/source" "$tmp/external"
"$git" init -q --bare "$tmp/external-receive"
ngit -C "$tmp/external" push -q --receive-pack="$git_exec/git-receive-pack" \
    "$tmp/external-receive" HEAD:refs/heads/main
test "$("$git" -C "$tmp/external-receive" rev-parse refs/heads/main)" = "$head"
NGIT_TEST_LISP="$root/lisp" "${NGIT_NELISP:-nelisp}" --batch -Q -l "$root/test/receive-connectivity.el"
python3 "$root/test/receive-connectivity-packs.py" "$git" "$root" "$tmp"
python3 "$root/test/receive-read-count.py" "$git" "$root" "$tmp"
python3 "$root/test/local-transport-kills.py" "$root/bin/ngit" "$git" "$tmp"
