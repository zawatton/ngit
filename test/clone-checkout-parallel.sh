#!/bin/sh
# Initial checkout of "clone": Git, serial ngit and parallel ngit at one path.
# NGIT_CHECKOUT_WORKERS forces the number of workers (1 means serial).
# Usage: sh test/clone-checkout-parallel.sh
set -u
ulimit -v 8388608
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
ngit=$(dirname -- "$here")/bin/ngit
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null LC_ALL=C.UTF-8 \
    GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.org \
    GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org \
    GIT_AUTHOR_DATE='1700000000 +0900' GIT_COMMITTER_DATE='1700000000 +0900'
umask 022
work=$(mktemp -d "${TMPDIR:-/tmp}/ngit-clonepar.XXXXXX") || exit 99
pass=0 fail=0
ok() { pass=$((pass + 1)); }
bad() { fail=$((fail + 1)); printf 'FAIL %s\n' "$*"; }

cat >"$work/state.py" <<'EOF'
# Print the work tree and the index without its stat times and inode numbers.
import hashlib, os, struct, sys
top = sys.argv[1]
for base, dirs, files in os.walk(top):
    if '.git' in dirs:
        dirs.remove('.git')
    dirs.sort()
    for name in sorted(files + dirs):
        path = os.path.join(base, name)
        st = os.lstat(path)
        data = (os.readlink(path).encode() if os.path.islink(path)
                else open(path, 'rb').read() if os.path.isfile(path) else b'')
        print(os.path.relpath(path, top), oct(st.st_mode), hashlib.sha1(data).hexdigest())
index = os.path.join(top, '.git', 'index')
print('lock', os.path.exists(index + '.lock'))
if os.path.exists(index):
    raw = open(index, 'rb').read()
    count, at, out = struct.unpack('>I', raw[8:12])[0], 12, [raw[:12]]
    for _ in range(count):
        end = raw.index(b'\0', at + 62)
        size = (end - at + 8) // 8 * 8
        entry = raw[at:at + size]
        out.append(entry[24:28] + entry[36:])
        at += size
    out.append(raw[at:-20])
    print('index', hashlib.sha1(b''.join(out)).hexdigest())
EOF

# run SIDE SOURCE: clone into the one path, then keep the result under SIDE.
run() {
    side=$1 source=$2
    (
        case $side in
            git) tool=git ;;
            serial) tool=$ngit; export NGIT_CHECKOUT_WORKERS=1 ;;
            parallel) tool=$ngit; export NGIT_CHECKOUT_WORKERS=4 ;;
            auto) tool=$ngit ;;
        esac
        cd "$work" || exit 99
        ${LIMIT:-:}
        "$tool" clone -q "$source" dest </dev/null >"$work/$side.out" 2>"$work/$side.err"
        echo "status $?" >>"$work/$side.out"
    ) 2>/dev/null
    if [ -d "$work/dest" ]; then
        python3 -I "$work/state.py" "$work/dest" >"$work/$side.state" 2>&1
        git -C "$work/dest" ls-files -s >"$work/$side.files" 2>&1
        mv "$work/dest" "$work/kept.$side.$pass.$fail"
    else
        echo none >"$work/$side.state"
        : >"$work/$side.files"
    fi
}

# same NAME A B KIND...
same() {
    name=$1 a=$2 b=$3
    shift 3
    for kind; do
        if cmp -s "$work/$a.$kind" "$work/$b.$kind"; then ok; else
            bad "$name: $a and $b differ in $kind"
            diff -a "$work/$a.$kind" "$work/$b.$kind" | head -n 8
        fi
    done
}

# Git, serial and parallel agree.
all() {
    run git "$2"; run serial "$2"; run parallel "$2"
    same "$1" serial parallel out err state files
    same "$1" git parallel out err files
    # The index differs from Git's only in extensions; compare the tree itself.
    grep -v '^index ' "$work/git.state" >"$work/git.tree"
    grep -v '^index ' "$work/parallel.state" >"$work/parallel.tree"
    same "$1" git parallel tree
}

# Serial and parallel agree; the parallel attempt cannot succeed.
fallback() {
    run serial "$2"; run parallel "$2"
    same "$1" serial parallel out err state files
}

commit() { git -C "$1" add -A && git -C "$1" commit -qm x; }

repo() { git init -q "$work/$1" || exit 99; }

fill() { # REPO COUNT
    i=0
    while [ $i -lt "$2" ]; do
        d="$work/$1/dir$((i % 7))/sub$((i % 3))"
        [ -d "$d" ] || mkdir -p "$d"
        printf 'file %s\nsecond line\n' $i >"$d/f$i.txt"
        i=$((i + 1))
    done
}

repo big
fill big 600
big=$work/big
printf '*.crlf text eol=crlf\n*.id ident\n*.u16 working-tree-encoding=UTF-16\n' >"$big/.gitattributes"
printf 'a\nb\n' >"$big/x.crlf"
printf '$Id$\n' >"$big/x.id"
printf '\377\376a\0\n\0' >"$big/x.u16"
printf '#!/bin/sh\n' >"$big/run.sh" && chmod +x "$big/run.sh"
: >"$big/empty"
mkdir "$big/dir with space" "$big/日本語"
echo s >"$big/dir with space/a \"quoted\" name"
echo j >"$big/日本語/ファイル"
ln -s run.sh "$big/link"
ln -s nowhere/at/all "$big/dir0/dangling"
awk 'BEGIN { for (i = 0; i < 40000; i++) print "large line " i }' >"$big/large"
commit "$big"
all big "$big"
all big-file-url "file://$big"

repo small
fill small 5
commit "$work/small"
all small "$work/small"

# The automatic choice forks for a large tree only.
forks() { # SOURCE
    strace -f -e trace=fork -o "$work/strace" "$ngit" clone -q "$1" "$work/forks" </dev/null 2>/dev/null
    grep -c 'fork(' "$work/strace"
    mv "$work/forks" "$work/kept.forks.$pass.$fail"
}
serial_forks=$(NGIT_CHECKOUT_WORKERS=1 forks "$big")
[ "$(NGIT_CHECKOUT_WORKERS=4 forks "$big")" -eq $((serial_forks + 4)) ] && ok || bad 'forced parallel path did not run'
[ "$(forks "$big")" -gt "$serial_forks" ] && ok || bad 'large tree did not use workers'
[ "$(forks "$work/small")" -eq "$serial_forks" ] && ok || bad 'small tree forked'
run auto "$big"; run serial "$big"
same auto serial auto out err state files

# A filter in the configuration alone keeps workers; one that applies does not.
printf '[filter "up"]\n\tsmudge = tr a-z A-Z\n\tclean = cat\n' >"$work/filter.config"
GIT_CONFIG_GLOBAL=$work/filter.config
[ "$(forks "$big")" -gt "$serial_forks" ] && ok || bad 'unused filter stopped the workers'
repo filtered
fill filtered 300
echo '*.txt filter=up' >"$work/filtered/.gitattributes"
commit "$work/filtered"
all filtered "$work/filtered"
GIT_CONFIG_GLOBAL=/dev/null

# Failures inside a worker: the serial messages and files.
repo missing
fill missing 300
commit "$work/missing"
oid=$(git -C "$work/missing" rev-parse 'HEAD:dir3/sub0/f3.txt')
object=$work/missing/.git/objects/$(echo "$oid" | cut -c1-2)/$(echo "$oid" | cut -c3-)
mv "$object" "$work/kept.object"
fallback missing-blob "$work/missing"
printf 'garbage' >"$object"
fallback corrupt-blob "$work/missing"

repo long
fill long 300
blob=$(echo x | git -C "$work/long" hash-object -w --stdin)
name=$(printf '%0300d' 0)
git -C "$work/long" add -A
git -C "$work/long" update-index --add --cacheinfo "100644,$blob,dir2/$name"
git -C "$work/long" commit -qm x
fallback long-name "$work/long"

repo encoding
fill encoding 300
printf 'x\n' >"$work/encoding/bad.enc"
commit "$work/encoding"
echo '*.enc working-tree-encoding=no-such-encoding' >"$work/encoding/.gitattributes"
git -C "$work/encoding" -c core.attributesfile=/dev/null add .gitattributes
git -C "$work/encoding" commit -qm attr
fallback encoding "$work/encoding"

LIMIT='ulimit -f 100'
fallback file-size-limit "$big"
LIMIT=

# Hostile trees must not write outside the work tree.
mkdir "$work/outside"
repo evil
e=$work/evil
blob=$(echo payload | git -C "$e" hash-object -w --stdin)
link=$(printf '%s' "$work/outside" | git -C "$e" hash-object -w --stdin)
sub=$(printf '100644 blob %s\tb\n' "$blob" | git -C "$e" mktree)
many=$(i=0; while [ $i -lt 300 ]; do printf '100644 blob %s\tm%03d\n' "$blob" $i; i=$((i + 1)); done | git -C "$e" mktree)
hostile() { # NAME TREE-LINES
    tree=$(printf "$2" | git -C "$e" mktree) || exit 99
    git -C "$e" update-ref HEAD "$(git -C "$e" commit-tree -m x "$tree")"
    fallback "$1" "$e"
    [ -z "$(ls -A "$work/outside")" ] && ok || bad "$1: wrote outside the work tree"
}
hostile link-and-directory "120000 blob $link\ta\n040000 tree $sub\ta\n040000 tree $many\tz\n"
hostile link-and-other-case "120000 blob $link\tA\n040000 tree $sub\ta\n040000 tree $many\tz\n"
hostile dot-git "040000 tree $sub\t.GIT\n040000 tree $many\tz\n"
hostile dot-dot "040000 tree $sub\t..\n040000 tree $many\tz\n"
hostile gitlink "160000 commit $(git -C "$work/small" rev-parse HEAD)\tsm\n040000 tree $many\tz\n"

# Interruption: the clone stays, with Git's warning, and no process is left.
cat >"$work/interrupt.py" <<'EOF'
import os, signal, subprocess, sys, time
tool, source, dest, number = sys.argv[1:]
child = subprocess.Popen([tool, 'clone', '-q', source, dest], stdin=subprocess.DEVNULL,
                         stderr=subprocess.PIPE, start_new_session=True)
while child.poll() is None and not os.path.exists(os.path.join(dest, 'dir0/sub0/f0.txt')):
    time.sleep(0.001)
sent = child.poll() is None
if sent:
    child.send_signal(int(number))
err = child.communicate(timeout=60)[1]
time.sleep(0.3)
left = []
for pid in os.listdir('/proc'):
    if pid.isdigit():
        try:
            if os.fsencode(dest) in open('/proc/%s/cmdline' % pid, 'rb').read():
                left.append(int(pid))
        except OSError:
            pass
left = [p for p in left if p != os.getpid()]
print('sent', sent)
print('status', child.returncode)
print('git directory', os.path.isdir(os.path.join(dest, '.git')))
print('processes left', len(left))
sys.stdout.write(err.decode(errors='replace'))
EOF
repo slow
fill slow 6000
commit "$work/slow"
for signal in 2 15; do
    for side in git parallel; do
        tool=git
        [ $side = git ] || tool=$ngit
        NGIT_CHECKOUT_WORKERS=4 python3 -I "$work/interrupt.py" "$tool" "file://$work/slow" \
            "$work/int" $signal >"$work/$side.signal" 2>&1
        [ -d "$work/int" ] && mv "$work/int" "$work/kept.int.$side.$signal"
    done
    # Git dies of the signal; ngit exits with 128 plus its number.
    grep -v '^status' "$work/git.signal" >"$work/git.stop"
    grep -v '^status' "$work/parallel.signal" >"$work/parallel.stop"
    same "signal $signal" git parallel stop
    NGIT_CHECKOUT_WORKERS=1 python3 -I "$work/interrupt.py" "$ngit" "file://$work/slow" \
        "$work/int" $signal >"$work/serial.signal" 2>&1
    [ -d "$work/int" ] && mv "$work/int" "$work/kept.int.serial.$signal"
    same "signal $signal" serial parallel signal
done

printf 'clone-checkout-parallel: %s passed, %s failed (%s)\n' "$pass" "$fail" "$work"
[ "$fail" -eq 0 ]
