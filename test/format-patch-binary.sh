#!/bin/sh
# format-patch binary bodies must match git byte for byte: each direction
# is a deflated diff-delta.c delta when that is smaller than the deflated
# literal.  The versions below reach the parts of the delta port that
# change its output: crowded hash buckets culled to 64 entries, runs of
# identical blocks (the lowest is kept), 4096-byte "good enough" matches,
# copies over 64 KiB and far offsets, inserts of 127 bytes, empty sides,
# and the size limit, which git checks only after each iteration.
# ngit am must apply the deltas back to the same trees.
# Usage: sh test/format-patch-binary.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
mkdir "$out/v"
python3 - "$out/v" <<'PY' || exit 1
import os, random, sys
random.seed(7)
def rnd(n): return bytes(random.getrandbits(8) for _ in range(n))
vers = []
cur = rnd(3000) + b'\0'; vers.append(cur)
def put(b):
    global cur
    cur = bytes(b); vers.append(cur)
for k in range(3):
    b = bytearray(cur)
    for _ in range(3):
        p = random.randrange(len(b)); b[p] ^= 0x5a
    put(b)
    p = random.randrange(len(b)); put(b[:p] + rnd(300) + b[p:])
    p = random.randrange(len(b)); put(b[:p] + b[p + 200:])
    put(rnd(2000) + b'\0')                  # unrelated: the literal wins
# Crowded buckets with unique tails: culling decides the best match.
unit = rnd(48)
parts = [unit * 3 + rnd(16) for _ in range(300)]
base = b''.join(parts); put(base)
off = sum(len(x) for x in parts[:200])
put(rnd(40) + base[off:off + 600] + rnd(40) + base[off - 2000:off - 1400])
# Long runs of identical blocks: the lowest offset is kept.
base = rnd(500) + bytes(4000) + rnd(500); put(base)
put(rnd(30) + bytes(2500) + rnd(30) + base[-300:])
# A 4096-byte match is good enough, though a later entry matches longer.
r = rnd(5000); c = rnd(3000)
put(r + rnd(56) + r + c)                     # both copies 16-byte aligned
put(r + c + rnd(20))
# Large: copies split at 64 KiB, offsets past 16 bits, 4096-byte matches.
big = rnd(200000); put(big)
put(big[:70000] + b'\1' + big[70001:] + rnd(9))
put(big[150000:] + big[:150000])
put(b'')                                    # binary to empty, and back
put(rnd(10) + b'\0')
# A target that deflates to a few bytes: the size limit is not tested
# before the first copy, whose backward extension drops the opening insert.
put(bytes(4000)); put(bytes(1000)); put(bytes(4000))
for i, v in enumerate(vers):
    open(os.path.join(sys.argv[1], 'v%02d' % i), 'wb').write(v)
PY
git init -q -b main "$out/r" && cd "$out/r" || exit 1
for f in "$out"/v/v*; do
  cp "$f" bin.dat && git add bin.dat && git commit -qm "${f##*/}" || exit 1
done
n=$(($(git rev-list --count HEAD) - 1))
fail=0
git format-patch --stdout -$n > "$out/git.patch" || exit 1
ulimit -v 8388608
"$ngit" format-patch --stdout -$n > "$out/ngit.patch" || fail=1
deltas=$(grep -c '^delta ' "$out/git.patch")
literals=$(grep -c '^literal ' "$out/git.patch")
if [ "$deltas" -lt 20 ] || [ "$literals" -lt 10 ]; then
  echo "FAIL: fixture drifted: $deltas deltas, $literals literals"; fail=1
fi
if cmp -s "$out/git.patch" "$out/ngit.patch"; then
  echo "ok format-patch binary ($deltas deltas, $literals literals)"
else
  echo "FAIL format-patch binary"; diff "$out/git.patch" "$out/ngit.patch" | head -20
  fail=1
fi
git clone -q "$out/r" "$out/am" && cd "$out/am" || exit 1
git reset -q --hard "HEAD~$n"
if "$ngit" am "$out/ngit.patch" >/dev/null 2>"$out/am.err" &&
   [ "$(git rev-parse 'HEAD^{tree}')" = "$(git -C "$out/r" rev-parse 'HEAD^{tree}')" ]; then
  echo "ok am applies the deltas"
else
  echo "FAIL am round trip"; tail -5 "$out/am.err"; fail=1
fi
[ $fail = 0 ] && echo PASS
exit $fail
