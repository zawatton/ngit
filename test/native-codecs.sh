#!/bin/sh
# Compare the raw codec kernels with Python's hashlib and zlib.
set -eu
ulimit -v 8388608
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
: "${NGIT_NELISP:=nelisp}"
export NGIT_NELISP
if [ "${1:-}" != --restricted ]; then
    exec taskset -c 4-7,20-23 sh "$root/test/native-codecs.sh" --restricted "$@"
fi
shift
unset NGIT_NATIVE_CODECS NGIT_TEST_MISSING_LIBZ NGIT_TEST_MISSING_GNUTLS
mode=${1:-libraries}
case $mode in
    libraries) ;;
    forced) export NGIT_NATIVE_CODECS=1 ;;
    missing) export NGIT_TEST_MISSING_LIBZ=1 NGIT_TEST_MISSING_GNUTLS=1 ;;
    missing-libz) export NGIT_TEST_MISSING_LIBZ=1 ;;
    missing-gnutls) export NGIT_TEST_MISSING_GNUTLS=1 ;;
    *) echo "usage: $0 [libraries|forced|missing|missing-libz|missing-gnutls]" >&2; exit 2 ;;
esac
export NGIT_CODEC_TEST_MODE="$mode"
work=$(mktemp -d "${TMPDIR:-/tmp}/ngit-native-codecs.XXXXXX")
trap 'rm -rf "$work"' EXIT
export NGIT_CODEC_FIXTURES="$work"
sh tools/build-native-codecs.sh
sh tools/build-elc.sh
python3 - <<'PY'
import base64
import hashlib
import os
import random
import zlib
from pathlib import Path

root = Path(os.environ["NGIT_CODEC_FIXTURES"])
rng = random.Random(120473)

def quoted(data):
    return '"' + base64.b64encode(data).decode("ascii") + '"'

def inflate_case(encoded, raw, cap, out):
    process = zlib.decompressobj(-15 if raw else 15)
    try:
        data = process.decompress(encoded, cap or 1)
        okay = process.eof and len(data) <= cap
    except zlib.error:
        data, okay = b"", False
    consumed = len(encoded) - len(process.unused_data) if okay else 0
    print(f"({quoted(encoded)} {cap} {'t' if raw else 'nil'} "
          f"{consumed if okay else -1} {quoted(data if okay else b'')})",
          file=out)

def cases(n):
    yield rng.randbytes(n)
    yield (b"Git codec integration\n" * (n // 22 + 1))[:n]
    yield bytes(n)

with (root / "hashes").open("w") as hashes, (root / "inflate").open("w") as streams:
    for data in [b"", b"abc", b"123456789"]:
        print(f"({quoted(data)} {quoted(hashlib.sha1(data).digest())} "
              f"{zlib.crc32(data)} {zlib.adler32(data)})", file=hashes)
    for n in [0, 1, 2, 3, 7, 15, 31, 55, 56, 63, 64, 65, 127, 128, 129,
              257, 511, 512, 1023, 4096, 32768, 65535, 65536, 100000]:
        for data in cases(n):
            print(f"({quoted(data)} {quoted(hashlib.sha1(data).digest())} "
                  f"{zlib.crc32(data)} {zlib.adler32(data)})", file=hashes)
            for level in range(10):
                packed = zlib.compress(data, level)
                for raw in [False, True]:
                    wire = packed[2:-4] if raw else packed
                    inflate_case(wire + b"following pack entry", raw, n, streams)
                    if n:
                        inflate_case(wire, raw, n - 1, streams)
                    if n <= 65:
                        for end in range(len(wire)):
                            inflate_case(wire[:end], raw, n, streams)
    with (root / "stream").open("w") as chunked:
        for n in [0, 1, 7, 8, 55, 65, 129, 256]:
            for data in cases(n):
                for level in [0, 1, 6, 9]:
                    wire = zlib.compress(data, level)
                    for raw in [False, True]:
                        frame = wire[2:-4] if raw else wire
                        print(f"({quoted(frame)} {'t' if raw else 'nil'} {quoted(data)})",
                              file=chunked)
    for i in range(100000):
        raw = bool(i % 2)
        if i % 4 < 2:
            wire = rng.randbytes(rng.randrange(32))
        else:
            wire = bytearray(zlib.compress(rng.randbytes(rng.randrange(32))))
            if raw:
                wire = wire[2:-4]
            wire[rng.randrange(len(wire))] ^= rng.randrange(1, 256)
        inflate_case(wire, raw, 256, streams)
PY
"$NGIT_NELISP" -L "$root/lisp" --load "$root/test/native-codecs.el"
python3 - <<'PY'
import base64
import os
import zlib
from pathlib import Path

root = Path(os.environ["NGIT_CODEC_FIXTURES"])
expected = [base64.b64decode(line.split('"')[1])
            for line in (root / "hashes").read_text().splitlines()]
count = 0
for line in (root / "deflate").read_bytes().splitlines():
    index, level, packed = line.split()
    stream = zlib.decompressobj()
    assert stream.decompress(base64.b64decode(packed)) == expected[int(index)], (index, level)
    assert stream.eof and not stream.unused_data, (index, level)
    count += 1
assert count == 11 * len(expected), count
print(f"Python accepted {count} native deflate streams")
PY

export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export GIT_AUTHOR_NAME=Codec GIT_AUTHOR_EMAIL=codec@example.invalid
export GIT_COMMITTER_NAME="$GIT_AUTHOR_NAME" GIT_COMMITTER_EMAIL="$GIT_AUTHOR_EMAIL"
ngit="$root/bin/ngit"
repo="$work/repo"
git init -q "$repo"
python3 - "$repo/blob" <<'PY'
from pathlib import Path
import random
import sys

rng = random.Random(25)
Path(sys.argv[1]).write_bytes(rng.randbytes(250_000) + b"compressible\n" * 100_000)
PY
"$ngit" -C "$repo" add blob
"$ngit" -C "$repo" commit -qm initial
printf 'another version\n' >> "$repo/blob"
"$ngit" -C "$repo" add blob
"$ngit" -C "$repo" commit -qm second
old=$(git -C "$repo" rev-parse HEAD~1)
expected=$(git -C "$repo" rev-parse HEAD:blob)
"$ngit" -C "$repo" diff --binary HEAD~1 HEAD >"$work/ngit.patch"
git -C "$repo" diff --binary HEAD~1 HEAD >"$work/git.patch"
for writer in git ngit; do
    apply_repo="$work/from-$writer"
    git clone -q "$repo" "$apply_repo"
    git -C "$apply_repo" checkout -q --detach "$old"
    case $writer in
        git) "$ngit" -C "$apply_repo" apply --index "$work/git.patch" ;;
        ngit) git -C "$apply_repo" apply --index "$work/ngit.patch" ;;
    esac
    test "$(git -C "$apply_repo" rev-parse :blob)" = "$expected"
done
git -C "$repo" fsck --strict
"$ngit" -C "$repo" gc
git -C "$repo" fsck --strict
for pack in "$repo"/.git/objects/pack/*.pack; do
    git -C "$repo" index-pack --strict -o "$work/check.idx" "$pack"
done
git -C "$repo" pack-objects --all --stdout >"$work/git.pack"
git -C "$repo" init --bare -q "$work/incoming"
"$ngit" -C "$work/incoming" index-pack --stdin <"$work/git.pack"
git -C "$work/incoming" update-ref refs/heads/main "$(git -C "$repo" rev-parse HEAD)"
git -C "$work/incoming" symbolic-ref HEAD refs/heads/main
"$ngit" -C "$work/incoming" fsck --strict
git -C "$work/incoming" fsck --strict
