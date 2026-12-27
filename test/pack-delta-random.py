#!/usr/bin/env python3
"""Delta chains read through the native delta kernel, the Lisp path and git.

Usage: python3 test/pack-delta-random.py [SEED]

Two sorts of packs are read.  Repositories repacked by git with deep chains
(offset and reference deltas, big and tiny objects, SHA-1 and SHA-256) are
compared object by object with git.  Hand-written packs exercise every form
of copy instruction, chains ending at a loose object, at another pack and
in an alternate, and damaged deltas, which must give the same status and
text with and without the kernel (and as NGIT_BASELINE, an older ngit, when
it is set).  The kernel is built first (it needs NGIT_NELISP_COMPILER_ROOT
like the other codecs).
"""
import hashlib
import os
import random
import struct
import subprocess
import sys
import tempfile
import zlib

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
BASELINE = os.environ.get("NGIT_BASELINE")
failures = []
checks = 0


def run(args, cwd, stdin=b"", env=None):
    full = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", LC_ALL="C",
                GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b",
                GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@b")
    full.pop("NGIT_DELTA_KERNEL", None)
    full.update(env or {})
    return subprocess.run(args, cwd=cwd, input=stdin, capture_output=True,
                          env=full, timeout=40)


def git(cwd, *args, stdin=b""):
    result = run(["git"] + list(args), cwd, stdin)
    if result.returncode:
        raise SystemExit("git %s: %s" % (args, result.stderr.decode()))
    return result.stdout


def check(label, got, want):
    global checks
    checks += 1
    if got != want:
        failures.append(label)
        print("FAIL %s: %r != %r" % (label, got and got[:2], want and want[:2]))


def outcome(cwd, args, stdin=b"", kernel=True, binary=NGIT):
    result = run([binary] + args, cwd, stdin,
                 {} if kernel else {"NGIT_DELTA_KERNEL": "0"})
    return (result.returncode,
            hashlib.sha256(result.stdout).hexdigest(), result.stderr)


def lisp_applies(cwd, args, stdin):
    """Number of Lisp delta applications of one ngit command."""
    result = run([NGIT] + args, cwd, stdin,
                 {"NGIT_PROFILE": "1",
                  "NGIT_PROFILE_FNS": "ngit--apply-delta-lisp"})
    return result.stderr.count(b"profile/ngit--apply-delta-lisp")


# Repositories repacked by git.

def text(rng, lines):
    return [b"%d %s\n" % (i, b"x" * rng.randrange(60)) for i in range(lines)]


def edit(rng, lines):
    lines = list(lines)
    for _ in range(rng.randrange(1, 6)):
        at = rng.randrange(len(lines) + 1)
        lines[at:at + rng.randrange(3)] = text(rng, rng.randrange(4))
    return lines


def repacked(rng, top, name, options, config):
    repo = os.path.join(top, name)
    git(top, "init", "-q", *options, repo)
    files = {"big": text(rng, 6000), "mid": text(rng, 120), "tiny": [b"a\n"],
             "empty": []}
    for commit in range(14):
        for path, lines in files.items():
            if commit and path != "empty":
                files[path] = edit(rng, lines) or [b"z\n"]
            with open(os.path.join(repo, path), "wb") as out:
                out.write(b"".join(files[path]))
        git(repo, "add", "-A")
        git(repo, "commit", "-qm", "c%d" % commit)
    git(repo, *config, "repack", "-qadf", "--depth=50", "--window=50")
    pack = os.path.join(repo, ".git", "objects", "pack")
    index = [f for f in os.listdir(pack) if f.endswith(".idx")][0]
    listed = [l.split() for l in git(repo, "verify-pack", "-v",
                                     os.path.join(pack, index)).splitlines()]
    entries = [l for l in listed
               if len(l) >= 5 and l[1] in (b"blob", b"tree", b"commit")]
    # Deepest first, so that long chains are not already half cached.
    entries.sort(key=lambda l: -int(l[5]) if len(l) > 5 else 0)
    stdin = b"".join(l[0] + b"\n" for l in entries)
    depth = max(int(l[5]) for l in entries if len(l) > 5)
    want = git(repo, "cat-file", "--batch", stdin=stdin)
    want = (0, hashlib.sha256(want).hexdigest(), b"")
    for kernel in (True, False):
        check("%s kernel=%d depth=%d" % (name, kernel, depth),
              outcome(repo, ["cat-file", "--batch"], stdin, kernel), want)
    return repo, stdin


# Hand-written packs.

def varint(n):
    out = bytearray()
    while True:
        out.append((n & 127) | (128 if n > 127 else 0))
        n >>= 7
        if not n:
            return bytes(out)


def copy_op(rng, offset, size):
    """A copy instruction; zero bytes are left out at random."""
    command, body = 128, bytearray()
    for i in range(4):
        byte = (offset >> (8 * i)) & 255
        if byte or rng.random() < 0.3:
            command |= 1 << i
            body.append(byte)
    if size != 65536:
        for i in range(3):
            byte = (size >> (8 * i)) & 255
            if byte or rng.random() < 0.3:
                command |= 16 << i
                body.append(byte)
    return bytes([command]) + bytes(body)


def make_delta(rng, base):
    ops, out = [], bytearray()
    for _ in range(rng.randrange(2, 12)):
        if base and rng.random() < 0.7:
            size = rng.choice([1, 7, 8, 9, 65535, 65536, 70000,
                               rng.randrange(1, len(base) + 1)])
            size = min(size, len(base))
            offset = rng.randrange(len(base) - size + 1)
            ops.append(copy_op(rng, offset, size))
            out += base[offset:offset + size]
        else:
            literal = bytes(rng.randrange(256)
                            for _ in range(rng.randrange(1, 128)))
            ops.append(bytes([len(literal)]) + literal)
            out += literal
    if len(base) > 100000:  # keep the chain large enough for the kernel
        ops.append(copy_op(rng, 0, len(base) - 1000))
        out += base[:len(base) - 1000]
    return ops, bytes(out)


def delta_bytes(base_size, result_size, ops):
    return varint(base_size) + varint(result_size) + b"".join(ops)


def blob_id(data):
    return hashlib.sha1(b"blob %d\0" % len(data) + data).digest()


def write_pack(objects, name, entries):
    """Write ENTRIES, lists of (ID, KIND, PAYLOAD, BASE).
KIND is "blob", "ofs" (BASE an index into ENTRIES) or "ref" (BASE an ID)."""
    pack = bytearray(b"PACK" + struct.pack(">II", 2, len(entries)))
    offsets, crcs = [], []
    for ident, kind, payload, base in entries:
        offsets.append(len(pack))
        size = len(payload)
        byte = ({"blob": 3, "ofs": 6, "ref": 7}[kind] << 4) | (size & 15)
        size >>= 4
        entry = bytearray()
        while size:
            entry.append(byte | 128)
            byte, size = size & 127, size >> 7
        entry.append(byte)
        if kind == "ofs":
            rel = base if isinstance(base, tuple) else None
            rel = rel[0] if rel else offsets[-1] - offsets[base]
            encoded = [rel & 127]
            rel >>= 7
            while rel:
                rel -= 1
                encoded.append(128 | (rel & 127))
                rel >>= 7
            entry += bytes(reversed(encoded))
        elif kind == "ref":
            entry += base
        entry += zlib.compress(payload)
        crcs.append(zlib.crc32(entry))
        pack += entry
    trailer = hashlib.sha1(pack).digest()
    pack += trailer
    order = sorted(range(len(entries)), key=lambda i: entries[i][0])
    index = bytearray(b"\xfftOc" + struct.pack(">I", 2))
    for first in range(256):
        index += struct.pack(">I", sum(e[0][0] <= first for e in entries))
    index += b"".join(entries[i][0] for i in order)
    index += b"".join(struct.pack(">I", crcs[i]) for i in order)
    index += b"".join(struct.pack(">I", offsets[i]) for i in order)
    index += trailer
    index += hashlib.sha1(index).digest()
    os.makedirs(os.path.join(objects, "pack"), exist_ok=True)
    for suffix, data in ((".pack", pack), (".idx", index)):
        with open(os.path.join(objects, "pack", name + suffix), "wb") as out:
            out.write(data)


def base_data(rng, size):
    return bytes(rng.getrandbits(8) for _ in range(size))


def chain(rng, base, depth):
    """DEPTH deltas upwards from BASE as (OPS, BASE-DATA, RESULT)."""
    steps = []
    for _ in range(depth):
        ops, result = make_delta(rng, base)
        steps.append((ops, base, result))
        base = result
    return steps


def entries_of(steps, first, bad=None, damage=None):
    """Pack entries for STEPS above the entry FIRST; damage delta BAD."""
    entries = [first]
    for level, (ops, base, result) in enumerate(steps):
        sizes = [len(base), len(result)]
        ops = list(ops)
        payload = delta_bytes(*sizes, ops)
        if level == bad:
            payload = damage(sizes, ops)
        kind, link = "ofs", len(entries) - 1
        if first[1] == "none":
            kind, link = ("ref", first[0]) if level == 0 else ("ofs", level - 1)
        entries.append((blob_id(result), kind, payload, link))
    return entries[1:] if first[1] == "none" else entries


DAMAGE = {
    "base-size": lambda s, o: delta_bytes(s[0] + 1, s[1], o),
    "beyond-base": lambda s, o: delta_bytes(
        s[0], s[1] + 9, o + [copy_op(random, s[0] - 4, 9)]),
    "literal-short": lambda s, o: delta_bytes(
        s[0], s[1] + 9, o + [b"\x09abc"]),
    "opcode-0": lambda s, o: delta_bytes(s[0], s[1], o + [b"\0"]),
    "result-size": lambda s, o: delta_bytes(s[0], s[1] + 1, o),
    "result-short": lambda s, o: delta_bytes(s[0], s[1] - 1, o),
    "varint-cut": lambda s, o: varint(s[0]) + b"\xff",
    "header-cut": lambda s, o: b"\x80",
    "op-cut": lambda s, o: delta_bytes(s[0], s[1], o + [b"\x9f\x01"]),
    "huge-result": lambda s, o: delta_bytes(s[0], 300 * 1024 * 1024, o),
    "vast-result": lambda s, o: delta_bytes(s[0], 1 << 62, o),
    "negative-zlib": lambda s, o: b"",
}


def new_repo(top, name):
    repo = os.path.join(top, name)
    git(top, "init", "-q", "--bare", repo)
    return repo, os.path.join(repo, "objects")


def read_chain(label, repo, steps, order=None):
    """Read the results of STEPS, the top first, with and without kernel."""
    wanted = [r for _, _, r in reversed(steps)]
    stdin = b"".join(blob_id(r).hex().encode() + b"\n" for r in wanted)
    want = b"".join(b"%s blob %d\n%s\n" % (blob_id(r).hex().encode(), len(r), r)
                    for r in wanted)
    want = (0, hashlib.sha256(want).hexdigest(), b"")
    for kernel in (True, False):
        check("%s kernel=%d" % (label, kernel),
              outcome(repo, ["cat-file", "--batch"], stdin, kernel), want)
    return stdin


def handmade(rng, top):
    for number in range(3):
        repo, objects = new_repo(top, "valid%d" % number)
        base = base_data(rng, rng.choice([140000, 200000]))
        steps = chain(rng, base, rng.randrange(4, 9))
        write_pack(objects, "pack-a", entries_of(
            steps, (blob_id(base), "blob", base, None)))
        stdin = read_chain("valid%d" % number, repo, steps)
        top_line = stdin.split(b"\n")[0] + b"\n"
        global checks
        checks += 1
        applies = lisp_applies(repo, ["cat-file", "--batch"], top_line)
        if applies:
            failures.append("kernel unused")
            print("FAIL kernel not used: %d Lisp applications" % applies)
    # Small objects, an empty result and an empty base stay correct.
    repo, objects = new_repo(top, "small")
    steps = [([], b"abc\n", b""),
             ([b"\x03new"], b"", b"new")]
    write_pack(objects, "pack-a", entries_of(
        steps, (blob_id(b"abc\n"), "blob", b"abc\n", None)))
    read_chain("empty", repo, steps)
    # A large chain with an empty result in the middle and at the top.
    repo, objects = new_repo(top, "emptybig")
    base = base_data(rng, 200000)
    steps = chain(rng, base, 3)
    last = steps[-1][2]
    steps += [([], last, b""), ([b"\x03new"], b"", b"new"), ([], b"new", b"")]
    steps = steps[:-1]
    write_pack(objects, "pack-a", entries_of(
        steps, (blob_id(base), "blob", base, None)))
    read_chain("empty-big", repo, steps)
    # The bottom of the chain is loose, in another pack or in an alternate.
    for where in ("loose", "other-pack", "alternate"):
        repo, objects = new_repo(top, where)
        base = base_data(rng, 160000)
        steps = chain(rng, base, 5)
        store = objects
        if where == "alternate":
            _, store = new_repo(top, "donor")
            with open(os.path.join(objects, "info", "alternates"), "w") as out:
                out.write(store + "\n")
        if where == "loose":
            ident = blob_id(base).hex()
            os.makedirs(os.path.join(store, ident[:2]), exist_ok=True)
            with open(os.path.join(store, ident[:2], ident[2:]), "wb") as out:
                out.write(zlib.compress(b"blob %d\0" % len(base) + base))
        else:
            write_pack(store, "pack-base",
                       [(blob_id(base), "blob", base, None)])
        write_pack(objects, "pack-thin",
                   entries_of(steps, (blob_id(base), "none", b"", None)))
        read_chain(where, repo, steps)
    # Damaged deltas at the bottom, in the middle and at the top.
    for name in sorted(DAMAGE):
        for level in (0, rng.randrange(1, 4), 4):
            repo, objects = new_repo(top, "bad-%s-%d" % (name, level))
            base = base_data(rng, 150000)
            steps = chain(rng, base, 5)
            write_pack(objects, "pack-a", entries_of(
                steps, (blob_id(base), "blob", base, None),
                level, DAMAGE[name]))
            broken(repo, "%s@%d" % (name, level), blob_id(steps[-1][2]))
    # Offsets pointing nowhere.
    for name, rel in (("before-pack", 1 << 20), ("mid-entry", 3)):
        repo, objects = new_repo(top, name)
        base = base_data(rng, 150000)
        steps = chain(rng, base, 3)
        entries = entries_of(steps, (blob_id(base), "blob", base, None))
        ident, kind, payload, _ = entries[1]
        entries[1] = (ident, kind, payload, (rel,))
        write_pack(objects, "pack-a", entries)
        broken(repo, name, entries[-1][0])


def broken(repo, label, ident):
    args = ["cat-file", "blob", ident.hex()]
    plain = outcome(repo, args, kernel=False)
    check(label + " kernel/lisp", outcome(repo, args), plain)
    if plain[0] == 0:
        failures.append(label)
        print("FAIL %s: the damage was not noticed" % label)
    if BASELINE:
        check(label + " baseline", plain,
              outcome(repo, args, binary=BASELINE))


def main():
    seed = int(sys.argv[1]) if len(sys.argv) > 1 else random.randrange(100000)
    print("seed %d" % seed)
    rng = random.Random(seed)
    random.seed(seed)
    build = run(["sh", os.path.join(ROOT, "tools", "build-native-codecs.sh"),
                 "delta"], ROOT)
    if build.returncode:
        raise SystemExit("kernel build failed: %s" % build.stderr.decode())
    with tempfile.TemporaryDirectory(prefix="ngit-pack-delta-") as top:
        repacked(rng, top, "ofs", [], [])
        repacked(rng, top, "ref", [],
                 ["-c", "repack.useDeltaBaseOffset=false"])
        repacked(rng, top, "sha256", ["--object-format=sha256"], [])
        handmade(rng, top)
    print("pack-delta-random: %d checks, %d failures" % (checks, len(failures)))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
