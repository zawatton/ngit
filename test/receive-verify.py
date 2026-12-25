#!/usr/bin/env python3
"""Verification of received objects by receive-pack, on hand built pushes.

Usage: python3 test/receive-verify.py
Every case is a raw push to "ngit receive-pack" and to "git receive-pack".
ngit must accept or refuse as expected, print the expected message, and a
refused push must leave no ref, pack or quarantine directory.  With
NGIT_TEST_BASELINE=/path/to/other/bin/ngit the output must also be equal to
that program's.  Packs have a few objects or more than 1500 (workers).
"""
import hashlib
import os
import shutil
import struct
import subprocess as sp
import sys
import tempfile
import zlib
from pathlib import Path

HERE = Path(__file__).resolve().parent.parent
NGIT = str(HERE / "bin/ngit")
BASELINE = os.environ.get("NGIT_TEST_BASELINE")
ZERO = "0" * 40
MISSING = "7" * 40
ENV = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null")
IDENT = b" Test <test@example.com> 1700000000 +0000\n"


def git(*args, repo=None, data=None):
    command = ["git"] + (["-C", str(repo)] if repo else []) + list(args)
    return sp.run(command, env=ENV, input=data, check=True,
                  capture_output=True).stdout


def oid(kind, data):
    return hashlib.sha1(b"%s %d\0" % (kind.encode(), len(data)) + data).hexdigest()


def blob(data):
    return ("blob", data)


def tree(*entries):
    return ("tree", b"".join(mode.encode() + b" " + name.encode() + b"\0"
                             + bytes.fromhex(name_of(child))
                             for mode, name, child in entries))


def commit(root, *parents, message="m"):
    return ("commit", b"tree " + name_of(root).encode() + b"\n"
            + b"".join(b"parent " + name_of(p).encode() + b"\n" for p in parents)
            + b"author" + IDENT + b"committer" + IDENT
            + b"\n" + message.encode() + b"\n")


def tag(target, kind):
    return ("tag", b"object " + name_of(target).encode() + b"\ntype "
            + kind.encode() + b"\ntag t\ntagger" + IDENT + b"\nt\n")


def name_of(item):
    return item if isinstance(item, str) else oid(*item)


def entry_header(kind, size):
    first, size = kind << 4 | size & 15, size >> 4
    out = bytearray()
    while size:
        out.append(first | 128)
        first, size = size & 127, size >> 7
    out.append(first)
    return bytes(out)


def pack(objects, extra=()):
    """Pack OBJECTS whole; EXTRA entries are (offset-delta base index, delta)."""
    numbers = {"commit": 1, "tree": 2, "blob": 3, "tag": 4}
    out = bytearray(b"PACK" + struct.pack(">II", 2, len(objects) + len(extra)))
    offsets = []
    for kind, data in objects:
        offsets.append(len(out))
        out += entry_header(numbers[kind], len(data)) + zlib.compress(data)
    for base, delta in extra:
        distance = len(out) - offsets[base]
        encoded = [distance & 127]
        distance >>= 7
        while distance:
            distance -= 1
            encoded.append(128 | distance & 127)
            distance >>= 7
        offsets.append(len(out))
        out += (entry_header(6, len(delta)) + bytes(reversed(encoded))
                + zlib.compress(delta))
    return bytes(out + hashlib.sha1(out).digest())


def pkt(data):
    return b"%04x" % (len(data) + 4) + data


FILLER = [blob(b"filler %d\n" % i) for i in range(1600)]
BIG_TREE = tree(*(("100644", "f%04d" % i, b) for i, b in enumerate(FILLER)))


def cases(big):
    """Yield (name, objects, deltas, [(ref, tip)], receiver objects, message).
    The message is None for a push that must be accepted."""
    b = blob(b"data\n")
    b2 = blob(b"other\n")
    sub = tree(("100644", "file", b))
    root = tree(("100644", "file", b), ("40000", "sub", sub))
    base = commit(root)
    fill = [("40000", "zz", BIG_TREE)] if big else []
    more = [BIG_TREE] + FILLER if big else []

    def top(*entries, parents=(), message="m"):
        t = tree(*(list(entries) + fill))
        c = commit(t, *parents, message=message)
        return t, c

    def case(name, objects, tips, message, held=(), deltas=()):
        refs = [("refs/heads/new" if not i else "refs/%s/n%d" % (
            "heads" if t[0] == "commit" else "tags", i), name_of(t))
                for i, t in enumerate(tips)]
        return (name, list(objects) + more, list(deltas), refs, list(held), message)

    t, c = top(("100644", "a", b), ("40000", "s", sub))
    yield case("valid", [c, t, b, sub], [c], None)
    t, c = top(("100644", "a", b), ("100755", "x", b), ("120000", "y", b),
               ("160000", "z", MISSING), ("40000", "zs", sub), parents=(base,))
    yield case("valid-modes", [c, t, b, sub], [c], None, held=[base, root, b, sub])
    t, c = top(("100644", "a", MISSING))
    yield case("missing-blob", [c, t], [c], "Not a valid object name " + MISSING)
    t, c = top(("40000", "a", MISSING))
    yield case("missing-tree", [c, t], [c], "Not a valid object name " + MISSING)
    t, c = top(("100644", "a", b), parents=(MISSING,))
    yield case("missing-parent", [c, t, b], [c], "Not a valid object name " + MISSING)
    t, c = top(("100644", "a", base))
    yield case("entry-commit", [c, t, base, root, sub, b], [c],
               "object %s is commit, expected blob" % name_of(base))
    t, c = top(("40000", "a", b))
    yield case("blob-as-tree", [c, t, b], [c],
               "object %s is blob, expected tree" % name_of(b))
    t, c = top(("100644", "a", sub))
    yield case("tree-as-blob", [c, t, sub, b], [c],
               "object %s is tree, expected blob" % name_of(sub))
    t, c = top(("100644", "a", b), ("40000", "b", b))
    yield case("two-types-blob", [c, t, b], [c],
               "object %s is blob, expected tree" % name_of(b))
    t, c = top(("40000", "a", sub), ("100644", "b", sub))
    yield case("two-types-tree", [c, t, sub, b], [c],
               "object %s is tree, expected blob" % name_of(sub))
    good = tree(("40000", "s", sub))
    t, c = top(("40000", "g", good), ("40000", "h", tree(("100644", "s", sub))))
    yield case("two-types-deep",
               [c, t, good, tree(("100644", "s", sub)), sub, b], [c],
               "object %s is tree, expected blob" % name_of(sub))
    first = commit(sub)
    t, c = top(("100644", "a", first), parents=(first,))
    yield case("parent-as-blob", [c, t, first, sub, b], [c],
               "object %s is commit, expected blob" % name_of(first))
    c = commit(b)
    yield case("commit-tree-blob", [c, b] + ([BIG_TREE] if big else []), [c],
               "object %s is blob, expected tree" % name_of(b))
    t, c = top(("100644", "a", b), parents=(b,))
    yield case("parent-blob", [c, t, b], [c],
               "object %s is blob, expected commit" % name_of(b))
    wrong = tag(b, "commit")
    t, c = top(("100644", "a", b))
    yield case("tag-wrong-type", [wrong, c, t, b], [c, wrong],
               "object %s is blob, expected commit" % name_of(b))
    lost = tag(MISSING, "blob")
    yield case("tag-missing", [lost, c, t, b], [c, lost],
               "Not a valid object name " + MISSING)
    right = tag(b, "blob")
    yield case("tag-blob", [right, c, t, b], [c, right, b], None)
    noroot = ("commit", b"author" + IDENT + b"committer" + IDENT + b"\nx\n")
    yield case("no-tree", [noroot] + ([BIG_TREE] if big else []), [noroot],
               "commit %s has no tree" % name_of(noroot))
    # The receiver's own objects.
    broken = tree(("100644", "lost", MISSING))
    t, c = top(("40000", "a", broken))
    yield case("held-incomplete", [c, t], [c], "Not a valid object name " + MISSING,
               held=[broken])
    t, c = top(("100644", "a", b2), ("40000", "s", sub))
    yield case("held-complete", [c, t], [c], None, held=[b2, sub, b])
    t, c = top(("40000", "a", b2))
    yield case("held-blob-as-tree", [c, t], [c],
               "object %s is blob, expected tree" % name_of(b2), held=[b2])
    # A delta that copies past the end of its base.
    t, c = top(("100644", "a", b))
    objects = [c, t, b] + more
    bad = bytes([len(b[1]), 9, 0x91, 200, 9])
    yield ("corrupt-delta", objects, [(2, bad)], [("refs/heads/new", name_of(c))],
           [], "invalid delta")


def receiver(work, held):
    path = Path(tempfile.mkdtemp(dir=work, suffix=".git"))
    git("init", "-q", "--bare", str(path))
    for kind, data in held:
        git("hash-object", "-w", "--literally", "-t", kind, "--stdin",
            repo=path, data=data)
    return path


def push(program, path, stream):
    env = dict(ENV, GIT_PROTOCOL="version=0")
    result = sp.run(program + ["receive-pack", str(path)], env=env,
                    input=stream, capture_output=True, timeout=60)
    out = result.stdout
    # Skip the advertisement.
    while out:
        size = int(out[:4], 16)
        if size == 0:
            out = out[4:]
            break
        out = out[size:]
    return out, result.stderr, result.returncode


def state(path):
    refs = git("for-each-ref", "--format=%(refname) %(objectname)", repo=path)
    packs = sorted(p.name for p in (path / "objects/pack").iterdir())
    left = sorted(p.name for p in (path / "objects").glob("tmp_objdir-*"))
    return refs, packs, left


def main():
    failures = []
    count = 0
    with tempfile.TemporaryDirectory() as work:
        for big in (False, True):
            for fsck in (False, True):
                for name, objects, deltas, refs, held, message in cases(big):
                    label = "%s big=%d fsck=%d" % (name, big, fsck)
                    count += 1
                    commands = b"".join(
                        pkt(("%s %s %s" % (ZERO, tip, ref)).encode()
                            + (b"\0report-status" if i == 0 else b"") + b"\n")
                        for i, (ref, tip) in enumerate(refs))
                    unique = list({name_of(o): o for o in objects}.values())
                    stream = commands + b"0000" + pack(unique, deltas)
                    results = {}
                    programs = {"ngit": [NGIT], "git": ["git"]}
                    if BASELINE:
                        programs["base"] = [BASELINE]
                    for who, program in programs.items():
                        path = receiver(work, held)
                        if fsck:
                            git("config", "receive.fsckObjects", "true", repo=path)
                        before = state(path)
                        out, err, status = push(program, path, stream)
                        results[who] = (out, err, status, state(path), before)
                        shutil.rmtree(path)
                    out, err, status, after, before = results["ngit"]
                    problem = None
                    if message is None:
                        if b"unpack ok" not in out or b"ng refs/" in out or after[2]:
                            problem = "not accepted: %r %r" % (out, err)
                        elif len(after[0].splitlines()) != len(refs):
                            problem = "refs not created"
                    elif message.encode() not in err and not (
                            fsck and name == "no-tree"
                            and b"does not start with a tree" in err):
                        problem = "message: %r %r" % (out, err)
                    elif b"ng refs/heads/new unpacker error" not in out:
                        problem = "not refused: %r" % out
                    elif after != before:
                        problem = "left behind: %r" % (after,)
                    git_refused = b"ng refs/" in results["git"][0] or results["git"][2]
                    # git must agree on acceptance, except that without
                    # fsck it does not check the type of an object met in a
                    # tree entry with a non-tree mode, as ngit does.
                    lenient = not fsck and name in ("entry-commit", "tree-as-blob")
                    if (not problem and not lenient
                            and bool(git_refused) != (message is not None)):
                        problem = "git differs: %r %r" % results["git"][:2]
                    if not problem and BASELINE:
                        base = results["base"]
                        ours = (out, err, status, after[0], len(after[1]), after[2])
                        theirs = (base[0], base[1], base[2], base[3][0],
                                  len(base[3][1]), base[3][2])
                        if ours != theirs:
                            problem = "baseline differs: %r / %r" % (ours, theirs)
                    if problem:
                        failures.append(label)
                        print("FAIL %s: %s" % (label, problem[:400]))
    print("receive-verify: %d cases, %d failed" % (count, len(failures)))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
