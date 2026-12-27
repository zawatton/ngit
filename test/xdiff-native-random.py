#!/usr/bin/env python3
"""Random diffs through the native line-diff kernel, the Lisp path and git.

Usage: python3 test/xdiff-native-random.py [SEED] [COUNT]

COUNT file pairs are committed to one repository and diffed at once, so
that each command starts ngit only a few times.  The kernel is built first
(it needs NGIT_NELISP_COMPILER_ROOT like the other codecs).  The test also
checks that the kernel is really used and that a missing or damaged kernel
file gives the same output.
"""
import os
import random
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.path.join(ROOT, "bin", "ngit")
COMMANDS = [["diff"], ["diff", "--numstat"], ["diff", "-U0"],
            ["diff", "-U8", "--no-indent-heuristic"], ["diff", "--minimal"]]


def line(rng, vocabulary):
    if rng.random() < 0.15:
        return b"\n"
    k = rng.randrange(vocabulary)
    pad = b" " * (4 * rng.randrange(3))
    extra = bytes([0x80 + k % 100, 13]) if k % 17 == 0 else b""
    return pad + b"line %d {" % k + extra + b"\n"


def mutate(rng, lines, vocabulary, rates=(0.002, 0.02, 0.1, 0.5)):
    out, rate = [], rng.choice(rates)
    for text in lines:
        r = rng.random()
        if r < rate:
            continue
        if r < 2 * rate:
            out += [line(rng, vocabulary) for _ in range(rng.randrange(1, 8))]
        elif r < 2.5 * rate:
            out.append(line(rng, vocabulary))
            continue
        out.append(text)
    return out


def pair(rng, index):
    if index == 0:  # one line of several MB
        a = b"x" * 3000000
        return a, a[:1500000] + b"y" + a[1500000:]
    if index == 1:  # more than 65535 records
        a = [line(rng, 5000) for _ in range(70000)]
        # Few changes: the Lisp path needs half a minute for a --minimal
        # diff with 20,000.
        return b"".join(a), b"".join(mutate(rng, a[:35000], 5000, [0.002])
                                     + a[35000:])
    if index == 2:
        return b"", b"a\nb"
    if index == 3:
        return b"a\nb\n", b""
    if index == 4:  # NUL past the part which makes a file binary
        head = b"".join(line(rng, 50) for _ in range(1000))
        return head + b"\0\1\n", head + b"\0\2\n\0"
    size = rng.choice([1, 4, 30, 300, 1500, 4000])
    vocabulary = rng.choice([2, 20, 300, 100000])
    a = [line(rng, vocabulary) for _ in range(size)]
    if rng.random() < 0.2:
        b = [line(rng, vocabulary) for _ in range(rng.randrange(size + 1))]
    else:
        b = mutate(rng, a, vocabulary)
    a, b = b"".join(a), b"".join(b)
    if rng.random() < 0.2:
        a = a[:-1]
    if rng.random() < 0.2:
        b = b[:-1]
    return a, b


def run(args, repo, env=None):
    result = subprocess.run(args, cwd=repo, env=env, capture_output=True,
                            stdin=subprocess.DEVNULL, timeout=120)
    if result.returncode != 0:
        sys.exit("%s: status %d: %s" % (args, result.returncode,
                                        result.stderr[-500:]))
    return result.stdout, result.stderr


def calls(env, repo, command):
    env = dict(env, NGIT_PROFILE="1", NGIT_DIFF_PARALLEL="0",
               NGIT_PROFILE_FNS="ngit-xdiff--unified-kernel "
               "ngit-xdiff--unified-lisp ngit-xdiff--mark-changes "
               "ngit-codec-xdiff-changed-lines")
    out, err = run([NGIT] + command, repo, env)
    return out, lambda name: err.count(b"profile/" + name.encode() + b":")


def main():
    seed = int(sys.argv[1]) if len(sys.argv) > 1 else random.randrange(1 << 30)
    count = int(sys.argv[2]) if len(sys.argv) > 2 else 60
    print("seed", seed, "count", count, flush=True)
    subprocess.run(["sh", os.path.join(ROOT, "tools", "build-native-codecs.sh")],
                   check=True, stdin=subprocess.DEVNULL)
    env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_PAGER="cat", LC_ALL="C")
    env.pop("NGIT_XDIFF_KERNEL", None)
    lisp = dict(env, NGIT_XDIFF_KERNEL="0")
    rng = random.Random(seed)
    work = tempfile.mkdtemp(prefix="ngit-xdiff-native-")
    failures = 0
    try:
        repo = os.path.join(work, "r")
        os.mkdir(repo)
        run(["git", "init", "-q"], repo, env)
        pairs = [pair(rng, i) for i in range(count)]
        for side in (0, 1):
            for i, contents in enumerate(pairs):
                with open(os.path.join(repo, "f%04d" % i), "wb") as handle:
                    handle.write(contents[side])
            if side == 0:
                run(["git", "add", "."], repo, env)
                run(["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid",
                     "commit", "-qm", "a"], repo, env)
        for command in COMMANDS:
            want = run(["git"] + command, repo, env)[0]
            for name, e in (("kernel", env), ("lisp", lisp)):
                got = run([NGIT] + command, repo, e)[0]
                if got != want:
                    failures += 1
                    at = next((i for i, (x, y) in enumerate(zip(got, want))
                               if x != y), min(len(got), len(want)))
                    head = want[:at].rfind(b"diff --git")
                    print("DIFFERS", name, " ".join(command), "byte", at,
                          want[max(head, 0):].split(b"\n")[0])
        # The kernel is used: no Lisp classification in these commands.
        for command, used, unused in (
                (["diff"], "ngit-xdiff--unified-kernel", "ngit-xdiff--mark-changes"),
                (["diff", "--numstat"], "ngit-codec-xdiff-changed-lines",
                 "ngit-xdiff--mark-changes")):
            _, n = calls(env, repo, command)
            if n(used) == 0 or n(unused) != 0:
                failures += 1
                print("KERNEL NOT USED", command, n(used), n(unused))
        # A missing or damaged kernel file.
        built = os.environ.get("NGIT_NATIVE_CODEC_CACHE_DIR",
                               os.path.join(ROOT, "target", "native-codecs"))
        for damage in ("missing", "damaged", "truncated"):
            cache = os.path.join(work, damage)
            shutil.copytree(built, cache)
            for name in os.listdir(cache):
                if name.startswith("ngit-codec-xdiff-source-"):
                    path = os.path.join(cache, name)
                    if damage == "missing":
                        os.remove(path)
                        continue
                    with open(path, "rb") as handle:
                        data = bytearray(handle.read())
                    if damage == "damaged":
                        data[len(data) // 2] ^= 1
                    else:
                        data = data[:20]
                    with open(path, "wb") as handle:
                        handle.write(data)
            e = dict(env, NGIT_NATIVE_CODEC_CACHE_DIR=cache, NGIT_NO_IMAGE="1")
            for command in (["diff"], ["diff", "--numstat"]):
                want = run(["git"] + command, repo, env)[0]
                got, n = calls(e, repo, command)
                quiet = run([NGIT] + command, repo, e)
                if (got != want or quiet != (want, b"")
                        or n("ngit-xdiff--unified-kernel") != 0):
                    failures += 1
                    print("BAD with a %s kernel: %s" % (damage, command))
            if damage == "missing" and any(
                    x.startswith("ngit-codec-xdiff") for x in os.listdir(cache)):
                failures += 1
                print("a diff command built the kernel")
    finally:
        shutil.rmtree(work)
    print("failures", failures)
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
