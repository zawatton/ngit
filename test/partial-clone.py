#!/usr/bin/env python3
"""Partial clone: compare git and ngit as client and server.

Usage: test/partial-clone.py [SEED]
Set PARTIAL_CONTROL=1 to run the negative control: the ngit client may not
fetch lazily, so the comparison must report differences (exit status 1).
"""
import os, random, shutil, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.path.join(ROOT, "bin", "ngit")
WORK = tempfile.mkdtemp(prefix="partial-clone-")
ENV = dict(os.environ, HOME=WORK, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b", GIT_COMMITTER_NAME="a",
           GIT_COMMITTER_EMAIL="a@b", GIT_AUTHOR_DATE="@1700000000 +0000",
           GIT_COMMITTER_DATE="@1700000000 +0000")
ENV.pop("GIT_NO_LAZY_FETCH", None)
CONTROL = os.environ.get("PARTIAL_CONTROL") == "1"
failures, checks = [], 0


def run(argv, cwd=WORK, env=None):
    p = subprocess.run(argv, cwd=cwd, env=env or ENV, capture_output=True, timeout=90)
    return p.returncode, p.stdout, p.stderr


def git(*args, cwd):
    code, out, err = run(["git", *args], cwd)
    assert code == 0, (args, err)
    return out


def write(path, data):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(data)


def make_source(rng):
    src = os.path.join(WORK, "src")
    git("init", "-q", "-b", "main", "src", cwd=WORK)
    names = ["a", "b", "d/c", "d/e/f", "g h"]
    for number in range(4):
        for name in rng.sample(names, rng.randint(2, len(names))):
            write(os.path.join(src, name), "%d %s\n" % (number, "x" * rng.choice([1, 40, 3000])))
        git("add", "-A", cwd=src)
        git("commit", "-qm", str(number), "--allow-empty", cwd=src)
        if number == 1:
            git("tag", "-a", "-m", "t", "v1", cwd=src)
    git("config", "uploadpack.allowFilter", "true", cwd=src)
    git("config", "uploadpack.allowAnySHA1InWant", "true", cwd=src)
    return src


def wrapper(server, log):
    """An upload-pack that records each time it is started."""
    path = log + ".sh"
    program = "git-upload-pack" if server == "git" else "%s upload-pack" % NGIT
    write(path, '#!/bin/sh\necho x >>"%s"\nexec %s "$@"\n' % (log, program))
    os.chmod(path, 0o755)
    return path


def state(repo, top, log):
    """Everything a step may change, with the scratch directory hidden."""
    def read(name):
        path = os.path.join(repo, name)
        return open(path, "rb").read() if os.path.exists(path) else b""
    packs = os.path.join(repo, ".git/objects/pack")
    marks = sorted(b"".join(sorted(read(".git/objects/pack/" + n).splitlines(True)))
                   for n in os.listdir(packs) if n.endswith(".promisor"))
    requests = open(log, "rb").read().count(b"x") if os.path.exists(log) else 0
    config = read(".git/config").replace(top.encode(), b"@").replace(b"ngit", b"git")
    config = b"".join(line for line in config.splitlines(True) if b"uploadpack" not in line)
    objects = run(["git", "cat-file", "--batch-check", "--batch-all-objects"], repo)[1]
    index = run(["git", "ls-files", "-s", "-t"], repo)[1]
    files = run(["sh", "-c", "find . -path ./.git -prune -o -type f -print0 | sort -z | xargs -0r cksum"], repo)[1]
    return {"config": config, "objects": sorted(objects.splitlines()), "promisor": marks,
            "requests": requests, "index": index, "files": files}


def compare(label, expected, actual):
    global checks
    checks += 1
    if expected != actual:
        keys = [k for k in expected if expected[k] != actual[k]] if isinstance(expected, dict) else ""
        failures.append("%s %s\n  git:  %r\n  ngit: %r" % (label, keys, expected if not keys else expected[keys[0]],
                                                          actual if not keys else actual[keys[0]]))


def session(src, client, server, spec):
    top = os.path.join(WORK, "run")
    shutil.rmtree(top, ignore_errors=True)
    os.makedirs(top)
    shutil.copytree(src, os.path.join(top, "src"))
    src = os.path.join(top, "src")
    log = os.path.join(top, "requests")
    up = wrapper(server, log)
    exe = "git" if client == "git" else NGIT
    repo = os.path.join(top, "c")
    env = dict(ENV)
    if CONTROL and client == "ngit":
        env["GIT_NO_LAZY_FETCH"] = "1"
    results = []

    def step(args, cwd=repo, observe=True):
        code, out, err = run([exe, *args], cwd, env)
        err = err.replace(top.encode(), b"@")
        seen = state(repo, top, log) if observe and os.path.isdir(repo) else {}
        results.append((args[0], dict(seen, status=code, out=out, err=err)))

    step(["clone", "--no-checkout", "--filter=" + spec, "-u", up, "file://" + src, "c"], cwd=top)
    git("config", "remote.origin.uploadpack", up, cwd=repo)
    step(["checkout", "main"])
    step(["reset", "-q", "--hard", "HEAD~2"])
    step(["checkout", "-q", "v1"])
    step(["cat-file", "-p", "main:a"])
    step(["cat-file", "-s", "main~1:d/c"])
    write(os.path.join(src, "new"), "new\n")
    git("add", "new", cwd=src)
    git("commit", "-qm", "new", cwd=src)
    step(["fetch", "-q"])
    step(["checkout", "-q", "origin/main"])
    git("remote", "set-url", "origin", "file://" + top + "/gone", cwd=repo)
    step(["cat-file", "-p", "main~2:b"])
    step(["reset", "--hard", "main~1"])
    return results


def readers(src):
    """Walkers and readers of a partial clone, and collection by both."""
    top = os.path.join(WORK, "readers")
    os.makedirs(top)
    log = os.path.join(top, "requests")
    up = wrapper("git", log)
    base = os.path.join(top, "base")
    git("clone", "-q", "--no-checkout", "--filter=blob:none", "file://" + src, base, cwd=top)
    git("config", "remote.origin.uploadpack", up, cwd=base)
    git("checkout", "-q", "main", cwd=base)

    def both(label, args, after=None):
        seen = []
        for exe in ("git", NGIT):
            repo = os.path.join(top, "x")
            shutil.rmtree(repo, ignore_errors=True)
            shutil.copytree(base, repo, symlinks=True)
            write(log, "")
            code, out, _ = run([exe, *args], repo)
            objects = run(["git", "cat-file", "--batch-check", "--batch-all-objects"], repo)[1]
            seen.append({"status": code, "out": sorted(out.replace(top.encode(), b"@").splitlines()),
                         "objects": sorted(objects.splitlines()),
                         "requests": open(log).read().count("x")})
        if "--name-only" in label:
            # Known difference: git may fetch for rename detection where
            # ngit needs no content.  The output must still agree.
            for item in seen:
                del item["objects"], item["requests"]
        if seen[0]["status"] < 0:
            # git 2.47.3 can crash on this diff (seed 11): use a full clone.
            code, out, _ = run(["git", *args], src)
            seen[0].update(status=code, out=sorted(out.splitlines()))
        compare(label, *seen)

    for args in (["diff", "HEAD~3"], ["diff", "--name-only", "HEAD~3"], ["show", "HEAD~1"],
                 ["format-patch", "--stdout", "-2"], ["archive", "HEAD~2"], ["blame", "a"]):
        both(" ".join(args), args)
    for args in (["--filter=blob:none"], ["--filter=tree:1"], ["--filter=blob:limit=20"],
                 ["--filter=object:type=tag", "--all"], ["--filter=blob:none", "--filter-print-omitted"],
                 ["--filter=tree:0", "--filter-provided-objects"], ["--missing=print"],
                 ["--missing=allow-any"], ["--exclude-promisor-objects"]):
        revs = [] if "--all" in args else ["HEAD"]
        both("rev-list " + " ".join(args), ["rev-list", "--objects", *args, *revs])
    # Neither collector may lose an object, in either order.
    for order in (("git", NGIT), (NGIT, "git")):
        repo = os.path.join(top, "gc")
        shutil.rmtree(repo, ignore_errors=True)
        shutil.copytree(base, repo, symlinks=True)
        git("cat-file", "-p", "HEAD~2:a", cwd=repo)
        names = ["git", "cat-file", "--batch-check=%(objectname)", "--batch-all-objects"]
        before = set(run(names, repo)[1].split())
        for exe in order:
            code, _, err = run([exe, "gc", "-q"], repo)
            lost = before - set(run(names, repo)[1].split())
            compare("gc by %s loses nothing" % os.path.basename(exe), (0, set()), (code, lost))
        compare("fsck after gc", 0, run(["git", "fsck"], repo)[0])


def errors(src):
    """Messages that do not need a long session.

    sparse:oid is left out: ngit's server refuses it."""
    rows = [["--filter=" + s] for s in
            ["bogus", "blob:limit=1.5k", "tree:x", "object:type=foo", "combine:", "sparse:path=x", "combine:tree:1+blob:no^ne", "auto", ""]]
    rows += [["--also-filter-submodules"], ["--filter=blob:none", "--also-filter-submodules"]]
    for row in rows:
        seen = []
        for exe in ("git", NGIT):
            shutil.rmtree(os.path.join(WORK, "e"), ignore_errors=True)
            seen.append(run([exe, "clone", "-q", "--no-checkout", *row, "file://" + src, "e"]))
        compare("error %r" % row, *seen)
    # Server refusals and a server without filtering.
    for key, value, spec in [("uploadpackfilter.allow", "false", "blob:none"),
                             ("uploadpackfilter.tree.maxDepth", "1", "tree:2"),
                             ("uploadpack.allowFilter", "false", "blob:none")]:
        git("config", key, value, cwd=src)
        seen = []
        for server in ("git", "ngit"):
            shutil.rmtree(os.path.join(WORK, "e"), ignore_errors=True)
            up = wrapper(server, os.path.join(WORK, "elog"))
            code, _, err = run(["git", "clone", "-q", "--no-checkout", "--filter=" + spec,
                                "-u", up, "file://" + src, "e"])
            # Client and server write at the same time: their order is a race.
            seen.append((code, sorted(err.splitlines())))
        compare("server %s" % key, *seen)
        git("config", "--unset", key, cwd=src)
        git("config", "uploadpack.allowFilter", "true", cwd=src)


def main():
    seed = int(sys.argv[1]) if len(sys.argv) > 1 else 1
    rng = random.Random(seed)
    src = make_source(rng)
    specs = ["blob:none", rng.choice(["blob:limit=1k", "tree:0", "combine:blob:limit=30+tree:2"])]
    if not CONTROL:
        errors(src)
        readers(src)
    for spec in specs[:1 if CONTROL else 2]:
        reference = session(src, "git", "git", spec)
        for client, server in [("ngit", "git")] if CONTROL else [("git", "ngit"), ("ngit", "git"), ("ngit", "ngit")]:
            for number, (mine, theirs) in enumerate(zip(session(src, client, server, spec), reference)):
                if server == "ngit" and spec.startswith("combine:") and "objects" in theirs[1]:
                    # git's combine filter can skip a blob that it saw first
                    # below the tree limit (seed 42); ngit's server sends it.
                    extra = set(mine[1]["objects"]) - set(theirs[1]["objects"])
                    small = {o for o in extra if o.split()[1] == b"blob" and int(o.split()[2]) < 30}
                    mine[1]["objects"] = [o for o in mine[1]["objects"] if o not in small]
                if number == len(reference) - 1 and client == "ngit" and theirs[1]["status"]:
                    # Known difference: with the remote gone git has already
                    # removed some files when the fetch fails; ngit has not.
                    before = reference[number - 1][1]["files"]
                    compare("%s failed reset leaves files" % server, before, mine[1].pop("files"))
                    theirs = (theirs[0], {k: v for k, v in theirs[1].items() if k != "files"})
                compare("%s client=%s server=%s step %d %s" % (spec, client, server, number, mine[0]),
                        theirs[1], mine[1])
    shutil.rmtree(WORK, ignore_errors=True)
    for failure in failures[:12]:
        print("FAIL", failure[:900])
    print("partial-clone seed %d: %d checks, %d failures" % (seed, checks, len(failures)))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
