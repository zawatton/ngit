#!/usr/bin/env python3
"""Push random histories between ngit and git and check what arrives.

usage: test/push-random.py [NGIT] [ROUNDS] [SEED]

Whatever is accepted must be complete (git rev-list --objects and fsck), and a
push that git accepts must be accepted.  With correct dates ngit must send
the commits that git lists and no others.  Receivers may be shallow, hold unreachable
leftovers, or leftovers with a missing object.  Packs with missing objects are
sent by hand as well: only the check of the receiver can refuse them."""
import os, random, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.path.abspath(sys.argv[1]) if len(sys.argv) > 1 else HERE + "/bin/ngit"
ROUNDS = int(sys.argv[2]) if len(sys.argv) > 2 else 12
SEED = int(sys.argv[3]) if len(sys.argv) > 3 else 1
TMP = tempfile.mkdtemp(prefix="push-random.")
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@b")
passed = failed = 0


def git(repo, *args, check=True, data=None):
    r = subprocess.run(["git", "-C", repo, *args], input=data, env=ENV,
                       capture_output=True)
    if check and r.returncode:
        raise RuntimeError((args, r.stderr))
    return r.stdout.decode().strip() if check else r


def check(name, ok, detail=""):
    global passed, failed
    if ok:
        passed += 1
    else:
        failed += 1
        print("FAIL", name, detail)


def history(rng, repo, count, skew):
    """Write COUNT commits with a fast-import stream; return their names."""
    out, parents, files = [], [], {}
    for i in range(1, count + 1):
        date = 1700000000 + i * 100 + (rng.randint(-9000, 9000) if skew else 0)
        base = [] if not parents else [rng.choice(parents[-12:])]
        if len(parents) > 5 and rng.random() < .15:
            other = rng.choice(parents[-12:])
            if other not in base:
                base.append(other)
        text = b""
        for _ in range(rng.randint(1, 3)):
            path = "%s/%s/f%d" % (rng.choice("abc"), rng.choice("xyz"), rng.randint(0, 5))
            # Small value range: old blobs and trees come back later.
            body = b"%d\n" % rng.randint(0, 25)
            if rng.random() < .02:
                body = body * 700000
            text += b"M 100644 inline %s\ndata %d\n%s\n" % (path.encode(), len(body), body)
        out.append(b"commit refs/heads/c%d\nmark :%d\ncommitter a <a@b> %d +0000\ndata 2\nm\n" % (i, i, date)
                   + (b"from :%d\n" % base[0] if base else b"")
                   + (b"merge :%d\n" % base[1] if len(base) > 1 else b"") + text)
        parents.append(i)
    subprocess.run(["git", "-C", repo, "fast-import", "--quiet"], input=b"".join(out),
                   env=ENV, check=True)
    return [git(repo, "rev-parse", "refs/heads/c%d" % i) for i in range(1, count + 1)]


def packed(repo, old):
    """Return the commits in the packs of REPO that are not among OLD."""
    folder, names = repo + "/objects/pack", set()
    for name in os.listdir(folder):
        if name.endswith(".idx") and name not in old:
            with open(folder + "/" + name, "rb") as f:
                names |= {l.split()[1] for l in git(repo, "show-index", data=f.read()).splitlines()}
    out = git(repo, "cat-file", "--batch-check", data="\n".join(names).encode())
    return {l.split()[0] for l in out.splitlines() if l.split()[1] == "commit"}


def raw(server, dst, want, pack):
    """Send PACK for a new branch at WANT to SERVER; return the report."""
    p = subprocess.Popen([*server.split(), dst], env=ENV, stdin=subprocess.PIPE,
                         stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    while True:
        size = int(p.stdout.read(4), 16)
        if size == 0:
            break
        p.stdout.read(size - 4)
    line = b"%s %s refs/heads/raw\0 report-status" % (b"0" * 40, want.encode())
    out, err = p.communicate(b"%04x" % (len(line) + 4) + line + b"0000" + pack)
    return b"ok refs/heads/raw" in out, (out + err)[-300:]


def incomplete(rng, number, src, seedrepo, listed, want):
    """Send packs that lack some of LISTED and compare with git's verdict."""
    for turn in range(4):
        gone = set(rng.sample(listed, min(len(listed), rng.choice([0, 1, 1, 2]))))
        pack = git(src, "pack-objects", "--stdout", "-q", check=False,
                   data="\n".join(o for o in listed if o not in gone).encode()).stdout
        verdict = {}
        for server in ("git receive-pack", NGIT + " receive-pack"):
            dst = "%s/raw%d" % (TMP, number)
            shutil.copytree(seedrepo, dst)
            verdict[server[:4]], detail = raw(server, dst, want, pack)
            label = "%d raw %d %s" % (number, turn, server[:4])
            walk = git(dst, "rev-list", "--objects", "--all", check=False)
            check(label + " complete", walk.returncode == 0, (walk.stderr[-200:], detail))
            if verdict[server[:4]]:
                for o in gone:
                    check(label + " present", git(dst, "cat-file", "-e", o, check=False).returncode == 0, o)
            shutil.rmtree(dst)
        check("%d raw %d like git" % (number, turn), len(set(verdict.values())) == 1,
              (verdict, sorted(gone), detail))
        verdicts[verdict["git "]] += 1


verdicts = {True: 0, False: 0}


def one(number):
    rng = random.Random(SEED * 1000 + number)
    skew, kind = rng.random() < .3, rng.choice(["plain", "plain", "shallow", "leftover", "broken"])
    src = "%s/src%d" % (TMP, number)
    subprocess.run(["git", "init", "-q", "--bare", src], env=ENV, check=True)
    commits = history(rng, src, rng.choice([30, 200]), skew)
    git(src, "tag", "-a", "-m", "t", "v1", rng.choice(commits))
    if rng.random() < .5:
        git(src, "repack", "-adq")
    tips = rng.sample(commits, rng.randint(1, 4))
    seedrepo = "%s/seed%d" % (TMP, number)
    if kind == "shallow":
        subprocess.run(["git", "clone", "-q", "--bare", "--depth", str(rng.randint(1, 4)),
                        "--single-branch", "-b", "c%d" % (commits.index(tips[0]) + 1),
                        "file://" + src, seedrepo], env=ENV, check=True)
    else:
        subprocess.run(["git", "init", "-q", "--bare", seedrepo], env=ENV, check=True)
        git(src, "push", "-q", seedrepo, *["%s:refs/heads/t%d" % (t, i) for i, t in enumerate(tips)],
            *(["v1"] if rng.random() < .5 else []))
    wants = rng.sample(commits, rng.randint(1, 3))
    if kind in ("leftover", "broken"):
        # Objects of the pushed history that no reference leads to.
        listed = git(src, "rev-list", "--objects", "--no-object-names", *wants,
                     "--not", *tips).split()
        rng.shuffle(listed)
        if listed:
            keep = listed[:max(1, len(listed) // 2)] if kind == "broken" else listed
            pack = git(src, "pack-objects", "--stdout", check=False,
                       data="\n".join(keep).encode()).stdout
            git(seedrepo, "unpack-objects", "-q", data=pack)
    specs = ["%s:refs/heads/w%d" % (w, i) for i, w in enumerate(wants)]
    if rng.random() < .4:
        specs.append("v1:refs/tags/v2")
    expected = set(git(src, "rev-list", *wants,
                       *(["v1"] if len(specs) > len(wants) else []), "--not",
                       *git(seedrepo, "for-each-ref", "--format=%(objectname)").split()).split())
    results = {}
    if kind != "shallow":
        below = git(src, "rev-list", "--objects", "--no-object-names", wants[0], "--not",
                    *git(seedrepo, "for-each-ref", "--format=%(objectname)").split()).split()
        if below:
            incomplete(rng, number, src, seedrepo, below, wants[0])
    for client in ("git", NGIT):
        for server in ("git receive-pack", NGIT + " receive-pack"):
            for unpack in ("1", "100000"):
                label = "%d %s skew=%d %s>%s" % (number, kind, skew, client[-4:], server.split()[0][-4:])
                dst = "%s/dst%d" % (TMP, number)
                shutil.copytree(seedrepo, dst)
                git(dst, "config", "receive.unpackLimit", unpack)
                r = subprocess.run([client, "push", "-q", "--receive-pack=" + server, dst, *specs],
                                   cwd=src, env=ENV, stdin=subprocess.DEVNULL, capture_output=True)
                refs = git(dst, "for-each-ref", "--format=%(refname)").split()
                walk = git(dst, "rev-list", "--objects", "--all", check=False)
                check(label + " complete", walk.returncode == 0, (r.returncode, walk.stderr[-200:], r.stderr[-300:]))
                if r.returncode == 0:
                    check(label + " refs", all(s.split(":")[1] in refs for s in specs), refs)
                results[client[-4:], server.split()[0][-4:]] = r.returncode, r.stderr[-300:]
                if (client == NGIT and server.startswith("git") and unpack == "1"
                        and not skew and kind == "plain" and r.returncode == 0):
                    sent = packed(dst, os.listdir(seedrepo + "/objects/pack"))
                    check(label + " count", sent == expected, (len(sent), len(expected)))
                leftover = [n for n in os.listdir(dst + "/objects") if "incoming" in n or "tmp" in n]
                check(label + " clean", not leftover, leftover)
                shutil.rmtree(dst)
    reference = results["git", "git"][0]
    if reference == 0:
        for key, value in results.items():
            check("%d %s accepted %s" % (number, kind, key), value[0] == 0, value)
    shutil.rmtree(src)
    shutil.rmtree(seedrepo)
    return kind, reference


kinds = [one(n) for n in range(ROUNDS)]
shutil.rmtree(TMP)
print("push-random: %d passed, %d failed; %d complete and %d incomplete packs; %s" % (
    passed, failed, verdicts[True], verdicts[False],
    " ".join("%s:%d" % (k, r) for k, r in kinds)))
sys.exit(1 if failed else 0)
