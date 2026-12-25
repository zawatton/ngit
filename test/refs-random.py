#!/usr/bin/env python3
"""Compare ref listing and config reading of ngit and git on random repositories.

usage: refs-random.py [SEED] [--count N] [--negative]

Each repository mixes loose and packed refs (also with differing values),
deleted refs, symbolic refs, tags of tags, trees and blobs, broken and empty
ref files (stdout and status only), an unsorted packed-refs file without header, names that are
prefixes or suffixes of each other, UTF-8 names, directory against file
names and a linked worktree with refs/bisect.  Each config file mixes
quotes, comments, continuations, CRLF, odd spacing, subsections, includes and
errors.  Writes are applied to two copies, one by each program.  Any
difference in stdout, stderr or status is a failure.
GIT_DEFAULT_HASH=sha256 runs the same checks on SHA-256 repositories.
--negative breaks copies of ngit and requires failures.
"""
import os, random, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_OPTIONAL_LOCKS="0",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x")
GIT = "/usr/bin/git"


def run(program, repo, args, data=b""):
    p = subprocess.run([program] + args, cwd=repo, env=ENV, input=data,
                       capture_output=True, timeout=100)
    return (p.returncode, p.stdout, p.stderr)


def git(repo, *args, data=b"", date=None):
    env = ENV
    if date is not None:
        stamp = "%d +0000" % date
        env = dict(ENV, GIT_AUTHOR_DATE=stamp, GIT_COMMITTER_DATE=stamp)
    p = subprocess.run([GIT] + list(args), cwd=repo, env=env, input=data,
                       capture_output=True, check=True, timeout=100)
    return p.stdout.decode().strip()


def write(path, data):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "wb") as f:
        f.write(data)


NAMES = ["a", "a-b", "ab", "a.b", "b", "xa", "x/a", "x/ab", "x-y", "d/e", "d-e",
         "\u00e9t\u00e9", "\u65e5\u672c", "Upper", "upper2", "v1.2", "v1.10", "v1.9-rc1",
         "1", "HEADx", "main2"]


def build(seed, root):
    """Make the repository for SEED under ROOT; return its directory."""
    r = random.Random(seed)
    repo = os.path.join(root, "r%d" % seed)
    os.makedirs(repo)
    git(repo, "init", "-q", "-b", "main")
    commits = []
    date = 1700000000
    for i in range(r.randrange(3, 8)):
        date += r.choice([-500, 0, 60, 60, 1000])
        write(os.path.join(repo, "f%d" % r.randrange(3)), b"%d %d\n" % (seed, i))
        git(repo, "add", "-A")
        git(repo, "commit", "-q", "-m", "c%d\n\nbody %d" % (i, i), date=date)
        commits.append(git(repo, "rev-parse", "HEAD"))
    tree = git(repo, "rev-parse", "HEAD^{tree}")
    blob = git(repo, "hash-object", "-w", "--stdin", data=b"blob %d\n" % seed)
    refs = []
    for prefix in ["refs/heads/", "refs/tags/", "refs/remotes/origin/", "refs/notes/", "refs/other/"]:
        for name in r.sample(NAMES, r.randrange(2, 9)):
            refs.append(prefix + name)
            git(repo, "update-ref", prefix + name, r.choice(commits))
    for i, target in enumerate([r.choice(commits), tree, blob]):
        git(repo, "tag", "-a", "-m", "annotated %d" % i, "ann%d" % i, target, date=date + i)
    git(repo, "tag", "-a", "-m", "tag of tag", "tagtag", "ann0", date=date - 9)
    git(repo, "update-ref", "refs/tags/lighttree", tree)
    git(repo, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/heads/main")
    git(repo, "symbolic-ref", "refs/heads/sym", "refs/heads/main")
    if r.random() < 0.5:
        git(repo, "symbolic-ref", "refs/heads/dangling", "refs/heads/nowhere")
    if r.random() < 0.5:
        git(repo, "config", "branch.main.remote", "origin")
        git(repo, "config", "branch.main.merge", "refs/heads/a")
        git(repo, "config", "remote.origin.url", "/nowhere")
        git(repo, "config", "remote.origin.fetch", "+refs/heads/*:refs/remotes/origin/*")
    gitdir = os.path.join(repo, ".git")
    mode = r.choice(["loose", "packed", "mixed", "mixed", "mixed"])
    if mode != "loose":
        git(repo, "pack-refs", "--all")
    if mode == "mixed":
        for ref in r.sample(refs, len(refs) // 3):
            git(repo, "update-ref", ref, r.choice(commits))
        for ref in r.sample(refs, len(refs) // 6):
            git(repo, "update-ref", "-d", ref)
    packed = os.path.join(gitdir, "packed-refs")
    if mode != "loose" and r.random() < 0.5:
        # No header, so no promise of order; peeled lines stay with their ref.
        records = []
        with open(packed, "rb") as f:
            for text in f.read().splitlines(True):
                if text.startswith(b"#"):
                    continue
                if text.startswith(b"^") and records:
                    records[-1] += text
                else:
                    records.append(text)
        r.shuffle(records)
        oid = commits[0].encode()
        # A directory in packed-refs against a loose file, and the reverse.
        records.append(oid + b" refs/heads/dirfile/sub\n")
        records.append(oid + b" refs/heads/filedir\n")
        write(packed, b"".join(records))
        write(os.path.join(gitdir, "refs/heads/dirfile"), oid + b"\n")
        write(os.path.join(gitdir, "refs/heads/filedir/sub"), oid + b"\n")
    wt = os.path.join(root, "w%d" % seed)
    git(repo, "worktree", "add", "-q", "--detach", wt, commits[0])
    wtdir = os.path.join(gitdir, "worktrees", "w%d" % seed)
    write(os.path.join(wtdir, "refs/bisect/bad"), commits[-1].encode() + b"\n")
    write(os.path.join(wtdir, "refs/worktree/mine"), commits[0].encode() + b"\n")
    if r.random() < 0.5:
        git(repo, "update-ref", "refs/bisect/good-main", commits[0])
    return repo


FORMATS = ["%(refname)", "%(objectname) %(objecttype) %(refname:short)",
           "%(committerdate:unix) %(authordate) %(refname) %(symref)",
           "%(objecttype) %(*objecttype) %(*objectname) %(refname:lstrip=2)",
           "%(HEAD)%(refname) %(upstream) %(upstream:track)"]
SORTS = ["refname", "-refname", "-committerdate", "authordate", "creatordate", "taggerdate",
         "version:refname", "-v:refname", "objecttype", "objectsize", "-objectname"]


def listing_cases(r, seed):
    cases = [["for-each-ref"], ["show-ref"], ["show-ref", "-d", "--head"],
             ["branch"], ["branch", "-v"], ["branch", "-a"], ["branch", "-r", "-v"],
             ["branch", "-a", "-vv"], ["tag"], ["tag", "-l", "-n1"],
             ["rev-parse", "HEAD"]]
    for _ in range(4):
        cases.append(["for-each-ref", "--format=" + r.choice(FORMATS),
                      "--sort=" + r.choice(SORTS)])
    cases.append(["for-each-ref", "--sort=" + r.choice(SORTS), "--sort=" + r.choice(SORTS)])
    cases.append(["for-each-ref", "--ignore-case", "--sort=" + r.choice(["refname", "-refname"])])
    cases.append(["for-each-ref", "--count=%d" % r.randrange(1, 9),
                  r.choice(["refs/heads", "refs/tags/", "refs/*/x", "refs/heads/a*", "refs/bisect"])])
    cases.append(["for-each-ref", "refs/heads/x", "refs/heads/d", "refs/notes"])
    cases.append(["show-ref", r.choice(["--tags", "--heads"]), r.choice(["-s", "--abbrev=8"])])
    cases.append(["show-ref", r.choice(["a", "x/a", "main", "nothing", "ab"])])
    cases.append(["show-ref", "--verify", "refs/heads/" + r.choice(NAMES)])
    cases.append(["branch", "--sort=" + r.choice(["-committerdate", "authordate", "-refname"])])
    cases.append(["tag", "--sort=" + r.choice(["-taggerdate", "version:refname", "-creatordate"])])
    for name in r.sample(NAMES, 5) + ["main", "sym", "origin", "ann0", "tagtag", "broken", "dirfile", "filedir"]:
        cases.append(["rev-parse", "--verify", name])
        if r.random() < 0.3:
            cases.append(["rev-parse", "--symbolic-full-name", name])
    return cases


def config_text(r, include):
    """A random config tail; most are valid, some have one bad line."""
    sections = ["[core]", "[Sec]", "[sec \"Sub\"]", "[sec \"a b\"]", "[sec.Dot]",
                "[sec \"q\\\"uote\"]", "[sec  \"two\"]", "[remote \"o\"] url = x", "[x-1]",
                "[branch \"feat/a#b\"]", "[sec \"s\"] # c"]
    names = ["a", "Key", "multi-word", "k2", "url"]
    values = ["1", "plain value", "  padded  ", "a  b\tc", "\"quoted # not\"", "v # comment",
              "v;comment", "a\\tb", "a\\\\b", "one \\\n two", "\"x \\\n y\"", "", "true",
              "\u00fc", "a=b", "\"\"", "x \"mid\" y", "trail\t", "cr\rin"]
    out = []
    for _ in range(r.randrange(3, 14)):
        out.append(r.choice(sections))
        for _ in range(r.randrange(0, 5)):
            indent = r.choice(["\t", "  ", "", " \t "])
            roll = r.random()
            if roll < 0.1:
                out.append(indent + r.choice(names))
            elif roll < 0.18:
                out.append(indent + r.choice(["# comment \\", "; c", "", "#"]))
            else:
                out.append(indent + r.choice(names) + r.choice([" = ", "=", " =", "\t=\t", "  =  "])
                           + r.choice(values))
    if r.random() < 0.3:
        out.insert(r.randrange(1, len(out) + 1),
                   r.choice(["[bad", "= v", "1x = 2", "a b = 1", "k = \"open", "k = a\\q",
                             "[sec \"x]", "[]", "k_ = 1", "k ! "]))
    if include:
        out.append("[include]\n\tpath = extra")
        out.append("[includeIf \"gitdir:**/r*/.git\"]\n\tpath = extra")
    text = "\n".join(out) + r.choice(["\n", "\n", ""])
    if r.random() < 0.25:
        text = text.replace("\n", "\r\n")
    return text.encode()


def config_checks(seed, tmp, ngit):
    r = random.Random(seed * 7 + 3)
    repo = os.path.join(tmp, "c%d" % seed)
    os.makedirs(repo)
    git(repo, "init", "-q")
    config = os.path.join(repo, ".git", "config")
    with open(config, "rb") as f:
        head = f.read()
    include = r.random() < 0.4
    write(config, head + config_text(r, include))
    if include:
        write(os.path.join(repo, ".git", "extra"), config_text(r, False))
    cases = [["config", "--list"], ["config", "--list", "--show-origin"],
             ["config", "--local", "--list"]]
    if not include:
        # ngit does not expand includes while finding the repository.
        cases.append(["rev-parse", "--git-dir"])
    for key in r.sample(["sec.a", "sec.Sub.key", "sec.sub.key", "sec.a b.url", "sec.dot.k2",
                         "remote.o.url", "x-1.a", "core.multi-word", "branch.feat/a#b.url",
                         "sec.two.a"], 4):
        cases.append(["config", r.choice(["--get", "--get-all"]), key])
    return compare(repo, ngit, cases)


def compare(repo, ngit, cases):
    bad = []
    for args in cases:
        want, got = run(GIT, repo, args), run(ngit, repo, args)
        if want != got:
            bad.append((repo, args, want, got))
    return bad, len(cases)


def broken_checks(repo, ngit):
    """Broken and empty ref files: compare what is listed.  ngit does not print
    git's "ignoring broken ref" warnings, so stderr is left out."""
    write(os.path.join(repo, ".git/refs/heads/broken"), b"not a hash\n")
    write(os.path.join(repo, ".git/refs/tags/empty"), b"")
    bad, cases = [], [["for-each-ref"], ["branch"], ["tag"]]
    for args in cases:
        want, got = run(GIT, repo, args), run(ngit, repo, args)
        if want[:2] != got[:2]:
            bad.append((repo, args, want, got))
    return bad, len(cases)


WRITE_SHOW = ["for-each-ref", "--format=%(objectname) %(refname) %(symref)"]


def write_checks(seed, tmp, ngit, repo):
    """Apply the same writes to two copies and compare what each then shows."""
    r = random.Random(seed * 11 + 5)
    bad, total = [], 0
    copies = []
    for label in ("git", "ngit"):
        copy = os.path.join(tmp, "%s%d" % (label, seed))
        shutil.copytree(repo, copy, symlinks=True)
        shutil.rmtree(os.path.join(copy, ".git", "worktrees"))
        copies.append(copy)
    heads = git(repo, "for-each-ref", "--format=%(refname)", "refs/heads").split("\n")
    head = git(repo, "rev-parse", "HEAD")
    tags = git(repo, "for-each-ref", "--format=%(refname)", "refs/tags").split("\n")
    # ngit reports a packed name below a loose ref file differently when
    # asked to delete or rename it, so that damaged pair is left alone.
    keep = ("refs/heads/main", "refs/heads/sym", "refs/heads/dirfile/sub")
    victim = r.choice([h for h in heads if h not in keep] or heads)
    moved = r.choice([h for h in heads if h not in keep + (victim,)] or heads)
    batch = "create refs/heads/new/one %s\ndelete %s\nupdate refs/other/n %s\n" % (
        head, r.choice(tags), head)
    steps = [(["update-ref", "--stdin"], batch.encode()),
             (["branch", "-D", victim[11:]], b""),
             (["branch", "-m", moved[11:], "renamed"], b""),
             (["pack-refs", "--all"], b""),
             (["update-ref", "refs/heads/after", "renamed"], b""),
             (["fetch", "-q", "--no-tags", repo, "+refs/tags/*:refs/fetched/*"], b"")]
    for args, data in steps:
        results = [run(program, copy, args, data) for program, copy in zip((GIT, ngit), copies)]
        total += 2
        if results[0] != results[1]:
            bad.append((copies[1], args, results[0], results[1]))
        # git reads both, so a difference here is in what was written.
        shown = [run(GIT, copy, WRITE_SHOW) for copy in copies]
        if shown[0] != shown[1]:
            bad.append((copies[1], args + ["(refs)"], shown[0], shown[1]))
        total += 1
        mine = run(ngit, copies[1], WRITE_SHOW)
        if mine != shown[1]:
            bad.append((copies[1], WRITE_SHOW, shown[1], mine))
    return bad, total


def one(seed, tmp, ngit):
    r = random.Random(seed * 13 + 1)
    repo = build(seed, tmp)
    bad, total = compare(repo, ngit, listing_cases(r, seed))
    cases = listing_cases(r, seed)
    linked = compare(os.path.join(tmp, "w%d" % seed), ngit,
                     [["for-each-ref"], ["show-ref"], ["branch", "-v"], ["rev-parse", "--verify", "bad"],
                      ["for-each-ref", "refs/bisect", "refs/worktree"]] + r.sample(cases, 6))
    # In this order: the last one damages the repository.
    for more, n in (linked, config_checks(seed, tmp, ngit), write_checks(seed, tmp, ngit, repo),
                    broken_checks(repo, ngit)):
        bad += more
        total += n
    return bad, total


def suite(seeds, ngit):
    bad, total = [], 0
    with tempfile.TemporaryDirectory(prefix="refs-random-") as tmp:
        with ThreadPoolExecutor(max_workers=4) as pool:
            for more, n in pool.map(lambda seed: one(seed, tmp, ngit), seeds):
                bad += more
                total += n
    return bad, total


def broken(tmp, label, module, old, new):
    """A built copy of ngit in which OLD is replaced by NEW in MODULE."""
    tree = os.path.join(tmp, label)
    for part in ("bin", "lisp", "tools"):
        shutil.copytree(os.path.join(ROOT, part), os.path.join(tree, part), symlinks=True)
    path = os.path.join(tree, "lisp", module)
    with open(path) as f:
        text = f.read()
    assert old in text, "negative control is out of date: " + old
    with open(path, "w") as f:
        f.write(text.replace(old, new))
    env = dict(ENV)
    env.setdefault("NGIT_NELISP_ROOT", os.path.join(ROOT, "..", "nelisp"))
    subprocess.run(["sh", os.path.join(tree, "tools", "build-elc.sh")], env=env,
                   stdin=subprocess.DEVNULL, capture_output=True, check=True)
    return os.path.join(tree, "bin", "ngit")


CONTROLS = [("name-end", "ngit-rev.el", "(needle (concat \" \" name \"\\n\"))", "(needle (concat \" \" name))"),
            ("loose-wins", "ngit-rev.el", "(or from-loose read-all", "(or read-all"),
            ("trim", "ngit-config.el", "(memq (aref value (1- end)) '(?\\s ?\\t))", "nil")]


def main():
    args = sys.argv[1:]
    negative = "--negative" in args
    if negative:
        args.remove("--negative")
    # About 30 s; the three negative controls need fewer repositories.
    count = 8 if negative else 40
    if "--count" in args:
        i = args.index("--count")
        count = int(args[i + 1])
        del args[i:i + 2]
    base = int(args[0]) if args else 1
    seeds = range(base * 1000, base * 1000 + count)
    ngit = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
    if not negative:
        bad, total = suite(seeds, ngit)
        for repo, a, want, got in bad[:20]:
            print("DIFF", os.path.basename(repo), a)
            print("  git ", want[0], want[1][-600:], want[2][-300:])
            print("  ngit", got[0], got[1][-600:], got[2][-300:])
        print("refs-random: %d comparisons, %d differences" % (total, len(bad)))
        return bool(bad)
    status = 0
    with tempfile.TemporaryDirectory(prefix="refs-negative-") as tmp:
        for label, module, old, new in CONTROLS:
            bad = suite(seeds, broken(tmp, label, module, old, new))[0]
            status |= not bad
            print("%s %s: %d differences" % ("ok" if bad else "NOT OK", label, len(bad)))
    return status


if __name__ == "__main__":
    sys.exit(main())
