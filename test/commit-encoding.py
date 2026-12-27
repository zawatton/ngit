#!/usr/bin/env python3
"""Compare ngit with git on commits written in other encodings than UTF-8.

usage: commit-encoding.py [WORD]   # only the cases that contain WORD

A repository with commits in several encodings, with a wrong or unknown
encoding name, with invalid bytes and without the header is built for
SHA-1 and SHA-256.  Reading commands must give the same output, errors and
status.  Each "SETUP | COMMAND" line runs COMMAND in two copies of the
repository and compares the output and the commits written as well.
NGIT names another ngit to test.
"""
import os, shlex, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NGIT = os.environ.get("NGIT", os.path.join(ROOT, "bin", "ngit"))
ENV = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
ENV.update(LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x", GIT_COMMITTER_NAME="c",
           GIT_COMMITTER_EMAIL="c@x", GIT_AUTHOR_DATE="1700000000 +0900",
           GIT_COMMITTER_DATE="1700000000 +0900", GIT_OPTIONAL_LOCKS="0", GIT_PAGER="cat",
           GIT_EDITOR="true", GIT_SEQUENCE_EDITOR="true", J="日本表", S="été")

JA = "件名 日本表\n続きの行\n\n本文 ソ能\n二行目\n"
LA = "Sujet été\n\nCorps à côté\n"
# (branch, declared encoding, codec of the bytes, message, author)
COMMITS = [
    ("utf", None, "utf-8", JA, "作者"),
    ("sjis", "Shift_JIS", "cp932", JA, "表能"),
    ("eucjp", "EUC-JP", "euc_jp", JA, "作者"),
    ("jis", "ISO-2022-JP", "iso2022_jp", JA, "日本"),
    ("latin", "ISO-8859-1", "latin-1", LA, "René"),
    ("latin2", "latin-1", "latin-1", LA, "René"),
    ("cp", "CP1252", "cp1252", "Prix 5€ “cité”\n\nfin\n", "Zoë"),
    ("lower", "utf8", "utf-8", LA, "René"),
    ("wrong", "UTF-8", "cp932", JA, "作者"),
    ("unknown", "x-nothing", "latin-1", LA, "René"),
    ("invalid", "EUC-JP", "latin-1", LA, "René"),
    ("bare", None, "latin-1", LA, "René"),
]


def run(args, cwd, env=ENV, data=None):
    done = subprocess.run(args, cwd=cwd, env=env, input=data,
                          stdin=None if data is not None else subprocess.DEVNULL,
                          capture_output=True, timeout=60)
    return done.returncode, done.stdout, done.stderr


def git(repo, *args, data=None):
    code, out, err = run(["git", *args], repo, data=data)
    if code:
        raise RuntimeError("git %s: %s" % (" ".join(args), err.decode(errors="replace")))
    return out.strip()


def build(repo, algo):
    git(os.path.dirname(repo), "init", "-q", "-b", "main", "--object-format=" + algo, repo)
    with open(os.path.join(repo, "f"), "w") as out:
        out.write("base\n")
    git(repo, "add", "f")
    git(repo, "commit", "-qm", "base")
    base = head = git(repo, "rev-parse", "HEAD")
    blob_lines = b"base\n"
    for i, (name, enc, codec, message, author) in enumerate(COMMITS):
        blob_lines += name.encode() + b"\n"
        blob = git(repo, "hash-object", "-w", "--stdin", data=blob_lines)
        tree = git(repo, "mktree", data=b"100644 blob " + blob + b"\tf\n")
        ident = b" <a@x> %d +0900\n" % (1700000001 + i)
        body = (b"tree " + tree + b"\nparent " + head + b"\nauthor " + author.encode(codec) + ident
                + b"committer " + author.encode(codec) + ident
                + (b"encoding " + enc.encode() + b"\n" if enc else b"")
                + b"\n" + message.encode(codec))
        head = git(repo, "hash-object", "-t", "commit", "-w", "--stdin", "--literally", data=body)
        git(repo, "update-ref", "refs/heads/" + name, head.decode())
        # A side branch of one commit on the base, to merge, pick and revert.
        other = git(repo, "mktree",
                    data=b"100644 blob " + git(repo, "rev-parse", "HEAD:f") + b"\tf\n100644 blob "
                    + blob + b"\tg-" + name.encode() + b"\n")
        side = git(repo, "hash-object", "-t", "commit", "-w", "--stdin", "--literally",
                   data=body.replace(b"tree " + tree, b"tree " + other)
                   .replace(body.split(b"\n")[1], b"parent " + base))
        git(repo, "update-ref", "refs/heads/s-" + name, side.decode())
    git(repo, "update-ref", "refs/heads/main", head.decode())
    git(repo, "reset", "-q", "--hard")
    git(repo, "notes", "add", "-m", "note 日本", "sjis")
    git(repo, "tag", "-a", "-m", "tag 日本", "ann", "sjis")
    git(repo, "update-ref", "--create-reflog", "-m", "moved", "refs/heads/logged", "sjis")


READ = """
log --encoding=ISO-2022-JP --format=%h|%cn|%s|%b
log --encoding=iso-2022-jp --oneline
show -s --encoding=ISO-2022-JP sjis
show -s --encoding=ISO-2022-JP --format=%B utf
log --format=%<(9,trunc)%s|%<(10,ltrunc)%s|%<(9,mtrunc)%s|%w(9,1,2)%b jis
log
log --oneline
log -3 --stat
log --pretty=short
log --pretty=full
log --pretty=fuller
log --pretty=raw
log --pretty=email
log --pretty=reference
log --format=%h|%e|%an|%cn|%s|%f
log --format=%B%x00%b
# ngit wraps and truncates double-width text unlike git, encoding or not.
log -1 --format=%<(14,trunc)%s|%>(12)%an| latin
log -1 --format=%w(40,2,4)%b latin
log --graph --oneline --decorate
log --encoding=EUC-JP
log --encoding=Shift_JIS --pretty=raw
log --encoding=ISO-8859-1
log --encoding=latin1 --format=%e:%s:%an:é
log --encoding=UTF-8
log --encoding=utf8 --oneline
log --encoding=bogus
log --encoding=bogus --format=%s
log --encoding=none
log --encoding=none --pretty=raw
log --encoding=none --format=%e:%s
log --encoding=CP1252 --oneline
log --encoding EUC-JP --oneline
-c i18n.logOutputEncoding=EUC-JP log
-c i18n.logOutputEncoding=EUC-JP log --format=%s
-c i18n.commitEncoding=Shift_JIS log --oneline
-c i18n.commitEncoding=Shift_JIS -c i18n.logOutputEncoding=utf-8 log --oneline
log --grep=日本 --format=%h
log --grep=été --format=%h
log --author=René --format=%h
log --committer=作者 --format=%h
log --grep=日本 --encoding=none --format=%h
log -g logged
log -p -1 sjis
show sjis
show -s latin
show --format=%an:%s eucjp
show ann
show --encoding=EUC-JP -s sjis
rev-list --pretty main
rev-list --oneline main
rev-list --pretty=raw main
rev-list --format=%an:%s:%e main
rev-list --encoding=EUC-JP --pretty main
diff-tree --pretty -r sjis
diff-tree -v -s latin
diff-tree --pretty=raw -s eucjp
diff-tree --encoding=EUC-JP --pretty -s sjis
shortlog main
shortlog -sne main
shortlog -c -s main
shortlog --group=format:%s -s main
shortlog --encoding=EUC-JP main
format-patch -3 --stdout sjis
format-patch -2 --stdout latin
format-patch -1 --stdout --cover-letter sjis
format-patch -1 --stdout --encoding=EUC-JP sjis
-c i18n.logOutputEncoding=ISO-8859-1 format-patch -2 --stdout latin
blame f
blame --porcelain f
blame --line-porcelain f
blame --encoding=EUC-JP --line-porcelain f
blame --encoding=none f
reflog logged
reflog show --format=%s logged
branch -v
branch -vv
for-each-ref --format=%(subject)|%(authorname)|%(contents) refs/heads
tag -n3
describe --all --long sjis
name-rev sjis
cat-file -p sjis
log -1 --format=%s :/日本
merge-base sjis latin
"""

WRITE = """
: | -c i18n.commitEncoding=ISO-2022-JP commit --allow-empty -m "m $J"
: | -c i18n.commitEncoding=ISO-2022-JP cherry-pick s-sjis
: | -c i18n.commitEncoding=ISO-2022-JP cherry-pick sjis
: | commit --allow-empty -m "m $J"
: | -c i18n.commitEncoding=Shift_JIS commit --allow-empty -m "m $J"
: | -c i18n.commitEncoding=utf8 commit --allow-empty -m "m $J"
printf 'F \\223\\372\\n' >msg | commit --allow-empty -F msg
printf 'F \\223\\372\\n' >msg | -c i18n.commitEncoding=Shift_JIS commit --allow-empty -F msg
git reset -q --hard sjis | commit --amend --no-edit --allow-empty
git reset -q --hard latin | commit --amend --no-edit --allow-empty
git reset -q --hard sjis | -c i18n.commitEncoding=EUC-JP commit --amend --no-edit --allow-empty
git reset -q --hard sjis | commit --amend -m again --allow-empty
git reset -q --hard unknown | commit --amend --no-edit --allow-empty
: | commit -C sjis --allow-empty
: | -c i18n.commitEncoding=EUC-JP commit -C sjis --allow-empty
: | commit -c latin --allow-empty
echo z >>f; git add f | commit --fixup=sjis
echo z >>f; git add f | commit --squash=latin -m more
echo z >>f | stash
git reset -q --hard sjis; echo z >>f | stash
git reset -q --hard base | cherry-pick s-sjis
git reset -q --hard base | -c i18n.commitEncoding=EUC-JP cherry-pick s-sjis
git reset -q --hard base | cherry-pick -x s-latin
git reset -q --hard base | -c i18n.commitEncoding=EUC-JP cherry-pick s-utf
git reset -q --hard base; git cherry-pick s-sjis >/dev/null | revert --no-edit HEAD
git reset -q --hard s-sjis | -c i18n.commitEncoding=EUC-JP revert --no-edit HEAD
git reset -q --hard base; git commit -q --allow-empty -m o | merge --no-edit s-sjis
git reset -q --hard base; git commit -q --allow-empty -m o | merge --log --no-edit s-sjis
git reset -q --hard base; git commit -q --allow-empty -m o | -c i18n.commitEncoding=EUC-JP merge --log --no-edit s-sjis
git reset -q --hard base; git commit -q --allow-empty -m o | -c i18n.commitEncoding=Shift_JIS merge -m "mm $J" s-latin
git reset -q --hard s-sjis | rebase main
git reset -q --hard s-latin | -c i18n.commitEncoding=EUC-JP rebase utf
git reset -q --hard base; git format-patch -1 --stdout s-sjis >p | am p
git reset -q --hard base; git format-patch -1 --stdout s-sjis >p | -c i18n.commitEncoding=EUC-JP am p
git reset -q --hard base; git format-patch -1 --stdout s-latin >p | -c i18n.commitEncoding=ISO-8859-1 am p
: | commit-tree -m "ct $J" HEAD^{tree}
: | -c i18n.commitEncoding=Shift_JIS commit-tree -m "ct $J" HEAD^{tree}
: | -c i18n.commitEncoding=Shift_JIS tag -f -m "tg $J" tt HEAD
: | -c i18n.commitEncoding=Shift_JIS notes add -m "n $J" HEAD
: | reset --hard sjis
: | checkout --detach latin
git checkout -q --detach sjis | checkout main
: | switch --detach sjis
: | worktree add ../wt --detach sjis
: | branch -f moved sjis
git reset -q --hard base; git commit -q --allow-empty -m o | merge --no-ff --no-commit s-sjis
git reset -q --hard sjis; echo z >>f; git stash -q | stash list
git reset -q --hard base; echo x >g-sjis; git add g-sjis; git commit -qm o | cherry-pick s-sjis
git reset -q --hard base; echo x >g-sjis; git add g-sjis; git commit -qm o | merge s-sjis
git reset -q --hard base; echo x >g-latin; git add g-latin; git commit -qm o; git checkout -q s-latin | rebase main
git reset -q --hard base; echo x >g-sjis; git add g-sjis; git commit -qm o; git checkout -q s-sjis; git rebase main >/dev/null 2>&1 | status
git bisect start -q sjis base | bisect good
: | bisect start sjis base
: | -c i18n.logOutputEncoding=EUC-JP reset --hard sjis
: | -c i18n.logOutputEncoding=EUC-JP checkout --detach sjis
: | -c i18n.logOutputEncoding=EUC-JP commit --allow-empty -m "m $J"
git checkout -q sjis; git branch -q up HEAD~1; git branch -q -u up | status
: | branch -d s-sjis
: | branch -D s-sjis
"""

STATE = ("git for-each-ref; git cat-file commit HEAD; git cat-file -p HEAD^ 2>/dev/null; "
         "git cat-file -p HEAD^2 2>/dev/null; git cat-file -p tt 2>/dev/null; "
         "git cat-file -p stash 2>/dev/null; git cat-file -p stash^2 2>/dev/null; "
         "git cat-file -p refs/notes/commits; git reflog --format=%gs -3; cat .git/MERGE_MSG g-* 2>/dev/null")


def quoted(line):
    """The arguments of a table line: formats hold shell metacharacters."""
    if '"' in line:
        return [w.replace("$J", ENV["J"]) for w in shlex.split(line)]
    return line.split(" ")


def differ(label, want, got):
    lines = 0
    for w, g in zip(want[1:], got[1:]):
        a, b = w.split(b"\n"), g.split(b"\n")
        lines += sum(x != y for x, y in zip(a, b)) + abs(len(a) - len(b))
    if want == got:
        return None
    first = next(((x, y) for w, g in zip(want[1:], got[1:])
                  for x, y in zip(w.split(b"\n"), g.split(b"\n")) if x != y), ("", ""))
    return "%s: status %d/%d, %d lines; %r / %r" % (label, want[0], got[0], lines,
                                                    first[0][:70], first[1][:70]), lines


def main():
    word = sys.argv[1] if len(sys.argv) > 1 else ""
    jobs = max(1, len(os.sched_getaffinity(0)))
    with tempfile.TemporaryDirectory() as tmp:
        cases = []
        for algo in ("sha1", "sha256"):
            repo = os.path.join(tmp, algo)
            build(repo, algo)

            def read(line, repo=repo, algo=algo):
                args = quoted(line)
                return differ(algo + " " + line, run(["git", *args], repo), run([NGIT, *args], repo))

            def write(line, repo=repo, algo=algo):
                setup, command = line.split(" | ")
                results = []
                box = tempfile.mkdtemp(dir=tmp)
                for tool in ("git", NGIT):
                    work = os.path.join(box, "w")
                    shutil.copytree(repo, work)
                    run(["bash", "-c", setup], work)
                    code, out, err = run([tool, *quoted(command)], work)
                    state = run(["bash", "-c", STATE], work)[1]
                    results.append((code, out, err, state))
                    for path in (work, os.path.join(box, "wt")):
                        shutil.rmtree(path, ignore_errors=True)
                return differ(algo + " " + line, *results)

            cases += [(read, line) for line in READ.strip().split("\n") if not line.startswith("#")]
            cases += [(write, line) for line in WRITE.strip().split("\n")]
        cases = [(f, line) for f, line in cases if word in line]
        with ThreadPoolExecutor(jobs) as pool:
            failures = [r for r in pool.map(lambda case: case[0](case[1]), cases) if r]
    for text, _ in failures[:int(os.environ.get("SHOW", "200"))]:
        print("FAIL", text)
    print("commit-encoding: %d cases, %d passed, %d failed, %d differing lines"
          % (len(cases), len(cases) - len(failures), len(failures), sum(n for _, n in failures)))
    return bool(failures)


if __name__ == "__main__":
    sys.exit(main())
