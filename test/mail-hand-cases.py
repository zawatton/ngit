#!/usr/bin/env python3
"""Manual-derived mail command cases compared with Git 2.47.3."""
import argparse
import os
import shutil
import subprocess
import sys

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_DATE="2001-02-03T04:05:06+0000",
           GIT_COMMITTER_DATE="2001-02-03T04:05:06+0000")
GIT = os.environ.get("GIT_REF", "git")


def run(argv, cwd, data=None):
    p = subprocess.run(argv, cwd=cwd, env=ENV, input=data,
                       stdin=subprocess.DEVNULL if data is None else None,
                       capture_output=True, timeout=30)
    # git ends this message with the error its last system call left.
    err = p.stderr
    at = err.find(b"EOF before reading tar header: ")
    return p.returncode, p.stdout, err if at < 0 else err[:at] + b"EOF before reading tar header\n"


def fresh():
    p = subprocess.run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'],
                       env=ENV, capture_output=True, check=True)
    return p.stdout.decode().strip()


def snapshot(git, root):
    records = []
    for args in (["rev-parse", "HEAD"], ["show-ref"], ["ls-files", "--stage"],
                 ["cat-file", "--batch-all-objects", "--batch-check"]):
        records.append(run([git] + args, root))
    out = []
    for base, dirs, files in os.walk(root):
        dirs[:] = sorted(d for d in dirs if d != ".git")
        for name in sorted(files):
            path = os.path.join(base, name)
            rel = os.path.relpath(path, root)
            if os.path.islink(path):
                out.append((rel, b"LINK:" + os.readlink(path).encode()))
            else:
                with open(path, "rb") as f:
                    out.append((rel, f.read()))
    return tuple(records), tuple(out)


def cases():
    c = []
    def add(label, argv, feed="none", config=()):
        c.append((label, argv, feed, tuple(config)))
    for name in ("mailsplit", "mailinfo", "patch-id", "get-tar-commit-id",
                 "quiltimport", "am", "apply", "format-patch"):
        add(name + " help", [name, "-h"])
        add(name + " unknown option", [name, "--mail-hand-unknown"])
    for label, args, feed in [
        ("mailsplit stdin", ["mailsplit", "-oout"], "mbox"),
        ("mailsplit dash", ["mailsplit", "-oout", "--", "-"], "mbox"),
        ("mailsplit legacy", ["mailsplit", "out"], "mbox"),
        ("mailsplit legacy dash", ["mailsplit", "out", "-"], "mbox"),
        ("mailsplit d3", ["mailsplit", "-d3", "-oout"], "mbox"),
        ("mailsplit d9", ["mailsplit", "-d9", "-oout"], "mbox"),
        ("mailsplit f0", ["mailsplit", "-f0", "-oout"], "mbox"),
        ("mailsplit f2", ["mailsplit", "-f2", "-oout"], "mbox"),
        ("mailsplit keep-cr", ["mailsplit", "--keep-cr", "-oout"], "mbox"),
        ("mailsplit mboxrd", ["mailsplit", "--mboxrd", "-oout"], "mbox"),
        ("mailsplit allow-single", ["mailsplit", "-b", "-oout"], "single"),
        ("mailsplit missing input", ["mailsplit", "-oout", "gone"] , "none"),
        ("mailsplit missing output", ["mailsplit", "-ono"], "mbox"),
        ("mailsplit terminator", ["mailsplit", "-oout", "--", "box"], "file"),
    ]:
        add(label, args, feed)
    for label, args in [
        ("mailinfo default", ["mailinfo", "msg", "patch"]),
        ("mailinfo keep subject", ["mailinfo", "-k", "msg", "patch"]),
        ("mailinfo bracket subject", ["mailinfo", "-b", "msg", "patch"]),
        ("mailinfo message id", ["mailinfo", "-m", "msg", "patch"]),
        ("mailinfo utf8", ["mailinfo", "-u", "msg", "patch"]),
        ("mailinfo no recode", ["mailinfo", "-n", "msg", "patch"]),
        ("mailinfo scissors", ["mailinfo", "--scissors", "msg", "patch"]),
        ("mailinfo no scissors", ["mailinfo", "--no-scissors", "msg", "patch"]),
        ("mailinfo encoding", ["mailinfo", "--encoding", "UTF-8", "msg", "patch"]),
        ("mailinfo quoted cr strip", ["mailinfo", "--quoted-cr=strip", "msg", "patch"]),
        ("mailinfo quoted cr warn", ["mailinfo", "--quoted-cr=warn", "msg", "patch"]),
        ("mailinfo missing args", ["mailinfo", "--encoding"]),
    ]:
        add(label, args, "mail")
    for label, args, cfg in [
        ("patch-id default", ["patch-id"], ()),
        ("patch-id stable", ["patch-id", "--stable"], ()),
        ("patch-id unstable", ["patch-id", "--unstable"], ()),
        ("patch-id verbatim", ["patch-id", "--verbatim"], ()),
        ("patch-id stable config", ["patch-id"], ("patchid.stable", "true")),
        ("patch-id verbatim config", ["patch-id"], ("patchid.verbatim", "true")),
        ("patch-id abbreviated", ["patch-id", "--sta"], ()),
    ]:
        add(label, args, "multi-patch", [cfg] if cfg else ())
    for mode, option in (("unstable", "--unstable"), ("stable", "--stable"),
                         ("verbatim", "--verbatim")):
        add("patch-id binary " + mode, ["patch-id", option], "binary-patch")
        add("patch-id binary git patch " + mode, ["patch-id", option], "git-binary-patch")
    add("patch-id sha256", ["patch-id", "--stable"], "sha256-patch")
    add("tar empty", ["get-tar-commit-id"], "none")
    add("tar non archive", ["get-tar-commit-id"], "plain")
    for label, args in [
        ("quilt dry run", ["quiltimport", "-n", "--patches=patches", "--series=series"]),
        ("quilt author", ["quiltimport", "--author=Person <p@example.test>", "--patches=patches", "--series=series"]),
        ("quilt keep non patch", ["quiltimport", "--keep-non-patch", "--patches=patches", "--series=series"]),
        ("quilt no dry run", ["quiltimport", "--no-dry-run", "--patches=patches", "--series=series"]),
        ("quilt no keep non patch", ["quiltimport", "--no-keep-non-patch", "--patches=patches", "--series=series"]),
        ("quilt missing series", ["quiltimport", "--series=gone"]),
        ("quilt missing patch", ["quiltimport", "--patches=patches", "--series=series"]),
    ]:
        add(label, args, "none")
    for label, opts in [
        ("am 3way", ["--3way"]), ("am no 3way", ["--no-3way"]),
        ("am interactive", ["-i"]), ("am no verify", ["--no-verify"]),
        ("am verify", ["--verify"]), ("am signoff", ["--signoff"]),
        ("am utf8", ["--utf8"]), ("am no utf8", ["--no-utf8"]),
        ("am keep", ["--keep"]), ("am ignore date", ["--ignore-date"]),
        ("am committer date", ["--committer-date-is-author-date"]),
        ("am quoted cr", ["--quoted-cr=strip"]), ("am scissors", ["--scissors"]),
        ("am message id", ["--message-id"]), ("am show patch", ["--show-current-patch=diff"]),
        ("am directory", ["--directory=sub"]), ("am exclude", ["--exclude=f"]),
        ("am include", ["--include=f"]), ("am continue", ["--continue"]),
        ("am skip", ["--skip"]), ("am abort", ["--abort"]), ("am quit", ["--quit"]),
        ("am keep non patch", ["--keep-non-patch"]), ("am no keep non patch", ["--no-keep-non-patch"]),
        ("am keep cr", ["--keep-cr"]), ("am no keep cr", ["--no-keep-cr"]),
        ("am whitespace", ["--whitespace=nowarn"]), ("am ignore space change", ["--ignore-space-change"]),
        ("am ignore whitespace", ["--ignore-whitespace"]), ("am patch format", ["--patch-format=mbox"]),
        ("am reject", ["--reject"]), ("am resolve", ["--resolved"]),
        ("am retry", ["--retry"]), ("am allow empty", ["--allow-empty"]),
        ("am empty keep", ["--empty=keep"]), ("am rerere", ["--rerere-autoupdate"]),
        ("am no rerere", ["--no-rerere-autoupdate"]), ("am gpg sign", ["--no-gpg-sign"]),
        ("am resolve message", ["--resolvemsg=resolved"]), ("am context", ["-C1"]),
        ("am strip one", ["-p1"]),
    ]:
        add(label, ["am"] + opts, "mail-patch")
    for label, opts in [
        ("apply check", ["--check"]), ("apply index", ["--index"]),
        ("apply cached", ["--cached"]), ("apply reverse", ["--reverse"]),
        ("apply recount", ["--recount"]), ("apply inaccurate eof", ["--inaccurate-eof"]),
        ("apply zero context", ["--unidiff-zero"]), ("apply directory", ["--directory=sub"]),
        ("apply exclude", ["--exclude=g"]), ("apply include", ["--include=f"]),
        ("apply no add", ["--no-add"]), ("apply reject", ["--reject"]),
        ("apply stat", ["--stat"]), ("apply numstat", ["--numstat"]),
        ("apply summary", ["--summary"]), ("apply binary", ["--binary"]),
        ("apply threeway", ["--3way"]), ("apply whitespace", ["--whitespace=fix"]),
        ("apply prefix value", ["--excl", "g"]), ("apply ambiguous", ["--no-a"]),
        ("apply add", ["--add"]), ("apply intent to add", ["--intent-to-add"]),
        ("apply unsafe paths", ["--unsafe-paths"]), ("apply no unsafe paths", ["--no-unsafe-paths"]),
        ("apply no apply", ["--no-apply", "--stat"]), ("apply ours", ["--3way", "--ours"]),
        ("apply theirs", ["--3way", "--theirs"]), ("apply union", ["--3way", "--union"]),
        ("apply fake ancestor", ["--3way", "--build-fake-ancestor=ancestor"]),
        ("apply nul numstat", ["--numstat", "-z"]), ("apply context", ["-C1"]),
        ("apply p0", ["-p0"]), ("apply p1", ["-p1"]),
        ("apply ignore space change", ["--ignore-space-change"]),
        ("apply ignore whitespace", ["--ignore-whitespace"]),
        ("apply no overlap", ["--no-allow-overlap"]), ("apply overlap", ["--allow-overlap"]),
        ("apply verbose", ["--verbose"]), ("apply quiet", ["--quiet"]),
        ("apply no empty", ["--no-allow-empty"]), ("apply allow empty", ["--allow-empty"]),
        ("apply no check", ["--no-check"]),
        ("apply short prefix ambiguity", ["--i"]),
        ("apply terminator", ["--"]),
    ]:
        add(label, ["apply"] + opts + ["delta.diff"], "none")
    for label, opts in [
        ("format stdout", ["--stdout"]), ("format cover", ["--cover-letter"]),
        ("format no cover", ["--no-cover-letter"]), ("format numbered", ["--numbered"]),
        ("format no numbered", ["--no-numbered"]), ("format signoff", ["--signoff"]),
        ("format reroll", ["--reroll-count=2"]), ("format from", ["--from"]),
        ("format to", ["--to=p@example.test"]), ("format cc", ["--cc=q@example.test"]),
        ("format subject", ["--subject-prefix=CHANGE"]), ("format start number", ["--start-number=4"]),
        ("format suffix", ["--suffix=.mail"]), ("format numbered files", ["--numbered-files"]),
        ("format thread", ["--thread"]), ("format no thread", ["--no-thread"]),
        ("format attach", ["--attach"]), ("format inline", ["--inline"]),
        ("format binary", ["--binary"]), ("format full index", ["--full-index"]),
        ("format zero commit", ["--zero-commit"]), ("format signature", ["--signature=SIG"]),
        ("format no signature", ["--no-signature"]), ("format keep subject", ["--keep-subject"]),
        ("format quiet", ["--quiet"]), ("format output directory", ["--output-directory=out"]),
        ("format range diff", ["--range-diff=HEAD~1..HEAD"]),
        ("format filename length", ["--filename-max-length=80"]),
        ("format rfc", ["--rfc"]), ("format cover description", ["--cover-from-description=auto"]),
        ("format description file", ["--description-file=description"]),
        ("format no stat", ["-p"]), ("format header", ["--add-header=X-Test: yes"]),
        ("format in reply to", ["--in-reply-to=<m@example.test>"]),
        ("format from identity", ["--from=A <a@example.test>"]),
        ("format attach boundary", ["--attach=BOUNDARY"]),
        ("format inline boundary", ["--inline=BOUNDARY"]),
        ("format thread style", ["--thread=shallow"]),
        ("format base", ["--base=HEAD~1"]),
        ("format signature file", ["--signature-file=description"]),
        ("format progress", ["--progress"]),
        ("format interdiff", ["--interdiff=HEAD~1"]),
        ("format creation factor", ["--creation-factor=80"]),
        ("format in body from", ["--force-in-body-from"]),
    ]:
        add(label, ["format-patch"] + opts + ["HEAD~1..HEAD"], "none")
    return c


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("ngit")
    ap.add_argument("--list", action="store_true")
    ap.add_argument("--keep", action="store_true")
    ap.add_argument("--only", help="run cases whose label starts with this text")
    a = ap.parse_args()
    table = cases()
    if a.only:
        table = [case for case in table if case[0].startswith(a.only)]
    if a.list:
        for i, (label, argv, feed, cfg) in enumerate(table, 1):
            print(f"{i:03d}\t{label}\t{' '.join(argv)}\t{feed}")
        print(f"hand cases: {len(table)}")
        return 0
    ngit = os.path.abspath(a.ngit)
    top = fresh()
    template = os.path.join(top, "template")
    os.mkdir(template)
    run([GIT, "init", "-q"], template)
    run([GIT, "config", "user.name", "A"], template)
    run([GIT, "config", "user.email", "a@example.test"], template)
    with open(os.path.join(template, "f"), "wb") as f:
        f.write(b"base\nkeep\n")
    run([GIT, "add", "-A"], template)
    run([GIT, "commit", "-qm", "base"], template)
    with open(os.path.join(template, "f"), "wb") as f:
        f.write(b"base\nchanged\n")
    with open(os.path.join(template, "g"), "wb") as f:
        f.write(b"new file\n")
    with open(os.path.join(template, "caf\u00e9\tfile"), "wb") as f:
        f.write(b"quoted UTF-8 path\n")
    run([GIT, "add", "-A"], template)
    run([GIT, "commit", "-qm", "change"], template)
    _, delta, _ = run([GIT, "diff", "--binary", "HEAD~1", "HEAD"], template)
    _, mail_patch, _ = run([GIT, "format-patch", "--stdout", "-1", "HEAD"], template)
    _, multi_patch, _ = run([GIT, "log", "-p", "--format=fuller", "-2"], template)
    binary_template = os.path.join(top, "template-binary")
    os.mkdir(binary_template)
    run([GIT, "init", "-q"], binary_template)
    run([GIT, "config", "user.name", "A"], binary_template)
    run([GIT, "config", "user.email", "a@example.test"], binary_template)
    with open(os.path.join(binary_template, "bin"), "wb") as f:
        f.write(b"base\x00one\n")
    run([GIT, "add", "-A"], binary_template)
    run([GIT, "commit", "-qm", "binary base"], binary_template)
    with open(os.path.join(binary_template, "bin"), "wb") as f:
        f.write(b"changed\x00two\n")
    with open(os.path.join(binary_template, "new-bin"), "wb") as f:
        f.write(b"added\x00three\n")
    run([GIT, "add", "-A"], binary_template)
    run([GIT, "commit", "-qm", "binary change"], binary_template)
    _, binary_patch, _ = run([GIT, "log", "-p", "--format=fuller", "-2"], binary_template)
    _, git_binary_patch, _ = run([GIT, "log", "--binary", "-p", "--format=fuller", "-2"], binary_template)
    sha_template = os.path.join(top, "template-sha256")
    os.mkdir(sha_template)
    run([GIT, "init", "-q", "--object-format=sha256"], sha_template)
    run([GIT, "config", "user.name", "A"], sha_template)
    run([GIT, "config", "user.email", "a@example.test"], sha_template)
    with open(os.path.join(sha_template, "f"), "wb") as f:
        f.write(b"base\nkeep\n")
    run([GIT, "add", "-A"], sha_template)
    run([GIT, "commit", "-qm", "base"], sha_template)
    with open(os.path.join(sha_template, "f"), "wb") as f:
        f.write(b"base\nchanged\n")
    run([GIT, "add", "-A"], sha_template)
    run([GIT, "commit", "-qm", "change"], sha_template)
    _, sha256_patch, _ = run([GIT, "log", "-p", "--format=fuller", "-2"], sha_template)
    mbox = (b"From sender Tue Feb  1 12:00:00 2022\nSubject: first\n\nbody\n"
            b"From sender Tue Feb  1 12:00:01 2022\nSubject: second\n\n>From quoted\n")
    sources = {"none": None, "mbox": mbox, "single": b"Subject: one\n\nbody\n",
               "file": None, "mail": b"From: A <a@example.test>\nSubject: test\n\nbody\n",
               "multi-patch": multi_patch, "plain": b"not a tar archive\n",
               "binary-patch": binary_patch, "git-binary-patch": git_binary_patch,
               "sha256-patch": sha256_patch, "mail-patch": mail_patch}
    failures = 0
    for i, (label, argv, feed, cfg) in enumerate(table, 1):
        results, states = [], []
        for tool, short in ((GIT, "g"), (ngit, "n")):
            folder = os.path.join(top, f"{i:03d}-{short}")
            fixture = (sha_template if feed == "sha256-patch" else
                       binary_template if feed in ("binary-patch", "git-binary-patch") else template)
            shutil.copytree(fixture, folder)
            os.mkdir(os.path.join(folder, "out"))
            with open(os.path.join(folder, "delta.diff"), "wb") as f:
                f.write(delta)
            with open(os.path.join(folder, "box"), "wb") as f:
                f.write(mbox)
            os.makedirs(os.path.join(folder, "patches"), exist_ok=True)
            with open(os.path.join(folder, "patches", "001.patch"), "wb") as f:
                f.write(mail_patch)
            with open(os.path.join(folder, "series"), "w") as f:
                f.write("001.patch -p1 # hand case\n")
            target = "HEAD~1" if argv[0] in ("apply", "am", "quiltimport") else "HEAD"
            run([GIT, "reset", "-q", "--hard", target], folder)
            for key, value in cfg:
                run([GIT, "config", key, value], folder)
            data = sources.get(feed)
            if feed == "file":
                data = None
            result = run([tool] + argv, folder, data)
            results.append(result)
            states.append(snapshot(GIT, folder))
        if results[0] != results[1] or states[0] != states[1]:
            failures += 1
            print(f"case {i:03d} {label}: diff status={results[0][0]}/{results[1][0]} out={results[0][1] == results[1][1]} err={results[0][2] == results[1][2]} files={states[0] == states[1]}")
            if results[0] != results[1]:
                print("  git:", tuple(x[:220] if isinstance(x, bytes) else x for x in results[0]))
                print("  ngit:", tuple(x[:220] if isinstance(x, bytes) else x for x in results[1]))
            if a.keep:
                print("  repo records equal:", states[0][0] == states[1][0],
                      "worktree equal:", states[0][1] == states[1][1])
    print(f"hand cases {len(table)} differences {failures}")
    if a.keep:
        print("kept", top)
    else:
        shutil.rmtree(top, ignore_errors=True)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
