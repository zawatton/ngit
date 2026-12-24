#!/usr/bin/env python3
"""Compare seeded text plumbing cases and trailer messages with Git."""

import os
from pathlib import Path
import random
import resource
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parent.parent
NGIT = ROOT / "bin/ngit"
RNG = random.Random(2473)


def compare(repo, env, args, data=None):
    def run(tool):
        stdin = {"stdin": subprocess.DEVNULL} if data is None else {"input": data}
        result = subprocess.run(
            [tool, *args], cwd=repo, env=env, capture_output=True, **stdin
        )
        return result.returncode, result.stdout, result.stderr

    expected, actual = run("git"), run(NGIT)
    if expected != actual:
        print(f"{args!r}, stdin={data!r}\n  git  {expected!r}\n  ngit {actual!r}")
        return False
    return True


def cases(repo, env):
    # Include invalid names, one-level names, normalization and refspecs.
    components = ["a", "main", "é", "A@b", "@", "x.lock", "a.", ".", ".a",
                  "a..b", "a.locked", " a", "a~", "", "a*b", "*", "a[b", "a\\b", "a\x7f"]
    options = ["--normalize", "--allow-onelevel", "--refspec-pattern"]
    for _ in range(55):
        parts = RNG.choices(components, k=RNG.randint(1, 4))
        args = ["check-ref-format", *RNG.sample(options, RNG.randint(0, len(options)))]
        yield repo, env, args + ["/".join(parts)], None
    for _ in range(10):
        name = RNG.choice(["@", "HEAD", "-x", "topic", "a/b", "@{-1}", "@{-2}", "é", "a..b"])
        yield repo, env, ["check-ref-format", "--branch", name], None

    lines = [b"one", b" # indented", b"# comment", b"// comment", b"", b" ",
             b"; comment", b"\tline  ", b"\r", b"\xff", b"\0data", b"one\t\v\f"]
    for _ in range(45):
        data = b"\n".join(RNG.choices(lines, k=RNG.randint(0, 12)))
        if RNG.choice([True, False]):
            data += b"\n"
        config = RNG.choice([[], ["-c", "core.commentString=//"],
                             ["-c", "core.commentChar=;"], ["-c", "core.commentChar=auto"]])
        mode = RNG.choice([[], ["-c"], ["-s"]])
        yield repo, env, [*config, "stripspace", *mode], data

    paths = ["gone.o", "keep.o", "DIR/", "dir", "dir/a.log", "dir/open.log", "dir/sub/y",
             "deep/x", "deep/", "real/x", "link", "link/", "link/x", "note zz",
             "a\tb.txt", "blank", "foo.xyz", "foo.o/", "tracked.o", "./tracked.o",
             "tracked.o/x", "é", "./dir//sub/y", ".", "../escape", "foo[", "#a"]
    for _ in range(65):
        config = RNG.choice([[], ["-c", "core.ignoreCase=true"],
                             ["-c", "core.quotePath=false"]])
        opts = RNG.choice([[], ["-v"], ["-vn"], ["--no-index", "-vn"]])
        selected = RNG.sample(paths, RNG.randint(1, 4))
        if RNG.choice([True, False]):
            yield repo, env, [*config, "check-ignore", *opts, *selected], None
        else:
            data = ("\0".join(selected) + "\0").encode()
            yield repo, env, [*config, "check-ignore", *opts, "--stdin", "-z"], data

    keys = ["GIT_AUTHOR_IDENT", "GIT_COMMITTER_IDENT", "GIT_DEFAULT_BRANCH", "GIT_EDITOR",
            "GIT_SEQUENCE_EDITOR", "GIT_PAGER", "GIT_ATTR_GLOBAL", "GIT_ATTR_SYSTEM",
            "GIT_CONFIG_GLOBAL", "GIT_CONFIG_SYSTEM", "GIT_SHELL_PATH", "-l", "UNKNOWN"]
    config_values = ["core.editor=ed", "sequence.editor=seq", "core.pager=",
                     "init.defaultBranch=stage", "core.attributesFile=attrs", "test.flag",
                     "test.value=once", "test.value=twice"]
    for _ in range(25):
        config = []
        for value in RNG.sample(config_values, RNG.randint(0, 3)):
            config.extend(["-c", value])
        overrides = dict(env)
        if RNG.choice([True, False]):
            overrides["GIT_CONFIG_NOSYSTEM"] = "0"
        if RNG.choice([True, False]):
            overrides["GIT_ATTR_NOSYSTEM"] = "1"
        yield repo, overrides, [*config, "var", RNG.choice(keys)], None


def trailer_messages(seed, comment):
    rng = random.Random(seed)
    blocks = [
        b"Co-Authored-By: Bob <b@example.org>",
        b"Signed-off-by: Alice <a@example.org>",
        b"Signed-off-by:No space",
        b"(cherry picked from commit 0123456789012345678901234567890123456789)",
        b"Reviewed-by: Carol",
        b"review: Dale",
        b"Note: word",
        b"unstructured text",
        b"more prose",
        comment + b" excluded comment",
        b"  folded value",
        b"\tsecond folded value",
        b"",
        b" \t",
        b"---",
        b"--- patch",
        b"---not-a-divider",
        b"Reviewed-by\t: extra space before separator",
        b"Note% alternate separator",
        b"Note\r: not a trailer",
        b"\r",
    ]
    if comment.lower() != comment:
        blocks.append(comment.lower() + b"ordinary prose")
    for number in range(105):
        lines = rng.choices(blocks, k=rng.randint(1, 10))
        if number % 5 == 0:
            lines.insert(0, blocks[number % 4])
        text = b"\n".join([f"subject {seed}/{number}".encode(), b"", *lines])
        if rng.randrange(3):
            text += b"\n"
        yield text


def compare_trailer_messages(repo, env, work):
    checks = 0
    failures = 0
    modes = [["--parse"], ["--only-trailers"], ["--no-divider", "--parse"]]
    modes.extend([f"--where={where}", "--trailer", "Co-Authored-By: New Person"]
                 for where in ("start", "end", "before", "after"))
    configurations = [
        (b"#", []),
        (b"#", ["-c", "trailer.review.key=Reviewed-by: "]),
        (b"//", ["-c", "core.commentString=#", "-c", "core.commentChar=//"]),
        (b"NOTE ", ["-c", "core.commentString=NOTE ", "-c", "trailer.separators=:%",
                    "-c", "trailer.Note.key=Note: "]),
    ]
    root = Path(work) / "messages"
    root.mkdir()
    files = [root / f"{number}.txt" for number in range(105)]
    for seed, (comment, config) in enumerate(configurations, 1):
        messages = list(trailer_messages(seed, comment))
        for mode in modes:
            args = [*config, "interpret-trailers", "--in-place", *mode]
            results = []
            for tool in ("git", NGIT):
                for file, message in zip(files, messages):
                    file.write_bytes(message)
                result = subprocess.run([tool, *args, *files], cwd=repo, env=env,
                                        stdin=subprocess.DEVNULL, capture_output=True)
                results.append(((result.returncode, result.stdout, result.stderr),
                                [file.read_bytes() for file in files]))
            git_run, git_files = results[0]
            ngit_run, ngit_files = results[1]
            for number, (message, expected, actual) in enumerate(zip(messages, git_files, ngit_files)):
                checks += 1
                if expected != actual or git_run != ngit_run:
                    failures += 1
                    if failures <= 32:
                        print(f"trailer {seed}/{number}, {args!r}, input={message!r}\n"
                              f"  git  {git_run!r} {expected!r}\n"
                              f"  ngit {ngit_run!r} {actual!r}")
    print(f"plumbing random trailers: {checks - failures} passed, {failures} failed "
          f"(420 messages)")
    return failures == 0


def main():
    ceiling = 8388608 * 1024
    soft, hard = resource.getrlimit(resource.RLIMIT_AS)
    limit = min(limit for limit in (ceiling, soft, hard) if limit != resource.RLIM_INFINITY)
    resource.setrlimit(resource.RLIMIT_AS, (limit, hard))
    with tempfile.TemporaryDirectory(prefix=".plumbing-text-random-", dir=ROOT) as work:
        repo = Path(work) / "repo"
        home = Path(work) / "home"
        home.mkdir()
        env = {key: val for key, val in os.environ.items() if not key.startswith("GIT_")}
        env.update(
            HOME=str(home), XDG_CONFIG_HOME=str(home / ".config"), LC_ALL="C.UTF-8",
            GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_SYSTEM=str(home / "system-config"),
            GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.org",
            GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.org",
            GIT_AUTHOR_DATE="1700000000 +0900", GIT_COMMITTER_DATE="1700000000 +0900",
            GIT_EDITOR="true", GIT_PAGER="cat",
        )

        def git(*args):
            subprocess.run(["git", "-C", repo, *args], check=True, env=env,
                           stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL)

        repo.mkdir()
        git("init", "-q", "-b", "main", "--template=")
        (repo / "dir/sub").mkdir(parents=True)
        (repo / "real").mkdir()
        (repo / "link").symlink_to("real", target_is_directory=True)
        (repo / "tracked.o").write_bytes(b"bytes\n")
        (repo / ".gitignore").write_bytes(
            b"\xef\xbb\xbf# BOM\n\n*.o\n!keep.o\n/deep/\nDIR/\nnote\\ zz\n"
            b"a*.txt\n\\#a\nfoo[\n"
        )
        (repo / "dir/.gitignore").write_bytes(b"*.log\n!open.log\nsub/\n")
        (repo / ".git/info").mkdir(exist_ok=True)
        (repo / ".git/info/exclude").write_bytes(b"# comment\n\n*.xyz\n")
        git("add", "-f", "tracked.o")
        git("commit", "-qm", "initial")
        git("checkout", "-qb", "topic")
        git("checkout", "-q", "main")
        results = [compare(*case) for case in cases(repo, env)]
        trailers_ok = compare_trailer_messages(repo, env, work)
    print(f"plumbing text random: {sum(results)} passed, {len(results) - sum(results)} failed")
    return int(not (all(results) and trailers_ok))


if __name__ == "__main__":
    raise SystemExit(main())
