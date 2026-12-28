#!/usr/bin/env python3
"""Compare blame/annotate manual-option cases against Git 2.47.3."""
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile


def run(argv, cwd, stdin=None):
    env = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
               GIT_CONFIG_NOSYSTEM="1")
    p = subprocess.run([sys.executable, "/tmp/reap.py", *argv], cwd=cwd, env=env,
                       input=stdin, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    stderr = re.sub(rb"reap.py: collected \d+ orphans\n", b"", p.stderr)
    return p.returncode, p.stdout, stderr


def snapshot(root):
    out = {}
    for path in pathlib.Path(root).rglob("*"):
        if ".git" not in path.parts and path.is_file():
            out[str(path.relative_to(root))] = path.read_bytes()
    return out


def main():
    if len(sys.argv) != 2:
        print("usage: blame-move-manual.py NGIT", file=sys.stderr)
        return 2
    ngit = os.path.abspath(sys.argv[1])
    root = tempfile.mkdtemp(prefix="ngit-blame-manual-")
    os.chdir(root)
    env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_AUTHOR_NAME="Manual", GIT_AUTHOR_EMAIL="manual@example.com",
               GIT_COMMITTER_NAME="Manual", GIT_COMMITTER_EMAIL="manual@example.com",
               GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")

    def git(*args):
        p = subprocess.run([sys.executable, "/tmp/reap.py", "git", *args], cwd=root, env=env,
                           stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        if p.returncode:
            raise RuntimeError(p.stderr.decode("utf-8", "replace"))
        return p.stdout

    git("init", "-q")
    git("config", "user.name", "Manual")
    git("config", "user.email", "manual@example.com")
    lines = ["alpha-line-%02d-longidentifier\n" % i for i in range(1, 31)]
    lines[9] = "needle-function-line-10-longidentifier\n"
    sixty = ["sixty-line-%02d-longidentifier-abcdefghijklmnopqrstuvwxyz0123456789\n" % i
             for i in range(60)]
    pathlib.Path("f").write_text("".join(lines))
    pathlib.Path("source").write_text("".join(lines))
    pathlib.Path("sixty").write_text("".join(sixty))
    pathlib.Path("-dash").write_text("dash line\n")
    git("add", "--", "f", "source", "sixty", "-dash")
    git("commit", "-qm", "base")
    base = git("rev-parse", "HEAD").decode().strip()
    moved = lines[15:25] + lines[:15] + ["novel-current-line\n"] + lines[25:]
    pathlib.Path("f").write_text("".join(moved))
    pathlib.Path("sixty").write_text("".join(sixty[30:] + sixty[:30]))
    pathlib.Path("source").write_text("changed-source\n" + "".join(lines[4:16]))
    pathlib.Path("h").write_text("".join(lines))
    git("add", "f", "source", "sixty", "h")
    git("commit", "-qm", "move and copy")
    git("mv", "source", "renamed-source")
    git("commit", "-qm", "rename source")
    pathlib.Path("empty").write_bytes(b"")

    cases = [
        ("default", ["blame", "f"]), ("explicit-head", ["blame", "HEAD", "--", "f"]),
        ("parent-revision", ["blame", "HEAD~1", "--", "f"]), ("end-marker", ["blame", "--", "f"]),
        ("boundary-short", ["blame", "-b", "f"]), ("root", ["blame", "--root", "f"]),
        ("no-root", ["blame", "--no-root", "f"]), ("show-name-short", ["blame", "-f", "f"]),
        ("show-name-long", ["blame", "--show-name", "f"]), ("show-number-short", ["blame", "-n", "f"]),
        ("no-show-name", ["blame", "--show-name", "--no-show-name", "f"]),
        ("show-number-long", ["blame", "--show-number", "f"]), ("porcelain-short", ["blame", "-p", "f"]),
        ("no-show-number", ["blame", "--show-number", "--no-show-number", "f"]),
        ("porcelain-long", ["blame", "--porcelain", "f"]), ("line-porcelain", ["blame", "--line-porcelain", "f"]),
        ("annotate-mode", ["blame", "-c", "f"]), ("raw-time", ["blame", "-t", "f"]),
        ("long-hash", ["blame", "-l", "f"]), ("suppress-meta", ["blame", "-s", "f"]),
        ("email-short", ["blame", "-e", "f"]), ("email-long", ["blame", "--show-email", "f"]),
        ("no-email", ["blame", "--no-show-email", "f"]), ("whitespace", ["blame", "-w", "f"]),
        ("move-default", ["blame", "-M", "f"]), ("move-score-1", ["blame", "-M1", "f"]),
        ("move-swapped-halves", ["blame", "-M", "sixty"]),
        ("move-score-60", ["blame", "-M60", "f"]), ("copy-default", ["blame", "-C", "h"]),
        ("copy-score-5", ["blame", "-C5", "h"]), ("copy-level-2", ["blame", "-C", "-C", "h"]),
        ("copy-level-3", ["blame", "-C", "-C", "-C", "h"]),
        ("copy-level-2-score", ["blame", "-CC5", "h"]), ("copy-level-3-score", ["blame", "-CCC5", "h"]),
        ("move-copy", ["blame", "-M", "-C", "f"]), ("range-comma", ["blame", "-L", "1,3", "f"]),
        ("range-plus", ["blame", "-L", "2,+2", "f"]), ("range-regex", ["blame", "-L", "/needle/", "f"]),
        ("range-attached", ["blame", "-L1,3", "f"]), ("range-revision", ["blame", "-L", "2,4", "HEAD", "--", "f"]),
        ("contents-file", ["blame", "--contents", "f", "f"]), ("contents-empty", ["blame", "--contents", "empty", "f"]),
        ("contents-stdin", ["blame", "--contents=-", "f"]), ("abbrev-8", ["blame", "--abbrev=8", "f"]),
        ("abbrev-12", ["blame", "--abbrev=12", "f"]), ("abbrev-default", ["blame", "--abbrev", "f"]),
        ("incremental", ["blame", "--incremental", "f"]), ("minimal", ["blame", "--minimal", "f"]),
        ("no-incremental", ["blame", "--incremental", "--no-incremental", "f"]),
        ("no-minimal", ["blame", "--no-minimal", "f"]), ("date-short", ["blame", "--date=short", "f"]),
        ("date-iso", ["blame", "--date=iso", "f"]), ("date-raw", ["blame", "--date=raw", "f"]),
        ("annotate-command", ["annotate", "-M", "f"]), ("annotate-copy", ["annotate", "-C", "h"]),
        ("dash-path", ["blame", "--", "-dash"]), ("missing-file", ["blame", "missing"]),
        ("missing-directory", ["blame", "missing/output/f"]), ("missing-range-arg", ["blame", "-L", "f"]),
        ("empty-path", ["blame", ""]), ("ambiguous-show", ["blame", "--show", "f"]),
        ("ambiguous-s", ["blame", "--s", "f"]), ("unknown-option", ["blame", "--not-a-blame-option", "f"]),
        ("unknown-score", ["blame", "-Mnope", "f"]), ("short-cluster", ["blame", "-wn", "f"]),
        ("no-porcelain", ["blame", "--porcelain", "--no-porcelain", "f"]),
        ("no-line-porcelain", ["blame", "--line-porcelain", "--no-line-porcelain", "f"]),
        ("no-progress", ["blame", "--no-progress", "f"]), ("progress", ["blame", "--progress", "f"]),
        ("no-abbrev", ["blame", "--abbrev=8", "--no-abbrev", "f"]),
        ("no-contents", ["blame", "--contents", "empty", "--no-contents", "f"]),
        ("date-separated", ["blame", "--date", "short", "f"]),
        ("missing-date-arg", ["blame", "--date"]), ("missing-contents-arg", ["blame", "--contents"]),
        ("missing-contents-file", ["blame", "--contents", "missing-contents", "f"]),
        ("ignore-rev-refused", ["blame", "--ignore-rev", base, "f"]),
        ("ignore-file-refused", ["blame", "--ignore-revs-file", "empty", "f"]),
        ("color-lines-refused", ["blame", "--color-lines", "f"]),
        ("color-age-refused", ["blame", "--color-by-age", "f"]),
        ("no-ignore-rev", ["blame", "--no-ignore-rev", "f"]),
        ("no-ignore-file", ["blame", "--no-ignore-revs-file", "f"]),
        ("no-color-lines", ["blame", "--no-color-lines", "f"]),
        ("no-color-age", ["blame", "--no-color-by-age", "f"]),
        ("no-stats", ["blame", "--no-show-stats", "f"]),
        ("no-score-debug", ["blame", "--no-score-debug", "f"]),
        ("revs-file-refused", ["blame", "-S", "empty", "f"]),
        ("score-debug-refused", ["blame", "--score-debug", "f"]),
        ("show-stats-refused", ["blame", "--show-stats", "f"]),
    ]
    failures = 0
    baseline = snapshot(root)
    for number, (name, args) in enumerate(cases, 1):
        expected = run(["git", *args], root, b"" if "--contents=-" in args else None)
        actual = run([ngit, *args], root, b"" if "--contents=-" in args else None)
        if name.endswith("-refused"):
            ok = actual[0] != 0 and bool(actual[2])
            kind = "refused" if ok else "BAD-REFUSAL"
        else:
            ok = expected == actual
            kind = "equal" if ok else "DIFF"
        after = snapshot(root)
        if after != baseline:
            ok = False
            kind = "FILES-DIFF"
        print("%02d %-24s %s" % (number, name, kind))
        if not ok:
            failures += 1
            if kind in ("DIFF", "BAD-REFUSAL"):
                print("   status git/ngit %d/%d; stdout/stderr equal %s/%s" %
                      (expected[0], actual[0], expected[1] == actual[1], expected[2] == actual[2]))
                print("   git out=%r err=%r" % (expected[1][:160], expected[2][:180]))
                print("   ngit out=%r err=%r" % (actual[1][:160], actual[2][:180]))
    mini = tempfile.mkdtemp(prefix="ngit-blame-incremental-piece-")

    def mini_git(*args):
        result = run(["git", *args], mini)
        if result[0]:
            raise RuntimeError(result[2].decode("utf-8", "replace"))

    mini_git("init", "-q")
    mini_git("config", "user.name", "Manual")
    mini_git("config", "user.email", "manual@example.com")
    base_lines = ["long-line-%02d-abcdefghijklmnopqrstuvwxyz0123456789\n" % i for i in range(4)]
    pathlib.Path(mini, "f").write_text("".join(base_lines))
    pathlib.Path(mini, "src").write_text("copied-long-line-abcdefghijklmnopqrstuvwxyz0123456789\n")
    mini_git("add", "f", "src")
    mini_git("commit", "-qm", "base")
    moved_lines = base_lines[2:] + [base_lines[0]] + base_lines[:2]
    pathlib.Path(mini, "f").write_text("".join(moved_lines))
    pathlib.Path(mini, "src").write_text("changed\n" + pathlib.Path(mini, "src").read_text())
    mini_git("add", "f", "src")
    mini_git("commit", "-qm", "move")
    pathlib.Path(mini, "renamed").write_text(
        "".join(moved_lines) + "novel-final-line-abcdefghijklmnopqrstuvwxyz0123456789\n")
    mini_git("rm", "-q", "f")
    mini_git("add", "renamed")
    mini_git("commit", "-qm", "rename and copy")
    mini_before = snapshot(mini)
    mini_expected = run(["git", "blame", "-M", "--incremental", "renamed"], mini)
    mini_actual = run([ngit, "blame", "-M", "--incremental", "renamed"], mini)
    mini_ok = mini_expected == mini_actual and snapshot(mini) == mini_before
    print("%02d %-24s %s" % (len(cases) + 1, "incremental-piece-join",
                             "equal" if mini_ok else "DIFF"))
    if not mini_ok:
        failures += 1
        print("   status git/ngit %d/%d; stdout/stderr equal %s/%s" %
              (mini_expected[0], mini_actual[0], mini_expected[1] == mini_actual[1],
               mini_expected[2] == mini_actual[2]))
    print("manual cases %d, failures %d" % (len(cases) + 1, failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
