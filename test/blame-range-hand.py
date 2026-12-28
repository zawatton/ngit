#!/usr/bin/env python3
"""Manual-page option matrix for blame range and color support."""
import os
import subprocess
import sys

GIT = os.environ.get("GIT", "git")
NGIT = sys.argv[1]
ENV = dict(os.environ, LC_ALL="C", TZ="UTC", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x", GIT_PAGER="cat")

def run(program, repo, args):
    p = subprocess.run([program] + args, cwd=repo, env=ENV, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=20)
    return p.returncode, p.stdout, p.stderr

def main():
    p = subprocess.run(["bash", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'],
                       env=ENV, capture_output=True, check=True)
    repo = os.fsdecode(p.stdout).strip()
    def git(*args):
        subprocess.run([GIT] + list(args), cwd=repo, env=ENV, check=True,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    git("init", "-q")
    git("config", "user.name", "a")
    git("config", "user.email", "a@x")
    git("config", "color.ui", "always")
    git("config", "blame.coloring", "repeatedLines")
    git("config", "color.blame.repeatedLines", "red bold")
    git("config", "color.blame.highlightRecent",
        "red,2027-01-01T00:00:00Z,green,2028-01-01T00:00:00Z,blue")
    for path, content in (("f", "alpha\nbeta\ngamma\ndelta\n"),
                          ("other", "other\n"), ("empty", "")):
        with open(os.path.join(repo, path), "w") as f:
            f.write(content)
    git("add", "f", "other", "empty")
    git("commit", "-qm", "base")
    git("tag", "range-base")
    for content, msg in (("alpha\nbeta changed\ngamma\ndelta\n", "edit"),
                         ("alpha\nbeta changed\ngamma\ndelta\nadded\n", "add")):
        with open(os.path.join(repo, "f"), "w") as f:
            f.write(content)
        git("add", "f")
        git("commit", "-qm", msg)
    with open(os.path.join(repo, "contents"), "w") as f:
        f.write("from contents\n")
    opts = [
        [], ["-b"], ["-c"], ["-e"], ["-f"], ["-l"], ["-n"], ["-p"], ["-s"], ["-t"], ["-w"],
        ["--show-email"], ["--no-show-email"], ["--show-name"], ["--no-show-name"],
        ["--show-number"], ["--no-show-number"], ["--porcelain"], ["--no-porcelain"],
        ["--line-porcelain"], ["--incremental"], ["--no-incremental"], ["--root"], ["--no-root"],
        ["--minimal"], ["--no-minimal"], ["--first-parent"], ["--progress"],
        ["--no-progress"], ["--color"],
        ["--color-lines"],
        ["--no-color-lines"], ["--color-by-age"], ["--no-color-by-age"],
        ["--date=iso"], ["--date", "unix"], ["--abbrev=12"], ["--no-abbrev"],
        ["--since=2023-11-14T22:13:21Z"], ["--after", "2023-11-14T22:13:21Z"],
        ["--until=2023-11-14T22:13:21Z"], ["--before", "2023-11-14T22:13:21Z"],
        ["--contents=contents"], ["--contents", "contents"], ["--reverse", "range-base..HEAD"],
        ["range-base..HEAD"], ["^range-base", "HEAD"], ["--first-parent", "range-base..HEAD"],
        ["--reverse", "range-base"], ["-L", "1,3"], ["-L2,4"], ["-L", "/beta/,+2"],
        ["-L", "1,+2", "-L", "3,4"], ["-sw"], ["-pne"], ["--color-lines", "--no-color-lines"],
        ["--color-by-age", "--porcelain"], ["annotate", "HEAD"], ["annotate", "--reverse", "range-base"],
        ["--first-p"], ["--rev", "range-base..HEAD"], ["--si=2023-11-14T22:13:21Z"],
        ["--no-color-l"], ["--no-color-b"], ["--col"], ["--since"], ["--until"],
        ["--reverse"], ["--reverse", "missing..HEAD"], ["--", "f"],
        ["--not-a-blame-option"], ["--col", "HEAD"], ["--no-color"],
        ["HEAD", "--", "missing"], ["--", "f", "other"], ["--", "empty"], ["HEAD", "--", "f"],
        ["range-base..HEAD", "--", "f"], ["--reverse", "range-base..HEAD", "--", "f"],
    ]
    cases = []
    for item in opts:
        cmd = "annotate" if item and item[0] == "annotate" else "blame"
        args = item[1:] if cmd == "annotate" else item
        if "--" not in args:
            if args and args[-1] in ("--since", "--until"):
                pass
            elif args and args[-1] in ("--after", "--before", "--date", "--contents", "-L"):
                args += ["HEAD", "--", "f"]
            else:
                args += ["--", "f"]
        cases.append([cmd] + args)
    differences = 0
    for i, command in enumerate(cases, 1):
        expected = run(GIT, repo, command)
        actual = run(NGIT, repo, command)
        if expected != actual:
            differences += 1
            print("DIFF case=%d args=%r status=%d/%d out=%s err=%s" %
                  (i, command[1:], expected[0], actual[0], expected[1] != actual[1],
                   expected[2] != actual[2]), file=sys.stderr)
            if expected[2] != actual[2]:
                print("  stderr git=%r ngit=%r" % (expected[2][:160], actual[2][:160]), file=sys.stderr)
            if expected[1] != actual[1]:
                pos = next((j for j, (x, y) in enumerate(zip(expected[1], actual[1])) if x != y),
                           min(len(expected[1]), len(actual[1])))
                print("  stdout@%d git=%r ngit=%r" %
                      (pos, expected[1][max(0, pos-35):pos+55],
                       actual[1][max(0, pos-35):pos+55]), file=sys.stderr)
    print("blame-range-hand: %d cases, %d differences" % (len(cases), differences))
    return 1 if differences else 0

if __name__ == "__main__":
    sys.exit(main())
