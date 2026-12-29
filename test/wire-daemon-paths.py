#!/usr/bin/env python3
"""Compare Git daemon rejection of unsafe and malformed requests."""
import os
import shutil
import subprocess
import sys

REAP = "/tmp/reap.py"
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C")


def packet(payload):
    return ("%04x" % (len(payload) + 4)).encode() + payload


def main():
    if len(sys.argv) != 2:
        print("usage: wire-daemon-paths.py NGIT", file=sys.stderr)
        return 2
    git = shutil.which("git")
    if not git:
        print("wire-daemon-paths: git not found", file=sys.stderr)
        return 2
    ngit = os.path.abspath(sys.argv[1])
    setup = r'''cd "$(mktemp -d)" || exit 1
gitcmd() { python3 "$REAP" "$WIRE_GIT" "$@"; }
mkdir base outside || exit 1
gitcmd init -q --bare base/repo.git || exit 1
gitcmd init -q --bare outside/repo.git || exit 1
touch base/repo.git/git-daemon-export-ok outside/repo.git/git-daemon-export-ok
ln -s "$PWD/outside/repo.git" base/link.git
printf '%s\n' "$PWD"
'''
    home = os.path.join(os.environ.get("TMPDIR", "/tmp"),
                        "ngit-daemon-path-home-%d" % os.getpid())
    os.makedirs(home, exist_ok=True)
    made = subprocess.run(["bash", "-c", setup], env=dict(ENV, HOME=home, REAP=REAP,
                                                          WIRE_GIT=git),
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60)
    if made.returncode:
        print("wire-daemon-paths: setup failed: " + made.stderr.decode("utf-8", "replace"),
              file=sys.stderr)
        return 1
    root = made.stdout.decode().strip()
    cases = {
        "traversal": packet(b"git-upload-pack /../outside/repo.git\0host=127.0.0.1\0"),
        "absolute": packet(("git-upload-pack " + os.path.join(root, "outside/repo.git") +
                            "\0host=127.0.0.1\0").encode()),
        "symlink": packet(b"git-upload-pack /link.git\0host=127.0.0.1\0"),
        "bad-hex": b"zzzz",
        "oversized": b"ffff",
        "truncated": b"0010git",
    }
    failures = []
    for name, message in cases.items():
        common = ["daemon", "--inetd", "--base-path=" + os.path.join(root, "base"),
                  "--strict-paths", os.path.join(root, "base/repo.git"), "--export-all"]
        ref = subprocess.run([sys.executable, REAP, git, *common], env=dict(ENV, HOME=home),
                             input=message, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                             timeout=10)
        native = subprocess.run([ngit, *common], env=dict(ENV, HOME=home,
                                NGIT_NO_IMAGE="1", NGIT_NO_ELC="1", NGIT_CLIENT="0"),
                                input=message, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                timeout=10)
        ref_err = ref.stderr.replace(b"reap.py: collected 0 orphans\n", b"")
        same = (ref.returncode == native.returncode and ref.stdout == native.stdout
                and ref_err == native.stderr)
        if not same:
            failures.append("%s git=(%d,%r,%r) ngit=(%d,%r,%r)" %
                            (name, ref.returncode, ref.stdout, ref_err,
                             native.returncode, native.stdout, native.stderr))
    shutil.rmtree(root, ignore_errors=True)
    shutil.rmtree(home, ignore_errors=True)
    if failures:
        print("\n".join(failures), file=sys.stderr)
        return 1
    print("wire-daemon-paths: %d cases, 0 differences" % len(cases))
    return 0


if __name__ == "__main__":
    sys.exit(main())
