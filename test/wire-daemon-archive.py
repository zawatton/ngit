#!/usr/bin/env python3
"""Differential tests for git:// upload-archive."""
import os
import shutil
import signal
import socket
import subprocess
import sys
import time

REAP = "/tmp/reap.py"
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="Wire Test", GIT_AUTHOR_EMAIL="wire@example.invalid",
           GIT_COMMITTER_NAME="Wire Test", GIT_COMMITTER_EMAIL="wire@example.invalid")


def port():
    sock = socket.socket()
    sock.bind(("127.0.0.1", 0))
    value = sock.getsockname()[1]
    sock.close()
    return value


def wait_listening(server, value):
    deadline = time.monotonic() + 5
    while time.monotonic() < deadline:
        if server.poll() is not None:
            return False
        sock = socket.socket()
        try:
            sock.bind(("127.0.0.1", value))
        except OSError:
            sock.close()
            return True
        sock.close()
        time.sleep(0.02)
    return False


def stop(server):
    if server.poll() is not None:
        return
    try:
        os.killpg(server.pid, signal.SIGTERM)
    except ProcessLookupError:
        pass
    try:
        server.wait(timeout=3)
    except subprocess.TimeoutExpired:
        os.killpg(server.pid, signal.SIGKILL)
        server.wait()


def main():
    if len(sys.argv) != 2:
        print("usage: wire-daemon-archive.py NGIT", file=sys.stderr)
        return 2
    git = shutil.which("git")
    if not git:
        print("wire-daemon-archive: git not found", file=sys.stderr)
        return 2
    ngit = os.path.abspath(sys.argv[1])
    home = os.path.join(os.environ.get("TMPDIR", "/tmp"),
                        "ngit-daemon-archive-home-%d" % os.getpid())
    os.makedirs(home, exist_ok=True)
    setup = r'''cd "$(mktemp -d)" || exit 1
gitcmd() { python3 "$REAP" "$WIRE_GIT" "$@"; }
gitcmd init -q --bare repo.git || exit 1
gitcmd init -q -b main work || exit 1
gitcmd -C work config user.name "Wire Test" || exit 1
gitcmd -C work config user.email wire@example.invalid || exit 1
printf '%s\n' payload > work/file
gitcmd -C work add file || exit 1
gitcmd -C work commit -q -m initial || exit 1
gitcmd -C work push -q "$PWD/repo.git" HEAD:refs/heads/main || exit 1
gitcmd --git-dir=repo.git symbolic-ref HEAD refs/heads/main || exit 1
touch repo.git/git-daemon-export-ok
printf '%s\n' "$PWD"
'''
    made = subprocess.run(["bash", "-c", setup], env=dict(ENV, HOME=home, REAP=REAP,
                                                          WIRE_GIT=git),
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60)
    if made.returncode:
        print("wire-daemon-archive: setup failed: " + made.stderr.decode("utf-8", "replace"),
              file=sys.stderr)
        shutil.rmtree(home, ignore_errors=True)
        return 1
    root = made.stdout.decode().strip()
    failures = []
    cases = [["--format=tar", "refs/heads/main"],
             ["--format=tar", "--prefix=wire/", "refs/heads/main"],
             ["--format=tar", "refs/heads/main", "file"]]
    for index, options in enumerate(cases):
        ref_port = port()
        ref = subprocess.Popen([sys.executable, REAP, git, "daemon", "--reuseaddr",
                                "--export-all", "--enable=upload-archive",
                                "--base-path=" + root, "--listen=127.0.0.1",
                                "--port=" + str(ref_port)], env=dict(ENV, HOME=home),
                               stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                               stderr=subprocess.DEVNULL, start_new_session=True)
        try:
            if not wait_listening(ref, ref_port):
                failures.append("case=%d reference server failed to listen" % index)
                continue
            expected = subprocess.run([sys.executable, REAP, git, "archive",
                                       "--remote=git://127.0.0.1:%d/repo.git" % ref_port,
                                       *options], env=dict(ENV, HOME=home),
                                      stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=20)
        finally:
            stop(ref)

        ngit_port = port()
        native_server = subprocess.Popen([ngit, "daemon", "--reuseaddr", "--export-all",
                                          "--enable=upload-archive", "--base-path=" + root,
                                          "--listen=127.0.0.1", "--port=" + str(ngit_port)],
                                         env=dict(ENV, HOME=home, NGIT_NO_IMAGE="1",
                                                  NGIT_NO_ELC="1", NGIT_CLIENT="0"),
                                         stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                                         stderr=subprocess.DEVNULL, start_new_session=True)
        try:
            if not wait_listening(native_server, ngit_port):
                failures.append("case=%d ngit server failed to listen" % index)
                continue
            actual = subprocess.run([ngit, "archive",
                                     "--remote=git://127.0.0.1:%d/repo.git" % ngit_port,
                                     *options], env=dict(ENV, HOME=home, NGIT_NO_IMAGE="1",
                                                        NGIT_NO_ELC="1", NGIT_CLIENT="0"),
                                    stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=20)
        finally:
            stop(native_server)
        expected_err = expected.stderr.replace(b"reap.py: collected 0 orphans\n", b"")
        if (expected.returncode != actual.returncode or expected.stdout != actual.stdout
                or expected_err != actual.stderr):
            failures.append("case=%d git=(%d,%d bytes,%r) ngit=(%d,%d bytes,%r)" %
                            (index, expected.returncode, len(expected.stdout), expected_err[:200],
                             actual.returncode, len(actual.stdout), actual.stderr[:200]))
    shutil.rmtree(root, ignore_errors=True)
    shutil.rmtree(home, ignore_errors=True)
    if failures:
        print("\n".join(failures), file=sys.stderr)
        return 1
    print("wire-daemon-archive: %d cases, 0 differences" % len(cases))
    return 0


if __name__ == "__main__":
    sys.exit(main())
