#!/usr/bin/env python3
"""Compare the advertised push-certificate nonce with Git for one repository."""
import os
import re
import shutil
import subprocess
import sys
import tempfile


def main():
    if len(sys.argv) != 2:
        print("usage: sign-nonce-advertisement.py NGIT", file=sys.stderr)
        return 2
    ngit = os.path.abspath(sys.argv[1])
    root = tempfile.mkdtemp(prefix="ngit-nonce-advertisement-")
    os.chdir(root)
    env = dict(os.environ, HOME=os.path.join(root, "home"), GIT_CONFIG_GLOBAL="/dev/null",
               GIT_CONFIG_NOSYSTEM="1", LC_ALL="C")
    os.mkdir(env["HOME"])
    repo = os.path.join(root, "remote.git")
    subprocess.run(["git", "init", "--bare", "-q", repo], cwd=root, env=env, check=True)
    subprocess.run(["git", "--git-dir", repo, "config", "receive.certNonceSeed",
                    "same-seed-for-both"], cwd=root, env=env, check=True)
    pattern = re.compile(rb"push-cert=([^ \x00\n]+)")
    result = 1
    for _ in range(5):
        expected = subprocess.run(["git", "receive-pack", repo], cwd=root, env=env,
                                  stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                  stderr=subprocess.PIPE).stdout
        actual = subprocess.run([ngit, "receive-pack", repo], cwd=root,
                                env=dict(env, NGIT_NO_IMAGE="1"), stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE).stdout
        expected_nonce = pattern.search(expected)
        actual_nonce = pattern.search(actual)
        if expected_nonce and actual_nonce:
            left, right = expected_nonce.group(1), actual_nonce.group(1)
            if left.split(b"-", 1)[0] != right.split(b"-", 1)[0]:
                continue
            if left != right:
                print("nonce mismatch: git=%s ngit=%s" %
                      (left.decode(), right.decode()))
            else:
                print("sign-nonce-advertisement: matching nonce %s" % left.decode())
                result = 0
            break
    shutil.rmtree(root)
    if result:
        print("sign-nonce-advertisement: no matching timestamped nonce")
    return result


if __name__ == "__main__":
    sys.exit(main())
