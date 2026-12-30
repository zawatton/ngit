#!/usr/bin/env python3
"""Check signed push nonce slop and hook variables against Git."""
import json
import hashlib
import hmac
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time


def run(args, cwd, env, check=True):
    result = subprocess.run(args, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=20)
    if check and result.returncode:
        raise RuntimeError("%r failed (%d): %s" %
                           (args, result.returncode, result.stderr.decode("utf-8", "replace")))
    return result


WRAPPER = r'''#!/usr/bin/env python3
import json, os, subprocess, sys
server = json.loads(os.environ["SIGN_RECEIVE_COMMAND"])
old_nonce = os.environ["SIGN_OLD_NONCE"].encode()
with open(os.environ["SIGN_PATH_LOG"], "w") as path_log:
    path_log.write(sys.argv[1])
child = subprocess.Popen(server + [sys.argv[1]], stdout=subprocess.PIPE)
def exact(stream, count):
    chunks = []
    while count:
        chunk = stream.read(count)
        if not chunk: break
        chunks.append(chunk); count -= len(chunk)
    return b"".join(chunks)
advertisement = bytearray()
while True:
    header = exact(child.stdout, 4)
    if not header: break
    size = int(header, 16)
    advertisement.extend(header)
    if size == 0: break
    packet = exact(child.stdout, size - 4)
    if b"push-cert=" in packet:
        with open(os.environ["SIGN_CURRENT_LOG"], "wb") as current_log:
            current_log.write(__import__("re").search(rb"push-cert=([^ \x00\n]+)", packet).group(1))
        packet = __import__("re").sub(rb"push-cert=[^ \x00\n]+",
                                     b"push-cert=" + old_nonce, packet)
        header = ("%04x" % (len(packet) + 4)).encode()
        advertisement[-4:] = header
    advertisement.extend(packet)
sys.stdout.buffer.write(advertisement); sys.stdout.buffer.flush()
while True:
    data = os.read(child.stdout.fileno(), 65536)
    if not data: break
    sys.stdout.buffer.write(data); sys.stdout.buffer.flush()
sys.exit(child.wait())
'''
NONCE_SEED = "stale-window-seed"


def get_nonce(command, remote, root, env):
    advertised = subprocess.run(command + [remote], cwd=root, env=env,
                                stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE, timeout=20).stdout
    match = re.search(rb"push-cert=([^ \x00\n]+)", advertised)
    if not match:
        raise RuntimeError("receive-pack did not advertise a nonce")
    return match.group(1).decode()


def main():
    if len(sys.argv) != 2:
        print("usage: sign-stale-nonce.py NGIT", file=sys.stderr)
        return 2
    ngit = os.path.abspath(sys.argv[1])
    root = tempfile.mkdtemp(prefix="ngit-stale-nonce-")
    os.chdir(root)
    env = dict(os.environ, HOME=os.path.join(root, "home"), GIT_CONFIG_GLOBAL="/dev/null",
               GIT_CONFIG_NOSYSTEM="1", LC_ALL="C", GIT_AUTHOR_NAME="Nonce Test",
               GIT_AUTHOR_EMAIL="nonce@example.test", GIT_COMMITTER_NAME="Nonce Test",
               GIT_COMMITTER_EMAIL="nonce@example.test")
    os.mkdir(env["HOME"])
    signer = os.path.join(root, "fake-gpg")
    with open(signer, "w", encoding="utf-8") as stream:
        stream.write("#!/bin/sh\ncat >/dev/null\n"
                     "case \" $* \" in *' --verify '*) printf '%s\\n' \\\n"
                     " '[GNUPG:] NEWSIG' \\\n"
                     " '[GNUPG:] KEY_CONSIDERED 00112233445566778899AABBCCDDEEFF00112233 0' \\\n"
                     " '[GNUPG:] SIG_ID test 2023-01-01 1700000000' \\\n"
                     " '[GNUPG:] GOODSIG 0011223344556677 Nonce Test <nonce@example.test>' \\\n"
                     " '[GNUPG:] VALIDSIG 00112233445566778899AABBCCDDEEFF00112233 2023-01-01 1700000000 0 4 0 22 10 00 00112233445566778899AABBCCDDEEFF00112233' \\\n"
                     " '[GNUPG:] TRUST_ULTIMATE 0 pgp'; exit 0;; esac\n"
                     "printf '%s\\n' '-----BEGIN PGP SIGNATURE-----' 'nonce-test' \\\n"
                     " '-----END PGP SIGNATURE-----'\n"
                     "printf '%s\\n' '[GNUPG:] SIG_CREATED D 1 10 00 1700000000 TESTKEY' >&2\n")
    os.chmod(signer, 0o755)
    source = os.path.join(root, "source")
    run(["git", "init", "-q", source], root, env)
    for key, value in (("user.name", "Nonce Test"), ("user.email", "nonce@example.test"),
                       ("user.signingKey", "TESTKEY"), ("gpg.program", signer)):
        run(["git", "-C", source, "config", key, value], root, env)
    with open(os.path.join(source, "file"), "w", encoding="utf-8") as stream:
        stream.write("stale nonce payload\n")
    run(["git", "-C", source, "add", "file"], root, env)
    run(["git", "-C", source, "commit", "-q", "-m", "signed push"], root, env)
    wrapper = os.path.join(root, "receive-wrapper")
    with open(wrapper, "w", encoding="utf-8") as stream:
        stream.write(WRAPPER)
    os.chmod(wrapper, 0o755)
    failures = 0
    for receiver, command in (("git", ["git", "receive-pack"]),
                              ("ngit", [ngit, "receive-pack"])):
        cases = []
        for slop in (3600, 0):
            remote = os.path.join(root, "%s-%d.git" % (receiver, slop))
            run(["git", "init", "--bare", "-q", remote], root, env)
            for key, value in (("receive.certNonceSeed", NONCE_SEED),
                               ("receive.certNonceSlop", str(slop)),
                               ("gpg.program", signer)):
                run(["git", "--git-dir", remote, "config", key, value], root, env)
            hook_log = os.path.join(root, "%s-%d-hook.log" % (receiver, slop))
            hook = os.path.join(remote, "hooks", "pre-receive")
            with open(hook, "w", encoding="utf-8") as stream:
                stream.write("#!/bin/sh\nprintf '%s|%s|%s|%s\\n' \"$GIT_PUSH_CERT_STATUS\" \"$GIT_PUSH_CERT_NONCE_STATUS\" \"$GIT_PUSH_CERT_NONCE_SLOP\" \"$GIT_PUSH_CERT_NONCE\" > "
                             + repr(hook_log) + "\ngit cat-file blob \"$GIT_PUSH_CERT\" >> "
                             + repr(hook_log) + "\ncat >/dev/null\n")
            os.chmod(hook, 0o755)
            old_nonce = get_nonce(command, remote, root, env)
            timestamp = str(int(time.time()) + 30)
            mac = hmac.new((remote + ":" + timestamp).encode(),
                           NONCE_SEED.encode(), hashlib.sha1).hexdigest()
            old_nonce = timestamp + "-" + mac
            cases.append((slop, remote, old_nonce, hook_log))
        for slop, remote, old_nonce, hook_log in cases:
            name = "%s%d" % (receiver, slop)
            run(["git", "-C", source, "remote", "add", name, remote], root, env)
            run(["git", "-C", source, "config", "remote.%s.receivepack" % name, wrapper], root, env)
            push_env = dict(env, SIGN_RECEIVE_COMMAND=json.dumps(command), SIGN_OLD_NONCE=old_nonce)
            path_log = os.path.join(root, "%s-%d-path.log" % (receiver, slop))
            current_log = os.path.join(root, "%s-%d-current.log" % (receiver, slop))
            push_env.update(SIGN_PATH_LOG=path_log, SIGN_CURRENT_LOG=current_log)
            result = run(["git", "-C", source, "push", "--signed=true", name,
                          "HEAD:refs/heads/stale"], root, push_env, check=False)
            has_ref = run(["git", "--git-dir", remote, "show-ref", "--verify", "--quiet",
                           "refs/heads/stale"], root, env, check=False).returncode == 0
            if result.returncode != 0 or not has_ref:
                failures += 1
                print("seed=%s case=future-valid-30s receiver=%s slop=%d path=%r nonce=%s status=%d ref=%s stderr=%r" %
                      (NONCE_SEED, receiver, slop,
                       open(path_log).read() if os.path.exists(path_log) else "not-launched",
                       old_nonce, result.returncode, has_ref,
                       result.stderr.decode("utf-8", "replace")))
            else:
                try:
                    hook_fields = open(hook_log, encoding="utf-8").read().splitlines()[0].split("|")
                    signature_status, hook_status, hook_slop = hook_fields[:3]
                except (OSError, ValueError):
                    signature_status, hook_status, hook_slop = "missing", "missing", ""
                expected_status = "SLOP" if slop > 0 else "BAD"
                slop_valid = (hook_slop.isdigit() and int(hook_slop) > 0) if slop > 0 else not hook_slop
                if hook_status != expected_status or not slop_valid:
                    failures += 1
                    print("seed=%s case=future-valid-30s receiver=%s slop=%d path=%r signature=%r hook status=%r slop=%r nonce=%s" %
                          (NONCE_SEED, receiver, slop,
                           open(path_log).read() if os.path.exists(path_log) else "not-launched",
                           signature_status, hook_status, hook_slop, old_nonce))
                    if os.path.exists(current_log):
                        print("  current=%s cert=%s" %
                              (open(current_log).read(),
                               open(hook_log, encoding="utf-8").read().split("\n", 1)[1]
                               .split("\n\n", 1)[0].replace("\nnonce ", " | nonce ")))
                elif slop > 0:
                    print("seed=%s case=future-valid-30s receiver=%s slop=%d accepted; hook reported %s seconds" %
                          (NONCE_SEED, receiver, slop, hook_slop))
                else:
                    print("seed=%s case=future-valid-30s receiver=%s slop=0 accepted with BAD status" %
                          (NONCE_SEED, receiver))
    shutil.rmtree(root)
    print("sign-stale-nonce: 4 cases, %d differences" % failures)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
