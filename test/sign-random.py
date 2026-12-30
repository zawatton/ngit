#!/usr/bin/env python3
"""Compare commit-tree OpenPGP signing against Git on random inputs.

Usage: sign-random.py NGIT --seeds S[,S2|A-B] [--seconds N] [--keep]
"""
import argparse
import importlib.util
import os
import random
import shlex
import shutil
import subprocess
import sys
import tempfile
import time
import zlib
from pathlib import Path

_http_fixture_spec = importlib.util.spec_from_file_location(
    "sign_smart_http_fixture", os.path.join(os.path.dirname(__file__), "smart-http-fixture.py"))
_http_fixture = importlib.util.module_from_spec(_http_fixture_spec)
_http_fixture_spec.loader.exec_module(_http_fixture)


def run(argv, cwd, env):
    p = subprocess.run(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=30)
    return p.returncode, p.stdout, p.stderr


def snapshot(repo):
    result = {}
    gitdir = os.path.join(repo, ".git")
    for root, dirs, files in os.walk(gitdir):
        dirs.sort()
        for name in sorted(files):
            path = os.path.join(root, name)
            rel = os.path.relpath(path, gitdir)
            if rel.startswith("objects/") or rel.startswith("refs/") or rel in ("HEAD", "packed-refs", "TAG_EDITMSG"):
                with open(path, "rb") as f:
                    data = f.read()
                result[".git/" + rel] = zlib.decompress(data) if rel.startswith("objects/") else data
    staged = run(["git", "-C", repo, "ls-files", "--stage", "-z"], repo,
                 dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", LC_ALL="C"))
    result[".git/index"] = staged[1] if staged[0] == 0 else b"<index read failed>"
    for root, dirs, files in os.walk(repo):
        dirs[:] = sorted(d for d in dirs if d != ".git")
        for name in sorted(files):
            path = os.path.join(root, name)
            with open(path, "rb") as f:
                result[os.path.relpath(path, repo)] = f.read()
    return result


def one(seed, case, ngit, keep):
    rng = random.Random((seed << 20) + case)
    object_format = rng.choice(["sha1", "sha1", "sha1", "sha1", "sha256"])
    top = tempfile.mkdtemp(prefix="ngit-sign-")
    os.chdir(top)
    signer = os.path.join(top, "fake-gpg")
    with open(signer, "w", encoding="utf-8") as f:
        f.write("#!/bin/sh\ncat >/dev/null\n"
                "case \" $* \" in *' --verify '*)\n"
                "if test \"${VERIFY_FAIL-}\" = 1; then printf '%s\\n' \\\n"
                " '[GNUPG:] BADSIG 0011223344556677 Test User' ; \\\n"
                " printf '%s\\n' 'gpg: BAD signature' >&2; exit 1; fi\n"
                "printf '%s\\n' '[GNUPG:] NEWSIG' \\\n"
                " '[GNUPG:] KEY_CONSIDERED 00112233445566778899AABBCCDDEEFF00112233 0' \\\n"
                " '[GNUPG:] SIG_ID test 2023-01-01 1700000000' \\\n"
                " '[GNUPG:] GOODSIG 0011223344556677 Test User <test@example.com>' \\\n"
                " '[GNUPG:] VALIDSIG 00112233445566778899AABBCCDDEEFF00112233 2023-01-01 1700000000 0 4 0 22 10 00 00112233445566778899AABBCCDDEEFF00112233' \\\n"
                " '[GNUPG:] TRUST_ULTIMATE 0 pgp'; \\\n"
                " printf '%s\\n' 'gpg: Good signature from \"Test User <test@example.com>\" [ultimate]' >&2; exit 0;; esac\n"
                "if test \"${SIGN_FAIL-}\" = 1; then printf 'fake failure\\n' >&2; exit 2; fi\n"
                "printf '%s\\n' \\\n"
                " '-----BEGIN PGP SIGNATURE-----' 'fixed-test-signature' \\\n"
                " '-----END PGP SIGNATURE-----'\nprintf '%s\\n' \\\n"
                " '[GNUPG:] SIG_CREATED D 1 10 00 1700000000 TESTKEY' >&2\n")
    os.chmod(signer, 0o755)
    shell_signer = Path(top) / "shell-signer"
    shell_signer.write_bytes(Path(signer).read_bytes().split(b"\n", 1)[1])
    shell_signer.chmod(0o755)
    repos = [os.path.join(top, n) for n in ("git", "ngit")]
    command = rng.choice(["commit-tree", "commit", "tag", "verify-commit", "verify-tag", "tag-verify", "merge-verify", "merge-tag", "merge-sign", "cherry-pick-sign", "revert-sign", "am-sign", "rebase-sign", "pull-verify", "pull-sign", "push-if-asked", "push-signed", "ref-sign", "ssh-sign", "ssh-verify", "ssh-default", "x509-sign", "x509-verify"])
    push_ssh = command == "push-signed" and bool(rng.randrange(2))
    push_x509 = command == "push-signed" and not push_ssh and bool(rng.randrange(2))
    ssh_mode = command in ("ssh-sign", "ssh-verify") or push_ssh
    ssh_default_mode = command == "ssh-default"
    x509_mode = command in ("x509-sign", "x509-verify") or push_x509
    ssh_key = os.path.join(top, "ssh-key")
    ssh_allowed = os.path.join(top, "allowed-signers")
    env = dict(os.environ, HOME=os.path.join(top, "home"),
               GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               LC_ALL="C", GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.com",
               GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.com",
               GIT_AUTHOR_DATE="@1700000000 +0000", GIT_COMMITTER_DATE="@1700000000 +0000")
    os.makedirs(env["HOME"])
    if ssh_mode or ssh_default_mode:
        if run(["ssh-keygen", "-q", "-t", "ed25519", "-N", "", "-f", ssh_key], top, env)[0]:
            return False, top
        with open(ssh_key + ".pub", encoding="utf-8") as f:
            public = f.read().split()
        with open(ssh_allowed, "w", encoding="utf-8") as f:
            f.write("test@example.com %s %s\n" % (public[0], public[1]))
    ssh_default_command = os.path.join(top, "ssh-default-key")
    if ssh_default_mode:
        with open(ssh_default_command, "w", encoding="utf-8") as f:
            f.write("#!/bin/sh\nprintf 'key::'\ncat %s\n" % repr(ssh_key + ".pub"))
        os.chmod(ssh_default_command, 0o755)
    for repo in repos:
        os.mkdir(repo)
        init_args = ["git", "init", "-q"]
        if object_format == "sha256":
            init_args.append("--object-format=sha256")
        init = run(init_args + [repo], top, env)
        if init[0]:
            print("seed %d case %d: init failed: %r" % (seed, case, init))
            return False, top
        for key, value in (("user.name", "Test"), ("user.email", "test@example.com"),
                           ("user.signingKey", ssh_key if ssh_mode else (None if ssh_default_mode else "TESTKEY")),
                           ("gpg.program", signer)):
            if value is None:
                continue
            if run(["git", "-C", repo, "config", key, value], top, env)[0]:
                return False, top
        if ssh_mode or ssh_default_mode:
            for key, value in (("gpg.format", "ssh"),
                               ("gpg.ssh.allowedSignersFile", ssh_allowed)):
                if run(["git", "-C", repo, "config", key, value], top, env)[0]:
                    return False, top
            if ssh_default_mode and run(["git", "-C", repo, "config", "gpg.ssh.defaultKeyCommand", ssh_default_command], top, env)[0]:
                return False, top
        elif x509_mode:
            for key, value in (("gpg.format", "x509"), ("gpg.x509.program", signer)):
                if run(["git", "-C", repo, "config", key, value], top, env)[0]:
                    return False, top
    trees = [run(["git", "-C", repo, "write-tree"], top, env)[1].strip().decode()
             for repo in repos]
    if trees[0] != trees[1]:
        print("seed %d case %d: initial tree mismatch" % (seed, case))
        return False, top
    tree = trees[0]
    options = ["-S", "-STESTKEY", "--gpg-sign", "--gpg-sign=TESTKEY", "--no-gpg-sign"]
    option = rng.choice(options)
    messages = ["signed", "", "line one\nline two", "café 日本語"]
    message = rng.choice(messages)
    sign_config = rng.choice(["false", "true"])
    merge_sign_config = rng.choice(["false", "true"])
    force_annotated = rng.choice(["false", "true"])
    for repo in repos:
        run(["git", "-C", repo, "config", "commit.gpgSign", sign_config], top, env)
        run(["git", "-C", repo, "config", "tag.gpgSign", sign_config], top, env)
        run(["git", "-C", repo, "config", "tag.forceSignAnnotated", force_annotated], top, env)
        run(["git", "-C", repo, "config", "merge.verifySignatures",
             merge_sign_config], top, env)
    env["SIGN_FAIL"] = "1" if rng.randrange(8) == 0 else "0"
    if command == "merge-verify":
        merge_option = rng.choice(["--verify-signatures", "--no-verify-signatures", None])
        head_count = rng.choice([1, 2])
        names = ["topic" + str(i) for i in range(head_count)]
        signs = [rng.choice([[], ["-S"]]) for _ in names]
        for repo in repos:
            empty_tree = run(["git", "-C", repo, "write-tree"], top, env)[1].strip().decode()
            base = run(["git", "-C", repo, "commit-tree", empty_tree, "-m", "base"], top, env)[1].strip().decode()
            run(["git", "-C", repo, "update-ref", "refs/heads/master", base], top, env)
            for name, sign in zip(names, signs):
                env["SIGN_FAIL"] = "0"
                topic = run(["git", "-C", repo, "commit-tree"] + sign +
                            [empty_tree, "-p", base, "-m", name], top, env)[1].strip().decode()
                run(["git", "-C", repo, "update-ref", "refs/heads/" + name, topic], top, env)
            run(["git", "-C", repo, "symbolic-ref", "HEAD", "refs/heads/master"], top, env)
        args = ["merge"] + ([merge_option] if merge_option else []) + names
    elif command == "merge-tag":
        for repo in repos:
            env["SIGN_FAIL"] = "0"
            empty_tree = run(["git", "-C", repo, "write-tree"], top, env)[1].strip().decode()
            base = run(["git", "-C", repo, "commit-tree", empty_tree, "-m", "base"], top, env)[1].strip().decode()
            topic = run(["git", "-C", repo, "commit-tree", empty_tree, "-p", base, "-m", "topic"], top, env)[1].strip().decode()
            main = run(["git", "-C", repo, "commit-tree", empty_tree, "-p", base, "-m", "main"], top, env)[1].strip().decode()
            run(["git", "-C", repo, "tag", "-s", "-m", "release", "release", topic], top, env)
            run(["git", "-C", repo, "update-ref", "refs/heads/master", main], top, env)
            run(["git", "-C", repo, "symbolic-ref", "HEAD", "refs/heads/master"], top, env)
        args = ["merge", "--no-edit", "release"]
    elif command == "merge-sign":
        merge_option = rng.choice(["-S", "-STESTKEY", "--gpg-sign", "--gpg-sign=TESTKEY", "--no-gpg-sign", None])
        for repo in repos:
            empty_tree = run(["git", "-C", repo, "write-tree"], top, env)[1].strip().decode()
            base = run(["git", "-C", repo, "commit-tree", empty_tree, "-m", "base"], top, env)[1].strip().decode()
            main = run(["git", "-C", repo, "commit-tree", empty_tree, "-p", base, "-m", "main"], top, env)[1].strip().decode()
            topic = run(["git", "-C", repo, "commit-tree", empty_tree, "-p", base, "-m", "topic"], top, env)[1].strip().decode()
            run(["git", "-C", repo, "update-ref", "refs/heads/master", main], top, env)
            run(["git", "-C", repo, "update-ref", "refs/heads/topic", topic], top, env)
            run(["git", "-C", repo, "symbolic-ref", "HEAD", "refs/heads/master"], top, env)
            run(["git", "-C", repo, "config", "merge.verifySignatures", "false"], top, env)
        args = ["merge", "--no-edit"] + ([merge_option] if merge_option else []) + ["topic"]
    elif command in ("cherry-pick-sign", "revert-sign"):
        merge_option = rng.choice(["-S", "-STESTKEY", "--gpg-sign", "--gpg-sign=TESTKEY", "--no-gpg-sign", None])
        for repo in repos:
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "--allow-empty", "-qm", "base"], top, env)
            run(["git", "-C", repo, "branch", "-M", "master"], top, env)
            run(["git", "-C", repo, "checkout", "-qb", "topic"], top, env)
            with open(os.path.join(repo, "topic"), "w", encoding="utf-8") as f:
                f.write("topic\n")
            run(["git", "-C", repo, "add", "topic"], top, env)
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "-qm", "topic"], top, env)
            if command == "cherry-pick-sign":
                run(["git", "-C", repo, "checkout", "-q", "master"], top, env)
        if command == "cherry-pick-sign":
            args = ["cherry-pick"] + ([merge_option] if merge_option else []) + ["topic"]
        else:
            args = ["revert", "--no-edit"] + ([merge_option] if merge_option else []) + ["HEAD"]
    elif command == "am-sign":
        merge_option = rng.choice(["-S", "-STESTKEY", "--gpg-sign", "--gpg-sign=TESTKEY", "--no-gpg-sign", None])
        patch_file = os.path.join(top, "topic.mbox")
        for i, repo in enumerate(repos):
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "--allow-empty", "-qm", "base"], top, env)
            run(["git", "-C", repo, "branch", "-M", "master"], top, env)
            run(["git", "-C", repo, "checkout", "-qb", "topic"], top, env)
            with open(os.path.join(repo, "topic"), "w", encoding="utf-8") as f:
                f.write("topic\n")
            run(["git", "-C", repo, "add", "topic"], top, env)
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "-qm", "topic"], top, env)
            if i == 0:
                patch_bytes = run(["git", "-C", repo, "format-patch", "-1", "--stdout", "topic"], top, env)[1]
                with open(patch_file, "wb") as f:
                    f.write(patch_bytes)
            run(["git", "-C", repo, "checkout", "-q", "master"], top, env)
        operand = "" if rng.randrange(8) == 0 else patch_file
        args = ["am"] + ([merge_option] if merge_option else []) + [operand]
    elif command == "rebase-sign":
        merge_option = rng.choice(["-S", "-STESTKEY", "--gpg-sign", "--gpg-sign=TESTKEY", "--no-gpg-sign", None])
        for repo in repos:
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "--allow-empty", "-qm", "base"], top, env)
            run(["git", "-C", repo, "branch", "-M", "master"], top, env)
            run(["git", "-C", repo, "checkout", "-qb", "topic"], top, env)
            with open(os.path.join(repo, "topic"), "w", encoding="utf-8") as f:
                f.write("topic\n")
            run(["git", "-C", repo, "add", "topic"], top, env)
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "-qm", "topic"], top, env)
            run(["git", "-C", repo, "checkout", "-q", "master"], top, env)
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "--allow-empty", "-qm", "main"], top, env)
            run(["git", "-C", repo, "checkout", "-q", "topic"], top, env)
        args = ["rebase"] + ([merge_option] if merge_option else []) + ["master"]
    elif command in ("pull-verify", "pull-sign"):
        merge_option = (rng.choice(["--verify-signatures", "--no-verify-signatures", None])
                        if command == "pull-verify" else
                        rng.choice(["-S", "-STESTKEY", "--gpg-sign", "--gpg-sign=TESTKEY", "--no-gpg-sign", None]))
        remote = os.path.join(top, "remote.git")
        init_remote = ["git", "init", "--bare", "-q"]
        if object_format == "sha256":
            init_remote.append("--object-format=sha256")
        run(init_remote + [remote], top, env)
        for repo in repos:
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "--allow-empty", "-qm", "base"], top, env)
            run(["git", "-C", repo, "branch", "-M", "master"], top, env)
            run(["git", "-C", repo, "remote", "add", "origin", remote], top, env)
            run(["git", "-C", repo, "push", "-qu", "origin", "master"], top, env)
            run(["git", "-C", repo, "checkout", "-qb", "topic"], top, env)
            with open(os.path.join(repo, "topic"), "w", encoding="utf-8") as f:
                f.write("topic\n")
            run(["git", "-C", repo, "add", "topic"], top, env)
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "-qm", "topic"], top, env)
            run(["git", "-C", repo, "push", "-qu", "origin", "topic"], top, env)
            run(["git", "-C", repo, "checkout", "-q", "master"], top, env)
            run(["git", "-C", repo, "-c", "commit.gpgSign=false", "commit", "--allow-empty", "-qm", "main"], top, env)
            run(["git", "-C", repo, "config", "pull.rebase", "false"], top, env)
            if command == "pull-sign":
                run(["git", "-C", repo, "config", "merge.verifySignatures", "false"], top, env)
        if merge_option and rng.randrange(3) == 0:
            merge_option = merge_option.replace("--gpg-sign", "--gpg-si").replace("--verify-signatures", "--verify-sig")
            merge_option = merge_option.replace("--no-gpg-sign", "--no-gpg-si").replace("--no-verify-signatures", "--no-verify-sig")
        args = ["pull", "--no-rebase", "--no-edit"] + ([merge_option] if merge_option else []) + ["origin", "topic"]
    elif command == "push-if-asked":
        config_if_asked = rng.randrange(2)
        remote = os.path.join(top, "remote.git")
        init_remote = ["git", "init", "--bare", "-q"]
        if object_format == "sha256":
            init_remote.append("--object-format=sha256")
        run(init_remote + [remote], top, env)
        for repo in repos:
            run(["git", "-C", repo, "-c", "commit.gpgSign=false",
                 "commit", "--allow-empty", "-qm", "base"], top, env)
            run(["git", "-C", repo, "branch", "-M", "master"], top, env)
            run(["git", "-C", repo, "remote", "add", "origin", remote], top, env)
            if config_if_asked:
                run(["git", "-C", repo, "config", "push.gpgsign", "if-asked"], top, env)
        push_option = rng.choice([None, "--signed=if-asked", "--signed=false", "--signed=true",
                                  "--signed=", "--signed=0", "--signed=OFF", "--signed=ON",
                                  "--signed=1", "--signed=If-Asked"])
        args = ["push"] + ([push_option] if push_option else []) + ["--dry-run", "origin", "master"]
    elif command == "push-signed":
        env["SIGN_FAIL"] = "0"
        push_mode = rng.choice(["--signed", "--signed=true", "--signed=if-asked", "--signed=ON",
                                "--signed=1", "--signed=If-Asked", "config-true", "config-if-asked"])
        remote = os.path.join(top, "signed-remote.git")
        init_remote = ["git", "init", "--bare", "-q"]
        if object_format == "sha256":
            init_remote.append("--object-format=sha256")
        run(init_remote + [remote], top, env)
        run(["git", "--git-dir", remote, "config", "receive.certNonceSeed", "test-seed"], top, env)
        run(["git", "--git-dir", remote, "config", "receive.certNonceSlop",
             str(rng.choice([0, 1, 30]))], top, env)
        run(["git", "--git-dir", remote, "config", "gpg.program", signer], top, env)
        if push_ssh:
            run(["git", "--git-dir", remote, "config", "gpg.format", "ssh"], top, env)
            run(["git", "--git-dir", remote, "config", "gpg.ssh.allowedSignersFile", ssh_allowed], top, env)
        elif push_x509:
            run(["git", "--git-dir", remote, "config", "gpg.format", "x509"], top, env)
            run(["git", "--git-dir", remote, "config", "gpg.x509.program", signer], top, env)
        hook_log = os.path.join(top, "push-cert-hook.log")
        hook_path = os.path.join(remote, "hooks", "pre-receive")
        with open(hook_path, "w", encoding="utf-8") as f:
            f.write("#!/bin/sh\nprintf '%s|%s|%s|%s\\n' \"$GIT_PUSH_CERT_STATUS\" \"")
            f.write("$GIT_PUSH_CERT_SIGNER\" \"$GIT_PUSH_CERT_KEY\" \"")
            f.write("$GIT_PUSH_CERT_NONCE_STATUS\" >> %s\ncat >/dev/null\n" % shlex.quote(hook_log))
        os.chmod(hook_path, 0o755)
        for repo in repos:
            run(["git", "-C", repo, "-c", "commit.gpgSign=false",
                 "commit", "--allow-empty", "-qm", "base"], top, env)
            run(["git", "-C", repo, "branch", "-M", "master"], top, env)
            run(["git", "-C", repo, "remote", "add", "origin", remote], top, env)
            if push_mode == "config-true":
                run(["git", "-C", repo, "config", "push.gpgsign", "true"], top, env)
            elif push_mode == "config-if-asked":
                run(["git", "-C", repo, "config", "push.gpgsign", "if-asked"], top, env)
        args = ["push"] + ([push_mode] if push_mode.startswith("--") else []) + ["origin", "master"]
    elif command == "ref-sign":
        for repo in repos:
            run(["git", "-C", repo, "commit", "--allow-empty", "-q", "-S", "-m", "signed"], top, env)
        args = ["for-each-ref", "--format=%(refname) %(signature:grade) %(signature:signer) %(signature:key) %(signature:fingerprint) %(signature:primarykeyfingerprint) %(signature:trustlevel) %(signature)", "refs/heads"]
    elif command == "commit":
        for repo in repos:
            with open(os.path.join(repo, "input"), "w", encoding="utf-8") as f:
                f.write("seed %d case %d\n" % (seed, case))
            run(["git", "-C", repo, "add", "input"], top, env)
        args = ["commit", "-q", option, "-m", message]
        if not message:
            args.insert(2, "--allow-empty-message")
        if rng.randrange(8) == 0:
            args[-2:] = ["-F", "missing-message"]
    elif command == "tag":
        tag_opts = ["-s", "--sign", "-uTESTKEY", "--local-user=TESTKEY", "--no-sign", "-a"]
        tag_opt = rng.choice(tag_opts)
        for repo in repos:
            run(["git", "-C", repo, "-c", "commit.gpgSign=false",
                 "commit", "--allow-empty", "-qm", "base"], top, env)
        args = ["tag", tag_opt]
        if tag_opt == "-uTESTKEY":
            args = ["tag", "-u", "TESTKEY"]
        if tag_opt in ("-s", "--sign") and rng.randrange(3) == 0:
            args += ["--no-sig", "-m", message, "v1"]
        elif rng.randrange(4) == 0:
            args += ["-F", "-", "v1"]
        else:
            args += ["-m", message, "v1"]
    elif command in ("verify-commit", "verify-tag", "tag-verify", "ssh-verify", "x509-verify"):
        env["SIGN_FAIL"] = "0"
        trust_level = rng.choice(["undefined", "never", "marginal", "fully", "ultimate"])
        for repo in repos:
            run(["git", "-C", repo, "-c", "commit.gpgSign=false",
                 "commit", "--allow-empty", "-qS", "-m", "signed"], top, env)
            run(["git", "-C", repo, "config", "gpg.minTrustLevel", trust_level], top, env)
        if command != "verify-commit":
            for repo in repos:
                run(["git", "-C", repo, "tag", "-s", "-m", "signed", "v1"], top, env)
        env["VERIFY_FAIL"] = "1" if rng.randrange(5) == 0 else "0"
        if command in ("verify-commit", "ssh-verify", "x509-verify"):
            args = ["verify-commit", rng.choice(["--raw", "-v", "--verbose"]), "HEAD"]
        elif command == "verify-tag":
            args = ["verify-tag", rng.choice(["--raw", "-v", "--format=%(refname)"]), "v1"]
        else:
            args = ["tag", "-v"]
            if rng.randrange(2):
                args.append("--format=%(refname)")
            args.append("v1")
        if args[0] in ("verify-commit", "verify-tag"):
            form = rng.randrange(4)
            if form == 0:
                args = [args[0], "-h"]
            elif form == 1:
                args.insert(-1, "--end-of-options")
            elif form == 2 and args[0] == "verify-tag":
                args[1:2] = ["--format=%(tag)", "--no-for", "-v"]
            elif form == 3 and command in ("verify-commit", "verify-tag"):
                overrides = rng.choice([
                    ["gpg.format"], ["gpg.format=OPENPGP"],
                    ["gpg.format=invalid", "gpg.format=openpgp"],
                    ["gpg.minTrustLevel=invalid", "gpg.minTrustLevel=ultimate"],
                    ["gpg.program=./missing-verifier"],
                    ["gpg.program=missing-test-verifier"],
                    ["gpg.program=" + str(shell_signer)],
                ])
                args = [part for setting in overrides for part in ("-c", setting)] + args
    elif command in ("ssh-sign", "ssh-default", "x509-sign"):
        args = ["commit-tree", "-S", "-m", message, tree]
    else:
        if rng.randrange(4) == 0:
            option = option.replace("--gpg-sign", "--gpg-si").replace("--no-gpg-sign", "--no-gpg-si")
        args = ["commit-tree", option, "-m", message, tree]
        if rng.randrange(4) == 0:
            program = rng.choice(["missing-test-signer", str(shell_signer)])
            args = ["-c", "gpg.program=" + program] + args
    agent_env = None
    if ssh_default_mode:
        agent = subprocess.run(["ssh-agent", "-s"], cwd=top, env=env,
                               stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                               text=True, timeout=10)
        agent_env = dict(env)
        for line in agent.stdout.splitlines():
            if line.startswith("SSH_AUTH_SOCK="):
                agent_env["SSH_AUTH_SOCK"] = line.split("=", 1)[1].split(";", 1)[0]
            elif line.startswith("SSH_AGENT_PID="):
                agent_env["SSH_AGENT_PID"] = line.split("=", 1)[1].split(";", 1)[0]
        added = run(["ssh-add", "-q", ssh_key], top, agent_env)
        if added[0]:
            subprocess.run(["ssh-agent", "-k"], cwd=top, env=agent_env,
                           stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                           timeout=10)
            return False, top
        env.update({k: agent_env[k] for k in ("SSH_AUTH_SOCK", "SSH_AGENT_PID") if k in agent_env})
    g = run(["git", "-C", repos[0]] + args, top, env)
    git_cert_hook = None
    git_http_push = ngit_http_push = None
    git_http_hook = ngit_http_hook = None
    git_http_cert = ngit_http_cert = False
    if command == "push-signed":
        with open(hook_log, encoding="utf-8") as f:
            git_cert_hook = f.readlines()[-1].rstrip("\n")
        run(["git", "--git-dir", remote, "update-ref", "-d", "refs/heads/master"], top, env)
    n = run([ngit, "-C", repos[1]] + args, top, dict(env, NGIT_NO_IMAGE="1"))
    ngit_cert_hook = None
    ngit_receiver_hook = None
    if command == "push-signed":
        with open(hook_log, encoding="utf-8") as f:
            ngit_cert_hook = f.readlines()[-1].rstrip("\n")
        # Exercise ngit's receiver with the same signed push.  Keep this as a
        # separate fresh remote so the ref update has the same precondition.
        receiver = os.path.join(top, "ngit-receiver.git")
        init_receiver = ["git", "init", "--bare", "-q"]
        if object_format == "sha256":
            init_receiver.append("--object-format=sha256")
        run(init_receiver + [receiver], top, env)
        run(["git", "--git-dir", receiver, "config", "receive.certNonceSeed", "test-seed"], top, env)
        run(["git", "--git-dir", receiver, "config", "receive.certNonceSlop",
             str(rng.choice([0, 1, 30]))], top, env)
        run(["git", "--git-dir", receiver, "config", "gpg.program", signer], top, env)
        if push_ssh:
            run(["git", "--git-dir", receiver, "config", "gpg.format", "ssh"], top, env)
            run(["git", "--git-dir", receiver, "config", "gpg.ssh.allowedSignersFile", ssh_allowed], top, env)
        elif push_x509:
            run(["git", "--git-dir", receiver, "config", "gpg.format", "x509"], top, env)
            run(["git", "--git-dir", receiver, "config", "gpg.x509.program", signer], top, env)
        receiver_log = os.path.join(top, "ngit-receiver-hook.log")
        open(receiver_log, "w", encoding="utf-8").close()
        receiver_hook = os.path.join(receiver, "hooks", "pre-receive")
        with open(receiver_hook, "w", encoding="utf-8") as f:
            f.write("#!/bin/sh\nprintf '%s|%s|%s|%s\\n' \"$GIT_PUSH_CERT_STATUS\" \"")
            f.write("$GIT_PUSH_CERT_SIGNER\" \"$GIT_PUSH_CERT_KEY\" \"")
            f.write("$GIT_PUSH_CERT_NONCE_STATUS\" >> %s\ncat >/dev/null\n" % shlex.quote(receiver_log))
        os.chmod(receiver_hook, 0o755)
        wrapper = os.path.join(top, "ngit-receive-pack")
        with open(wrapper, "w", encoding="utf-8") as f:
            f.write("#!/bin/sh\nexec %s receive-pack \"$@\"\n" % shlex.quote(ngit))
        os.chmod(wrapper, 0o755)
        run(["git", "-C", repos[1], "config", "remote.origin.url", receiver], top, env)
        run(["git", "-C", repos[1], "config", "remote.origin.receivepack", wrapper], top, env)
        receiver_args = ["push", "--receive-pack=" + wrapper] + args[1:]
        receiver_push = run(["git", "-C", repos[1]] + receiver_args, top, env)
        with open(receiver_log, encoding="utf-8") as f:
            receiver_lines = f.readlines()
            ngit_receiver_hook = receiver_lines[-1].rstrip("\n") if receiver_lines else ""
        if receiver_push[0] != 0:
            print("seed %d case %d: ngit receiver push failed: %r" % (seed, case, receiver_push))
        elif not receiver_lines:
            print("seed %d case %d: receiver hook did not run: %r" %
                  (seed, case, receiver_push))
        http_remote = os.path.join(top, "signed-http.git")
        init_http_remote = ["git", "init", "--bare", "-q"]
        if object_format == "sha256":
            init_http_remote.append("--object-format=sha256")
        run(init_http_remote + [http_remote], top, env)
        run(["git", "--git-dir", http_remote, "config", "http.receivepack", "true"], top, env)
        run(["git", "--git-dir", http_remote, "config", "receive.certNonceSeed", "test-seed"], top, env)
        if push_ssh:
            run(["git", "--git-dir", http_remote, "config", "gpg.format", "ssh"], top, env)
            run(["git", "--git-dir", http_remote, "config", "gpg.ssh.allowedSignersFile", ssh_allowed], top, env)
        elif push_x509:
            run(["git", "--git-dir", http_remote, "config", "gpg.format", "x509"], top, env)
            run(["git", "--git-dir", http_remote, "config", "gpg.x509.program", signer], top, env)
        else:
            run(["git", "--git-dir", http_remote, "config", "gpg.program", signer], top, env)
        http_log = os.path.join(top, "signed-http-hook.log")
        http_hook = os.path.join(http_remote, "hooks", "pre-receive")
        with open(http_hook, "w", encoding="utf-8") as f:
            f.write("#!/bin/sh\nprintf '%s|%s|%s|%s\\n' \"$GIT_PUSH_CERT_STATUS\" \"")
            f.write("$GIT_PUSH_CERT_SIGNER\" \"$GIT_PUSH_CERT_KEY\" \"")
            f.write("$GIT_PUSH_CERT_NONCE_STATUS\" >> %s\ncat >/dev/null\n" % shlex.quote(http_log))
        os.chmod(http_hook, 0o755)
        with _http_fixture.SmartHTTPServer(top, tls=False) as server:
            http_url = server.url("signed-http.git")
            for repo in repos:
                run(["git", "-C", repo, "config", "remote.origin.url", http_url], top, env)
            git_http_push = run(["git", "-C", repos[0]] + args, top, env)
            git_http_cert = any(b"push-cert\0" in request[3] for request in server.requests)
            with open(http_log, encoding="utf-8") as f:
                lines = f.readlines()
                git_http_hook = lines[-1].rstrip("\n") if lines else ""
            run(["git", "--git-dir", http_remote, "update-ref", "-d", "refs/heads/master"], top, env)
            ngit_http_push = run([ngit, "-C", repos[1]] + args, top, dict(env, NGIT_NO_IMAGE="1"))
            ngit_http_cert = any(b"push-cert\0" in request[3] for request in server.requests)
            with open(http_log, encoding="utf-8") as f:
                lines = f.readlines()
                ngit_http_hook = lines[-1].rstrip("\n") if lines else ""
    if agent_env:
        subprocess.run(["ssh-agent", "-k"], cwd=top, env=agent_env,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                       timeout=10)
    left, right = snapshot(repos[0]), snapshot(repos[1])
    if (g != n or left != right or git_cert_hook != ngit_cert_hook or
            (command == "push-signed" and (ngit_cert_hook != ngit_receiver_hook or
             git_http_push != ngit_http_push or
             (git_http_hook or "").split("|")[:3] != (ngit_http_hook or "").split("|")[:3] or
             not git_http_cert or not ngit_http_cert))):
        print("seed %d case %d: %r" % (seed, case, args))
        for label, value in (("git", g), ("ngit", n)):
            print("%s status=%d stdout=%r stderr=%r" % (label, value[0], value[1], value[2]))
        for path in sorted(set(left) | set(right)):
            if left.get(path) != right.get(path):
                print("state differs: %s (%s, %s)" %
                      (path, len(left.get(path, b"")), len(right.get(path, b""))))
                if path.startswith(".git/refs/"):
                    print("  git=%r ngit=%r" % (left.get(path), right.get(path)))
        if git_cert_hook != ngit_cert_hook:
            print("push certificate hook differs: git=%r ngit=%r" % (git_cert_hook, ngit_cert_hook))
        if command == "push-signed" and ngit_cert_hook != ngit_receiver_hook:
            print("ngit receiver hook differs: sender=%r receiver=%r" %
                  (ngit_cert_hook, ngit_receiver_hook))
        if command == "push-signed" and (git_http_push != ngit_http_push or
                                          git_http_hook != ngit_http_hook):
            print("signed HTTP push differs: git=%r ngit=%r hooks=%r/%r certs=%r/%r" %
                  (git_http_push, ngit_http_push, git_http_hook, ngit_http_hook,
                   git_http_cert, ngit_http_cert))
        if keep:
            print("kept %s" % top)
        return False, top
    shutil.rmtree(top)
    return True, top


def stateless_push_cases(ngit):
    """Compare signed smart HTTP pushes into Git and ngit receive-pack."""
    with tempfile.TemporaryDirectory(prefix="ngit-sign-http-") as top:
        os.chdir(top)
        home = os.path.join(top, "home")
        os.mkdir(home)
        env = dict(os.environ, HOME=home, GIT_CONFIG_NOSYSTEM="1",
                   GIT_CONFIG_GLOBAL="/dev/null", LC_ALL="C", TZ="UTC",
                   GIT_AUTHOR_NAME="Client", GIT_AUTHOR_EMAIL="client@example.test",
                   GIT_COMMITTER_NAME="Client", GIT_COMMITTER_EMAIL="client@example.test")
        key = os.path.join(top, "client-key")
        allowed = os.path.join(top, "allowed-signers")
        hook_log = os.path.join(home, "hook")
        subprocess.run(["ssh-keygen", "-qt", "ed25519", "-N", "", "-f", key],
                       cwd=top, env=env, check=True, capture_output=True)
        with open(key + ".pub", encoding="utf-8") as public, open(allowed, "w", encoding="utf-8") as stream:
            stream.write("release@example.test " + public.read())

        def git(*args):
            return subprocess.run(["git", *args], cwd=top, env=env, check=True, capture_output=True)

        git("init", "-q", "--object-format=sha256", "client")
        git("-C", "client", "commit", "--allow-empty", "-qm", "start")
        git("-C", "client", "config", "gpg.format", "ssh")
        git("-C", "client", "config", "user.signingKey", key)

        def receive_backend(argv, **kwargs):
            request = kwargs["env"]
            if request["QUERY_STRING"] == "service=git-receive-pack":
                options = ["--advertise-refs"]
                header = b"# service=git-receive-pack\n"
                prefix = ("%04x" % (len(header) + 4)).encode() + header + b"0000"
                kind = b"advertisement"
            elif request["PATH_INFO"] == "/server.git/git-receive-pack":
                options = []
                prefix = b""
                kind = b"result"
            else:
                return subprocess.run(argv, **kwargs)
            result = subprocess.run([ngit, "receive-pack", "--stateless-rpc", *options, "."],
                                    cwd=os.path.join(request["GIT_PROJECT_ROOT"], "server.git"),
                                    **kwargs)
            response = b"Content-Type: application/x-git-receive-pack-" + kind + b"\r\n\r\n"
            if result.returncode:
                response = b"Status: 500 Backend failed\r\n" + response
            result.stdout = response + prefix + result.stdout
            return result

        failures = 0
        for slop in (0, 10):
            observations = []
            for exe in ("git", ngit):
                case = tempfile.mkdtemp(dir=top)
                remote = os.path.join(case, "server.git")
                git("init", "-q", "--bare", "--object-format=sha256", remote)
                for name, value in (("receive.certNonceSeed", "sign-random HTTP fixture"),
                                    ("receive.certNonceSlop", str(slop)),
                                    ("gpg.ssh.allowedSignersFile", allowed)):
                    git("-C", remote, "config", name, value)
                hook = os.path.join(remote, "hooks", "pre-receive")
                with open(hook, "w", encoding="utf-8") as stream:
                    stream.write("""#!/bin/sh
certificate=$(git cat-file blob "$GIT_PUSH_CERT") || exit 1
{
    printf '%s\\n' "$GIT_PUSH_CERT_STATUS" "$GIT_PUSH_CERT_SIGNER" "$GIT_PUSH_CERT_KEY"
    printf '%s\\n' "$GIT_PUSH_CERT_NONCE_STATUS"
    test -z "$GIT_PUSH_CERT_NONCE_SLOP" || echo "slop exported"
    pusher=$(printf '%s\\n' "$certificate" | sed -n '2s/ [0-9][0-9]* [+-][0-9][0-9][0-9][0-9]$//p')
    printf '%s\\n' "$pusher"
    sent_nonce=$(printf '%s\\n' "$certificate" | sed -n 's/^nonce //p')
    if test "$GIT_PUSH_CERT_NONCE" = "$sent_nonce"; then echo same; else echo different; fi
} >"$HOME/hook"
""")
                os.chmod(hook, 0o755)
                if os.path.exists(hook_log):
                    os.unlink(hook_log)
                with _http_fixture.SmartHTTPServer(
                    case, tls=False, before_rpc=lambda: time.sleep(1.2),
                    backend_env=dict(env, NGIT_NO_IMAGE="1"),
                    run_process=receive_backend if exe == ngit else None,
                ) as server:
                    url = server.url("server.git")
                    status, stdout, stderr = run(
                        [exe, "-C", "client", "push", "--signed", url, "HEAD:refs/heads/release"],
                        top, dict(env, NGIT_NO_IMAGE="1"))
                hook_result = b""
                if os.path.exists(hook_log):
                    with open(hook_log, "rb") as stream:
                        hook_result = stream.read()
                observations.append((status, stdout, stderr.replace(url.encode(), b"URL"),
                                     hook_result, git("-C", remote, "show-ref").stdout
                                     if not status else b"", server.errors))
            if observations[0] != observations[1]:
                failures += 1
                print("smart HTTP signed push, slop %s: Git %r, ngit %r" % (slop, *observations))
        return 2, failures


def verification_cases(ngit):
    """Compare signed objects and verification options in SHA-1 and SHA-256."""
    count = failures = 0
    with tempfile.TemporaryDirectory(prefix="ngit-sign-verifier-") as top:
        os.chdir(top)
        env = dict(os.environ, HOME=top, GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null",
                   LC_ALL="C", NGIT_NO_IMAGE="1", GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@example.test",
                   GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@example.test",
                   GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
        signer = os.path.join(top, "verifier")
        with open(signer, "w", encoding="utf-8") as stream:
            stream.write("""#!/bin/sh
case " $* " in *' --verify '*)
    while test "$1" != --verify; do shift; done
    sed -n '2p' "$2" >&2
    printf 'verification diagnostic\\n' >&2
    grep '^gpgsig' >&2 || true
    printf '%s\\n' '[GNUPG:] NEWSIG' '[GNUPG:] GOODSIG 1234 Test' '[GNUPG:] TRUST_ULTIMATE 0 pgp'
    ;;
*)
    cat >/dev/null
    if test "${FAIL_SIGN-}" = 1; then printf 'signing failed\\n' >&2; exit 2; fi
    printf '%s\\n' '-----BEGIN PGP SIGNATURE-----' 'signed-tag' '-----END PGP SIGNATURE-----'
    printf '\\n[GNUPG:] SIG_CREATED D 1 10 00 1700000000 TESTKEY\\n' >&2
    ;;
esac
""")
        os.chmod(signer, 0o755)

        def git(*args, data=None):
            return subprocess.run(["git", *args], cwd=top, env=env, input=data,
                                  check=True, capture_output=True).stdout

        for object_format in ("sha1", "sha256"):
            repo = os.path.join(top, object_format)
            linked = repo + "-linked"
            bare = repo + ".git"
            git("init", "-q", "-b", "main", "--object-format=" + object_format, repo)
            git("-C", repo, "config", "gpg.program", signer)
            tree = git("-C", repo, "hash-object", "-w", "-t", "tree", "--stdin", data=b"").strip()
            identity = b"\nauthor A <a@example.test> 1700000000 +0000\ncommitter C <c@example.test> 1700000000 +0000\n"
            armor = b" -----BEGIN PGP SIGNATURE-----\n %s\n -----END PGP SIGNATURE-----\n"
            signature_headers = (b"gpgsig" + armor % b"sha1 signature"
                                 + b"gpgsig-sha256" + armor % b"sha256 signature")
            commit = b"tree " + tree + identity + signature_headers + b"\nfixture\n"
            oid = git("-C", repo, "hash-object", "-w", "-t", "commit", "--stdin", data=commit).strip().decode()
            git("-C", repo, "update-ref", "refs/heads/main", oid)
            git("-C", repo, "tag", "-s", "-m", "signed", "version-é")
            git("-C", repo, "tag", "-a", "-m", "unsigned", "unsigned-é")
            git("-C", repo, "worktree", "add", "-q", "--detach", linked, oid)
            git("clone", "-q", "--bare", repo, bare)
            git("-C", bare, "config", "gpg.program", signer)
            subdir = os.path.join(linked, "sub dir")
            os.mkdir(subdir)
            checks = [
                (bare, ["verify-commit", "--verb", "main"]),
                (subdir, ["verify-commit", "-vv", "HEAD", "--", "not-found", "HEAD"]),
                (subdir, ["verify-commit", "HEAD^{tree}", "HEAD"]),
                (repo, ["show", "--show-signature", "version-é"]),
                (repo, ["verify-tag", "-v", "unsigned-é"]),
                (repo, ["verify-tag", "--raw", "--format=%(refname)", "version-é"]),
                (repo, ["verify-tag", "--format=%(bad-field)", "not-found"]),
                (repo, ["tag", "-v", "version-é", "--", "unsigned-é"]),
                (repo, ["tag", "-v", "HEAD", "version-é"]),
            ]
            for cwd, args in checks:
                expected = run(["git", *args], cwd, env)
                actual = run([ngit, *args], cwd, env)
                count += 1
                if expected != actual:
                    failures += 1
                    print("%s %r: Git %r, ngit %r" % (object_format, args, expected, actual))

            for cwd in (bare, subdir):
                msg_path = git("-C", cwd, "rev-parse", "--path-format=absolute",
                               "--git-path", "TAG_EDITMSG").decode().strip()
                args = ["tag", "-s", "-m", "rejected", "signing-failure"]
                env_fail = dict(env, FAIL_SIGN="1")
                observations = []
                for exe in ("git", ngit):
                    with open(msg_path, "wb") as stream:
                        stream.write(b"earlier message\n")
                    result = run([exe, *args], cwd, env_fail)
                    with open(msg_path, "rb") as stream:
                        saved = stream.read()
                    observations.append((result, saved, git("-C", cwd, "show-ref")))
                expected, actual = observations
                count += 1
                if expected != actual or not expected[0][0]:
                    failures += 1
                    print("%s signed tag failure in %s: Git %r, ngit %r" %
                          (object_format, cwd, expected, actual))

            for name in ("one", "two"):
                git("-C", repo, "switch", "-qc", name, "main")
                with open(os.path.join(repo, name), "w", encoding="utf-8") as stream:
                    stream.write(name + "\n")
                git("-C", repo, "add", name)
                git("-C", repo, "commit", "-qS", "-m", name)
                git("-C", repo, "tag", "-sm", "Signed tag " + name, "tag-" + name)
            git("-C", repo, "switch", "-q", "main")
            merge_cases = [
                [["merge", "--no-edit", "-S", "tag-one", "tag-two"]],
                [["merge", "--no-edit", "--no-ff", "--no-commit", "tag-one"],
                 ["commit", "--no-edit", "-S"]],
                [["merge", "--no-edit", "--no-ff", "-S", "tag-one"],
                 ["commit", "--amend", "--no-edit", "--no-gpg-sign"]],
            ]
            for commands in merge_cases:
                observed = []
                for exe in ("git", ngit):
                    git("-C", repo, "reset", "--hard", "-q", oid)
                    results = [run([exe, *args], repo, env) for args in commands]
                    results.append(run([exe, "log", "-1", "--show-signature", "--pretty=raw"], repo, env))
                    results.append(run([exe, "log", "-3", "--show-signature", "--oneline", "--graph"], repo, env))
                    observed.append((results, git("-C", repo, "cat-file", "commit", "HEAD")))
                count += 1
                if observed[0] != observed[1]:
                    failures += 1
                    print("%s %r: Git %r, ngit %r" % (object_format, commands, *observed))

            git("-C", repo, "update-ref", "CHERRY_PICK_HEAD", "refs/heads/one")
            rebase_state = os.path.join(repo, ".git", "rebase-merge")
            os.mkdir(rebase_state)
            args = ["commit", "--amend", "--no-edit", "--allow-empty", "--no-gpg-sign"]
            observed = []
            for exe in ("git", ngit):
                before = git("-C", repo, "show-ref", "--head")
                result = run([exe, *args], repo, env)
                after = git("-C", repo, "show-ref", "--head")
                observed.append((result, before == after))
            count += 1
            if observed[0] != observed[1]:
                failures += 1
                print("%s rebase cherry-pick amend: Git %r, ngit %r" % (object_format, *observed))
            os.rmdir(rebase_state)
            git("-C", repo, "update-ref", "-d", "CHERRY_PICK_HEAD")

            git("-C", repo, "switch", "-q", "one")
            observed = []
            for exe in ("git", ngit):
                failure_env = dict(env, FAIL_SIGN="1")
                rebase = run([exe, "rebase", "-f", "HEAD^", "-S"], repo, failure_env)
                files = ("CHERRY_PICK_HEAD", "REBASE_HEAD", "rebase-merge/git-rebase-todo")
                paths = [Path(repo) / ".git" / name for name in files]
                state = tuple(path.read_bytes() if path.is_file() else None for path in paths)
                index = git("-C", repo, "ls-files", "--stage")
                amend = run([exe, *args], repo, failure_env)
                observed.append((rebase, state, index, amend))
                git("-C", repo, "rebase", "--abort")
            count += 1
            if observed[0] != observed[1]:
                failures += 1
                print("%s signed rebase failure: Git %r, ngit %r" % (object_format, *observed))
    return count, failures


def x509_fixture_key(cwd, env):
    """Generate a temporary certificate, import it and trust it for this test."""
    def invoke(*args):
        return subprocess.run(args, cwd=cwd, env=env, check=True, capture_output=True).stdout

    invoke("openssl", "req", "-new", "-newkey", "rsa:2048", "-x509", "-nodes",
           "-keyout", "key.pem", "-out", "cert.pem", "-days", "2",
           "-subj", "/CN=Signing/emailAddress=test@example.test")
    invoke("openssl", "pkcs12", "-export", "-inkey", "key.pem", "-in", "cert.pem",
           "-keypbe", "PBE-SHA1-3DES", "-certpbe", "PBE-SHA1-3DES", "-macalg", "sha1",
           "-passout", "pass:", "-out", "key.p12")
    invoke("gpgsm", "--batch", "--pinentry-mode", "loopback", "--passphrase", "", "--import", "key.p12")
    listing = invoke("gpgsm", "--with-colons", "--fingerprint", "--list-secret-keys")
    fingerprint = next(line.split(b":")[9].decode("ascii")
                       for line in listing.splitlines() if line.startswith(b"fpr:"))
    (Path(env["GNUPGHOME"]) / "trustlist.txt").write_text(fingerprint + " S relax\n", encoding="ascii")
    invoke("gpgconf", "--homedir", env["GNUPGHOME"], "--reload", "gpg-agent")
    return fingerprint


def cross_signature_cases(ngit):
    """Compare both verifiers on the exact signature each producer wrote."""
    count = 9
    failures = 0
    with tempfile.TemporaryDirectory(prefix="ngit-sign-cross-") as top:
        os.chdir(top)
        gpg_home = os.path.join(top, "gnupg")
        os.mkdir(gpg_home, 0o700)
        env = dict(os.environ, HOME=top, GNUPGHOME=gpg_home, GIT_CONFIG_NOSYSTEM="1",
                   GIT_CONFIG_GLOBAL="/dev/null", LC_ALL="C", NGIT_NO_IMAGE="1",
                   GIT_AUTHOR_NAME="Tester", GIT_AUTHOR_EMAIL="test@example.test",
                   GIT_COMMITTER_NAME="Tester", GIT_COMMITTER_EMAIL="test@example.test")
        ssh_key = os.path.join(top, "key with spaces")
        allowed = os.path.join(top, "allowed")
        subprocess.run(["ssh-keygen", "-qt", "ed25519", "-N", "", "-f", ssh_key],
                       cwd=top, env=env, check=True, capture_output=True)
        with open(ssh_key + ".pub", encoding="utf-8") as public, open(allowed, "w", encoding="utf-8") as stream:
            stream.write("release@example.test " + public.read())

        def git(*args):
            return subprocess.run(["git", *args], cwd=top, env=env, check=True, capture_output=True)

        try:
            subprocess.run(["gpg", "--batch", "--pinentry-mode", "loopback",
                            "--passphrase", "", "--quick-gen-key",
                            "Tester <test@example.test>", "ed25519", "sign", "never"],
                           cwd=top, env=env, check=True, capture_output=True)
            # A first verification can update the trust database and emit extra raw records.
            subprocess.run(["gpg", "--batch", "--check-trustdb"],
                           cwd=top, env=env, check=True, capture_output=True)
            formats = [("openpgp", "test@example.test"), ("ssh", "~/key with spaces")]
            if shutil.which("openssl") and shutil.which("gpgsm"):
                formats.append(("x509", x509_fixture_key(top, env)))
                count += 4
            else:
                print("X.509 cross-signature cases require openssl and gpgsm")
            for algorithm, key in formats:
                git("init", "-q", "-b", "main", algorithm)
                git("-C", algorithm, "config", "gpg.format", algorithm)
                git("-C", algorithm, "config", "user.signingKey", key)
                git("-C", algorithm, "config", "gpg.ssh.allowedSignersFile", "~/allowed")
                for producer in ("git", ngit):
                    sign = ["-C", algorithm, "commit", "--allow-empty", "--gpg-sign=", "-qm", "signed"]
                    status, _, diagnostic = run([producer, *sign], top, env)
                    if status:
                        failures += 1
                        print("%s signing with %s failed: %r" % (algorithm, producer, diagnostic))
                        continue
                    args = ["-C", algorithm, "verify-commit", "-v", "--raw", "HEAD"]
                    expected = run(["git", *args], top, env)
                    actual = run([ngit, *args], top, env)
                    if expected != actual or expected[0]:
                        failures += 1
                        print("%s signed by %s: Git %r, ngit %r" % (algorithm, producer, expected, actual))
                    if algorithm == "x509":
                        tag = "cert-git" if producer == "git" else "cert-ngit"
                        status, _, diagnostic = run([producer, "-C", algorithm, "tag", "-sm",
                                                     "signed tag", tag], top, env)
                        if status:
                            failures += 1
                            print("X.509 tag signing with %s failed: %r" % (producer, diagnostic))
                            continue
                        args = ["-C", algorithm, "verify-tag", "-v", "--raw", tag]
                        expected = run(["git", *args], top, env)
                        actual = run([ngit, *args], top, env)
                        if expected != actual or expected[0]:
                            failures += 1
                            print("X.509 tag signed by %s: Git %r, ngit %r" % (producer, expected, actual))
            git("-C", "ssh", "config", "gpg.ssh.revocationFile", "missing-revocations")
            refs = ["-C", "ssh", "for-each-ref", "--format=%(signature:grade) %(signature:signer)"]
            for known_principal in (True, False):
                if not known_principal:
                    with open(allowed, "w", encoding="utf-8"):
                        pass
                expected = run(["git", *refs], top, env)
                actual = run([ngit, *refs], top, env)
                if expected != actual or expected[0]:
                    failures += 1
                    print("SSH revocation with known principal %s: Git %r, ngit %r" %
                          (known_principal, expected, actual))
            git("-C", "ssh", "config", "--unset", "user.signingKey")
            tree = git("-C", "ssh", "rev-parse", "HEAD^{tree}").stdout.decode().strip()
            for helper in ("./missing-key-command", "printf %s not-a-key; true", "printf 'unterminated"):
                args = ["-C", "ssh", "-c", "gpg.ssh.defaultKeyCommand=" + helper,
                        "commit-tree", "-S", "-m", "sign with default key", tree]
                expected = run(["git", *args], top, env)
                actual = run([ngit, *args], top, env)
                if expected != actual or not expected[0]:
                    failures += 1
                    print("SSH default key command %r: Git %r, ngit %r" % (helper, expected, actual))
        finally:
            subprocess.run(["gpgconf", "--homedir", gpg_home, "--kill", "all"],
                           cwd=top, env=env, check=True, capture_output=True)
    return count, failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--cases", type=int, default=10)
    parser.add_argument("--keep", action="store_true")
    parser.add_argument("--compatibility", action="store_true",
                        help="also exercise verification options and smart HTTP receive-pack")
    a = parser.parse_args()
    seeds = []
    for part in a.seeds.split(","):
        lo, _, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi or lo) + 1))
    ngit = os.path.abspath(a.ngit)
    start, total, failed, n = time.time(), 0, 0, 0
    while n < len(seeds) or (a.seconds and time.time() - start < a.seconds):
        seed = seeds[n] if n < len(seeds) else seeds[-1] + n - len(seeds) + 1
        for case in range(a.cases):
            ok, top = one(seed, case, ngit, a.keep)
            total += 1
            if not ok:
                failed += 1
                if not a.keep:
                    shutil.rmtree(top, ignore_errors=True)
        n += 1
    print("%d seeds, %d cases, %d differences" % (n, total, failed))
    if a.compatibility:
        for exercise in (stateless_push_cases, verification_cases, cross_signature_cases):
            count, errors = exercise(ngit)
            print("%s: %d compatibility cases, %d differences" % (exercise.__name__, count, errors))
            failed += errors
    return 1 if not total or failed else 0


if __name__ == "__main__":
    sys.exit(main())
