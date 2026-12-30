#!/usr/bin/env python3
"""Hand-written signing option cases; Git supplies every expected result."""
import os
import shutil
import subprocess
import sys


CASES = [
    ("commit", ["--allow-empty", "-S", "-m", "signed"]),
    ("commit", ["--allow-empty", "-STESTKEY", "-m", "signed"]),
    ("commit", ["--allow-empty", "--gpg-sign", "-m", "signed"]),
    ("commit", ["--allow-empty", "--gpg-sign=TESTKEY", "-m", "signed"]),
    ("commit", ["--allow-empty", "--no-gpg-sign", "-m", "plain"]),
    ("commit", ["--allow-empty", "--quiet", "-S", "-m", "quiet"]),
    ("commit", ["--allow-empty", "--message=signed"]),
    ("commit", ["--allow-empty", "--allow-empty-message", "-m", ""]),
    ("commit", ["--allow-empty", "--author=Other <other@example.test>", "-S", "-m", "author"]),
    ("commit", ["--amend", "--no-edit", "--no-gpg-sign"]),
    ("commit", ["--dry-run", "--allow-empty", "-m", "dry"]),
    ("commit", ["--no-verify", "--allow-empty", "-m", "hooks"]),
    ("tag", ["-s", "-m", "signed", "v2"]),
    ("tag", ["--sign", "-m", "signed", "v2"]),
    ("tag", ["-u", "TESTKEY", "-m", "signed", "v2"]),
    ("tag", ["--local-user=TESTKEY", "-m", "signed", "v2"]),
    ("tag", ["--no-sign", "-a", "-m", "plain", "v2"]),
    ("tag", ["-a", "-m", "annotated", "v2"]),
    ("tag", ["-f", "-s", "-m", "replace", "v1"]),
    ("tag", ["--force", "-a", "-m", "replace", "v1"]),
    ("tag", ["--list", "v*"]),
    ("tag", ["-l", "--format=%(refname) %(contents:signature)", "v1"]),
    ("tag", ["-d", "v1"]),
    ("verify-commit", ["HEAD"]),
    ("verify-commit", ["-v", "HEAD"]),
    ("verify-commit", ["--verbose", "HEAD"]),
    ("verify-commit", ["--raw", "HEAD"]),
    ("verify-commit", ["--", "HEAD"]),
    ("verify-tag", ["v1"]),
    ("verify-tag", ["-v", "v1"]),
    ("verify-tag", ["--verbose", "v1"]),
    ("verify-tag", ["--raw", "v1"]),
    ("verify-tag", ["--format=%(refname)", "v1"]),
    ("tag", ["-v", "v1"]),
    ("tag", ["-v", "--format=%(refname)", "v1"]),
    ("log", ["--show-signature", "-1"]),
    ("log", ["--format=%G?", "-1"]),
    ("log", ["--format=%GG", "-1"]),
    ("log", ["--format=%GS", "-1"]),
    ("log", ["--format=%GK", "-1"]),
    ("log", ["--format=%GF", "-1"]),
    ("log", ["--format=%GP", "-1"]),
    ("log", ["--format=%GT", "-1"]),
    ("show", ["--show-signature", "--no-patch", "HEAD"]),
    ("show", ["--format=%G?", "--no-patch", "HEAD"]),
    ("show", ["--format=%GG", "--no-patch", "HEAD"]),
    ("show", ["--format=%GS", "--no-patch", "HEAD"]),
    ("show", ["--format=%GK", "--no-patch", "HEAD"]),
    ("show", ["--format=%GT", "--no-patch", "HEAD"]),
    ("for-each-ref", ["--format=%(refname) %(signature:grade)"]),
    ("for-each-ref", ["--format=%(signature:signer)"]),
    ("for-each-ref", ["--format=%(signature:key)"]),
    ("for-each-ref", ["--format=%(signature:fingerprint)"]),
    ("for-each-ref", ["--format=%(signature:primarykeyfingerprint)"]),
    ("for-each-ref", ["--format=%(signature:trustlevel)"]),
    ("for-each-ref", ["--format=%(signature)"]),
    ("merge", ["--verify-signatures", "topic"]),
    ("merge", ["--no-verify-signatures", "topic"]),
    ("merge", ["--ff-only", "topic"]),
    ("merge", ["--no-ff", "--no-edit", "topic"]),
    ("commit-tree", ["-S", "-m", "tree-sign", "$TREE", "-p", "HEAD"]),
    ("commit-tree", ["--gpg-sign=TESTKEY", "-m", "tree-sign", "$TREE", "-p", "HEAD"]),
    ("commit-tree", ["--no-gpg-sign", "-m", "tree-plain", "$TREE", "-p", "HEAD"]),
    ("commit", ["--unknown-sign-option"]),
    ("tag", ["--unknown-sign-option"]),
    ("commit", ["--gpg-si", "--allow-empty", "-m", "prefix"]),
    ("verify-commit", []),
    ("verify-tag", []),
    ("commit", ["--author"]),
    ("commit-tree", ["$TREE"]),
    ("log", ["--output=../missing/out", "-1"]),
    ("log", ["--name-only", "--format=oneline", "topic", "-1"]),
    ("show", ["--name-only", "--format=oneline", "topic"]),
    ("tag", ["--"]),
    ("log", ["--", "-dash"]),
    ("push", ["--signed=false", "origin", "master"]),
    ("push", ["--signed=if-asked", "origin", "master"]),
    ("push", ["--signed=true", "origin", "master"]),
    ("push", ["--signed", "--porcelain", "origin", "master"]),
    ("push", ["origin", "master"]),
]


def run(args, cwd, env):
    p = subprocess.run(args, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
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
            if (rel.startswith(("objects/", "refs/", "logs/")) or
                    rel in ("HEAD", "packed-refs", "ORIG_HEAD", "MERGE_HEAD",
                            "MERGE_MSG", "CHERRY_PICK_HEAD", "REBASE_HEAD")):
                with open(path, "rb") as f:
                    result[rel] = f.read()
    for root, dirs, files in os.walk(repo):
        dirs[:] = sorted(d for d in dirs if d != ".git")
        for name in sorted(files):
            path = os.path.join(root, name)
            with open(path, "rb") as f:
                result[os.path.relpath(path, repo)] = f.read()
    staged = subprocess.run(["git", "-C", repo, "ls-files", "--stage", "-z"],
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                            env=dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null"))
    result[".git/index-entries"] = staged.stdout
    return result


def main():
    ngit = os.path.abspath(sys.argv[1])
    root = os.getcwd()
    env = dict(os.environ, HOME=os.path.join(root, "home"),
               GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               LC_ALL="C", TZ="UTC", GIT_AUTHOR_NAME="Test",
               GIT_AUTHOR_EMAIL="test@example.com", GIT_COMMITTER_NAME="Test",
               GIT_COMMITTER_EMAIL="test@example.com",
               GIT_AUTHOR_DATE="@1700000000 +0000",
               GIT_COMMITTER_DATE="@1700000000 +0000", SIGN_FAIL="0", VERIFY_FAIL="0")
    os.mkdir(env["HOME"])
    signer = os.path.join(root, "fake-gpg")
    with open(signer, "w", encoding="utf-8") as f:
        f.write("""#!/bin/sh
cat >/dev/null
case " $* " in
  *' --verify '*)
    printf '%s\\n' '[GNUPG:] NEWSIG'
    printf '%s\\n' '[GNUPG:] KEY_CONSIDERED 00112233445566778899AABBCCDDEEFF00112233 0'
    printf '%s\\n' '[GNUPG:] SIG_ID test 2023-01-01 1700000000'
    printf '%s\\n' '[GNUPG:] GOODSIG 0011223344556677 Test User <test@example.com>'
    printf '%s\\n' '[GNUPG:] VALIDSIG 00112233445566778899AABBCCDDEEFF00112233 2023-01-01 1700000000 0 4 0 22 10 00 00112233445566778899AABBCCDDEEFF00112233'
    printf '%s\\n' '[GNUPG:] TRUST_ULTIMATE 0 pgp'
    printf '%s\\n' 'gpg: Good signature from "Test User <test@example.com>" [ultimate]' >&2
    exit 0;;
esac
printf '%s\\n' '-----BEGIN PGP SIGNATURE-----' 'fixed-signature' '-----END PGP SIGNATURE-----'
printf '%s\\n' '[GNUPG:] SIG_CREATED D 1 10 00 1700000000 TESTKEY' >&2
""")
    os.chmod(signer, 0o755)
    base = os.path.join(root, "base")
    os.mkdir(base)
    git = ["git", "-C", base]
    if run(git + ["init", "-q", "-b", "master"], root, env)[0]:
        return 1
    for key, value in (("user.name", "Test User"), ("user.email", "test@example.com"),
                       ("user.signingKey", "TESTKEY"), ("gpg.program", signer),
                       ("commit.gpgSign", "false"), ("tag.gpgSign", "false")):
        run(git + ["config", key, value], root, env)
    with open(os.path.join(base, "file"), "w", encoding="utf-8") as f:
        f.write("fixture\n")
    with open(os.path.join(base, 'quote" newline\n雪'), "w", encoding="utf-8") as f:
        f.write("quoted path\n")
    with open(os.path.join(base, "café_日本"), "w", encoding="utf-8") as f:
        f.write("utf8 path\n")
    run(git + ["add", "--all"], root, env)
    run(git + ["commit", "-q", "-m", "base"], root, env)
    run(git + ["commit", "--allow-empty", "-qS", "-m", "signed-base"], root, env)
    run(git + ["tag", "-s", "-m", "signed-tag", "v1"], root, env)
    run(git + ["checkout", "-qb", "topic"], root, env)
    with open(os.path.join(base, 'topic" file\n雪'), "w", encoding="utf-8") as f:
        f.write("topic path\n")
    run(git + ["add", "--all"], root, env)
    run(git + ["commit", "--allow-empty", "-qS", "-m", "topic"], root, env)
    run(git + ["checkout", "-q", "master"], root, env)

    failures = 0
    for number, (command, template) in enumerate(CASES, 1):
        repos = [os.path.join(root, "git-case-%d" % number),
                 os.path.join(root, "ngit-case-%d" % number)]
        for repo in repos:
            shutil.copytree(base, repo, copy_function=shutil.copy2)
        args = [x.replace("$TREE", run(["git", "-C", repos[0], "write-tree"], root, env)[1].decode().strip())
                for x in template]
        if command == "push":
            remote = os.path.join(root, "remote-%d.git" % number)
            run(["git", "init", "--bare", "-q", remote], root, env)
            run(["git", "--git-dir", remote, "config", "receive.certNonceSeed", "hand-test-seed"], root, env)
            run(["git", "--git-dir", remote, "config", "gpg.program", signer], root, env)
            for repo in repos:
                run(["git", "-C", repo, "remote", "add", "origin", remote], root, env)
            expected = run(["git", "-C", repos[0], "push"] + args, root, env)
            run(["git", "--git-dir", remote, "update-ref", "-d", "refs/heads/master"], root, env)
            actual = run([ngit, "-C", repos[1], "push"] + args, root, dict(env, NGIT_NO_IMAGE="1"))
        else:
            expected = run(["git", "-C", repos[0], command] + args, root, env)
            actual = run([ngit, "-C", repos[1], command] + args, root, dict(env, NGIT_NO_IMAGE="1"))
        left, right = snapshot(repos[0]), snapshot(repos[1])
        if expected != actual or left != right:
            failures += 1
            print("case %d %s %r: git=%r ngit=%r" % (number, command, args, expected, actual))
            for path in sorted(set(left) | set(right)):
                if left.get(path) != right.get(path):
                    print("  state differs: %s" % path)
        shutil.rmtree(repos[0])
        shutil.rmtree(repos[1])
    print("sign-manual-cases: %d cases, %d differences" % (len(CASES), failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
