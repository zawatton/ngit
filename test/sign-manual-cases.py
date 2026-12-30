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

# Operand and option forms from the verify-commit, verify-tag, and commit-tree synopses.
CASES += [
    ('commit-tree', ['-h']),
    ('commit-tree', ['--']),
    ('commit-tree', ['']),
    ('commit-tree', ['-']),
    ('commit-tree', ['-p']),
    ('commit-tree', ['-m']),
    ('commit-tree', ['-F']),
    ('commit-tree', ['-F', 'missing', '$TREE']),
    ('commit-tree', ['-F', '-', '-S', '$TREE']),
    ('commit-tree', ['-m', '', '-S', '$TREE']),
    ('commit-tree', ['-m', 'one', '-F', 'file', '-m', 'two', '-S', '$TREE']),
    ('commit-tree', ['-Ffile', '-S', '$TREE']),
    ('commit-tree', ['-m', 'one', '-p', 'HEAD', '-p', 'topic', '-S', '$TREE']),
    ('commit-tree', ['-m', 'one', '-pHEAD', '-pHEAD', '-S', '$TREE']),
    ('commit-tree', ['-m', 'one', '-p', '$TREE', '$TREE']),
    ('commit-tree', ['-m', 'one', 'HEAD']),
    ('commit-tree', ['-m', 'one', '--gpg-si', '$TREE']),
    ('commit-tree', ['--no-gpg-si', '-m', 'one', '$TREE']),
    ('commit-tree', ['-m', 'one', '--', '$TREE']),
    ('commit-tree', ['--end-of-options', '$TREE']),
    ('commit-tree', ['-m', 'one', '$TREE', '$TREE']),
    ('commit-tree', ['-m', 'one', '--unknown', '$TREE']),
    ('verify-commit', ['-h']),
    ('verify-commit', ['--ver', 'HEAD']),
    ('verify-commit', ['--no-ver', 'HEAD']),
    ('verify-commit', ['--raw', '--no-r', 'HEAD']),
    ('verify-commit', ['-vv', 'HEAD']),
    ('verify-commit', ['--raw=1', 'HEAD']),
    ('verify-commit', ['--no-verbose=1', 'HEAD']),
    ('verify-commit', ['--end-of-options', 'HEAD']),
    ('verify-commit', ['HEAD', 'topic', 'missing']),
    ('verify-commit', ['-v', 'missing', 'HEAD', 'topic']),
    ('verify-commit', ['']),
    ('verify-commit', ['--']),
    ('verify-commit', ['-']),
    ('verify-commit', ['--', '--raw']),
    ('verify-commit', ['HEAD^{tree}', 'v1', 'HEAD']),
    ('verify-commit', ['--unknown']),
    ('verify-commit', ['--n', 'HEAD']),
    ('verify-commit', ['--no', 'HEAD']),
    ('verify-tag', ['-h']),
    ('verify-tag', ['--raw', 'v1']),
    ('verify-tag', ['--format', '%(tag)', 'v1']),
    ('verify-tag', ['--for=%(tag)', 'v1']),
    ('verify-tag', ['--format=%(tag)', '--no-for', 'v1']),
    ('verify-tag', ['--no-format', 'v1']),
    ('verify-tag', ['--no-format=abc', 'v1']),
    ('verify-tag', ['--format']),
    ('verify-tag', ['--format', '--']),
    ('verify-tag', ['--format=', 'v1']),
    ('verify-tag', ['-v', '--raw', '--format=%(tag)', 'v1', 'missing', 'v1']),
    ('verify-tag', ['--end-of-options', 'v1']),
    ('verify-tag', ['-v', 'HEAD', 'missing', 'v1']),
    ('verify-tag', ['']),
    ('verify-tag', ['--']),
    ('verify-tag', ['-']),
    ('verify-tag', ['--', '--raw']),
    ('verify-tag', ['--unknown']),
    ('verify-tag', ['--n', 'v1']),
]

# Signing, verification, and related argument forms from the Git command synopses.
CASES += [

    # git commit
    ('commit', ['-S', '--allow-empty', '-m', '']),
    ('commit', ['-S', '--allow-empty', '-F', 'file']),
    ('commit', ['-S', '--allow-empty', '-F', 'missing']),
    ('commit', ['-S', '--allow-empty', '-F', '-']),
    ('commit', ['-S', '-m', 'tracked', '--', 'file', 'café_日本']),
    ('commit', ['-S', '-m', 'missing', '--', 'missing']),
    ('commit', ['-S', '--allow-empty', '--amend', '--no-edit']),
    ('commit', ['--gpg-sign=', '--allow-empty', '-m', 'empty key']),
    ('commit', ['--no-gpg-si', '--allow-empty', '-m', 'plain']),
    ('commit', ['--gpg-sign', '--no-gpg-sign', '--allow-empty', '-m', 'last wins']),
    ('commit', ['--gpg-sign', '--allow-empty', '-m', 'empty', '--']),
    ('commit', ['--g', '--allow-empty', '-m', 'prefix']),
    ('commit', ['--gpg-sign', '--bad-option']),
    ('commit', ['--gpg-sign', '--end-of-options', '-m', 'literal']),

    # git tag
    ('tag', ['-h']),
    ('tag', ['-s', '-F', 'file', 'v2', 'topic']),
    ('tag', ['-s', '-F', 'missing', 'v2']),
    ('tag', ['-s', '-F', '-', 'v2']),
    ('tag', ['-s', '-m', '', 'v2']),
    ('tag', ['-s', '-m', 'one', '-m', 'two', 'v2']),
    ('tag', ['-s', '--cleanup=verbatim', '-m', '  tag\n\n', 'v2']),
    ('tag', ['-s', '--trailer=Reviewed-by: Tester', '-m', 'tag', 'v2']),
    ('tag', ['-s', '--create-reflog', '-m', 'tag', 'v2']),
    ('tag', ['-s', '-m', 'tag', '--', 'v2', 'HEAD^{tree}']),
    ('tag', ['-s', '-m', 'tag', 'v2', 'missing']),
    ('tag', ['-s', '-m', 'tag', '']),
    ('tag', ['-s', '-m', 'tag', 'v2', 'HEAD', 'topic']),
    ('tag', ['-u']),
    ('tag', ['--local-u=TESTKEY', '-m', 'tag', 'v2']),
    ('tag', ['-u', '', '-m', 'tag', 'v2']),
    ('tag', ['-s', '--no-sig', '-m', 'tag', 'v2']),
    ('tag', ['-s', '--no-sign', '-m', 'tag', 'v2']),
    ('tag', ['-v', 'missing', 'v1', 'missing-again']),
    ('tag', ['--verify', '--format', '%(tag)', 'v1']),
    ('tag', ['-v', '--format=', 'v1']),
    ('tag', ['-v', '--', 'v1']),
    ('tag', ['--si', '-m', 'tag', 'v2']),
    ('tag', ['-s', '--unknown']),
    ('tag', ['-l', '-n1', '--contains', 'HEAD']),
    ('tag', ['--list', '--no-contains', 'topic']),
    ('tag', ['--list', '--points-at', 'v1']),
    ('tag', ['--list', '--merged', 'HEAD', '--no-merged', 'topic']),
    ('tag', ['--list', '--no-column', '--sort=-version:refname', '--omit-empty', '--format=%(objectname)']),
    ('tag', ['--list', '--ignore-case', 'V*']),
    ('tag', ['-d', 'missing', 'v1']),

    # git merge
    ('merge', ['-h']),
    ('merge', ['--no-ff', '--no-edit', '-S', 'topic']),
    ('merge', ['--no-ff', '--no-edit', '--gpg-si=TESTKEY', 'topic']),
    ('merge', ['--no-ff', '--no-edit', '-S', '--no-gpg-sign', 'topic']),
    ('merge', ['--no-ff', '--no-edit', '--verify-sig', 'topic']),
    ('merge', ['--no-ff', '--no-edit', '--verify-signatures', '--no-verify-sig', 'topic']),
    ('merge', ['--verify-signatures', 'v1', 'topic']),
    ('merge', ['--verify-signatures', '--', 'HEAD']),
    ('merge', ['--verify-signatures', 'missing']),
    ('merge', ['--verify-signatures', '']),
    ('merge', ['--verify-signatures', '--bad-option']),
    ('merge', ['--verify-signatures', '--abort']),
    ('merge', ['--verify-signatures', '--continue']),

    # git cherry-pick
    ('cherry-pick', ['-h']),
    ('cherry-pick', ['-S', 'topic']),
    ('cherry-pick', ['--gpg-si=TESTKEY', 'topic']),
    ('cherry-pick', ['-S', '--no-gpg-sign', 'topic']),
    ('cherry-pick', ['--no-gpg-si', '--', 'topic']),
    ('cherry-pick', ['-S', '--no-commit', 'topic']),
    ('cherry-pick', ['-S', 'missing']),
    ('cherry-pick', ['-S', '']),
    ('cherry-pick', ['-S', '--bogus']),
    ('cherry-pick', ['-S', '--abort']),

    # git revert
    ('revert', ['-h']),
    ('revert', ['-S', '--no-edit', 'HEAD^']),
    ('revert', ['--gpg-si=TESTKEY', '--no-edit', 'HEAD^']),
    ('revert', ['-S', '--no-gpg-sign', '--no-edit', '--', 'HEAD^']),
    ('revert', ['--no-gpg-si', '--no-edit', 'HEAD^']),
    ('revert', ['-S', '--no-commit', 'HEAD^']),
    ('revert', ['-S', 'missing']),
    ('revert', ['-S', '']),
    ('revert', ['-S', '--bogus']),

    # git rebase
    ('rebase', ['-h']),
    ('rebase', ['-S', '--force-rebase', 'HEAD^']),
    ('rebase', ['--gpg-si=TESTKEY', '--force-rebase', 'HEAD^']),
    ('rebase', ['-S', '--no-gpg-sign', '--force-rebase', 'HEAD^']),
    ('rebase', ['--no-gpg-si', '--force-rebase', '--', 'HEAD^']),
    ('rebase', ['-S', 'missing']),
    ('rebase', ['-S', '']),
    ('rebase', ['-S', '--bogus']),
    ('rebase', ['-S', '--abort']),

    # git am
    ('am', ['-h']),
    ('am', ['-S', '../sign-fixture.mbox']),
    ('am', ['--gpg-si=TESTKEY', '../sign-fixture.mbox']),
    ('am', ['-S', '--no-gpg-sign', '--', '../sign-fixture.mbox']),
    ('am', ['--no-gpg-si', '../sign-fixture.mbox']),
    ('am', ['-S', 'missing']),
    ('am', ['-S', '']),
    ('am', ['-S', '--bogus']),
    ('am', ['-S', '--abort']),
    ('am', ['-S']),

    # git pull
    ('pull', ['-h']),
    ('pull', ['--no-rebase', '--no-ff', '--no-edit', '-S', '../base', 'topic']),
    ('pull', ['--no-rebase', '--no-ff', '--no-edit', '--gpg-si=TESTKEY', '../base', 'topic']),
    ('pull', ['--no-rebase', '--verify-sig', '../base', 'topic']),
    ('pull', ['--no-rebase', '--no-ff', '--no-edit', '-S', '--no-gpg-sign', '../base', 'topic']),
    ('pull', ['--no-rebase', '--no-verify-sig', '--', '../base', 'topic']),
    ('pull', ['--verify-signatures', '../base', 'missing']),
    ('pull', ['--verify-signatures', '']),
    ('pull', ['-S', '--bogus']),

    # git push
    ('push', ['-h']),
    ('push', ['--signed=yes', 'origin', 'master']),
    ('push', ['--signed=no', 'origin', 'master']),
    ('push', ['--signed=always', 'origin', 'master']),
    ('push', ['--signed=', 'origin', 'master']),
    ('push', ['--signed', '--no-signed', 'origin', 'master']),
    ('push', ['--sign=true', 'origin', 'master']),
    ('push', ['--signed', '--', 'origin', 'master']),
    ('push', ['--signed=if-asked', '--dry-run', 'origin', 'master']),
    ('push', ['--signed', 'origin', 'master', 'topic']),
    ('push', ['--signed', 'origin', 'missing']),
    ('push', ['--signed', 'origin', '']),
    ('push', ['--signed', '--bogus']),
    ('push', ['--signed=0', 'origin', 'master']),
    ('push', ['--signed=1', 'origin', 'master']),
    ('push', ['--signed=-1', 'origin', 'master']),
    ('push', ['--signed=on', 'origin', 'master']),
    ('push', ['--signed=off', 'origin', 'master']),
    ('push', ['--signed=TRUE', 'origin', 'master']),
    ('push', ['--signed=NO', 'origin', 'master']),
    ('push', ['--signed=If-Asked', 'origin', 'master']),

    # git log
    ('log', ['-h']),
    ('log', ['--show-signat', '-1', 'HEAD']),
    ('log', ['--show-signature', '--no-show-signat', '-1', 'HEAD']),
    ('log', ['--show-signature', '--format=%G?|%GG|%GS|%GK|%GF|%GP|%GT', 'HEAD', 'topic', '--', 'file', 'café_日本']),
    ('log', ['--show-signature', '--output=../missing-folder/log', '-1']),
    ('log', ['--show-signature', 'missing']),
    ('log', ['--show-signature', '--bogus']),

    # git show
    ('show', ['-h']),
    ('show', ['--show-signat', '-s', 'v1']),
    ('show', ['--show-signature', '--no-show-signat', '-s', 'HEAD']),
    ('show', ['--show-signature', '--format=%G?|%GG|%GS|%GK|%GF|%GP|%GT', '-s', 'HEAD', 'topic']),
    ('show', ['--show-signature', '--output=../missing-folder/show', 'HEAD']),
    ('show', ['--show-signature', '--bogus']),

    # git for-each-ref
    ('for-each-ref', ['-h']),
    ('for-each-ref', ['--format=%(signature:grade) %(signature:trustlevel)', 'refs/heads', 'refs/tags']),
    ('for-each-ref', ['--format=%(signature:bogus)']),
    ('for-each-ref', ['--format=%(signature:grade)', '--', 'refs/heads/master']),
    ('for-each-ref', ['--format=%(signature:grade)', '--bogus']),
]

CASES += [
    ("receive-pack", ["-h"]),
    ("receive-pack", ["--bogus"]),
    ("receive-pack", []),
    ("receive-pack", ["--"]),
    ("receive-pack", ["--advertise-refs"]),
    ("receive-pack", ["--http-backend-info-refs"]),
    ("receive-pack", ["one", "two"]),
]

# These cases feed a message or patch through stdin, which is empty in other cases.
STDIN_CASES = [
    ("commit", ["-S", "--allow-empty", "-F", "-"], b"Commit from stdin\n"),
    ("tag", ["-s", "-F", "-", "stdin-tag", "topic"], b"Tag from stdin\n"),
    ("commit-tree", ["-S", "-F", "-", "$TREE", "-p", "HEAD", "-p", "topic"],
     b"Tree from stdin\n"),
    ("am", ["-S", "-"], "patch"),
    ("am", ["-S", "../sign-fixture.mbox", "../sign-second.mbox"], None),
    ("receive-pack", ["--quiet", "--stateless-rpc", "../receive-fixture.git"], b"0000"),
    ("receive-pack", ["--no-quiet", "--stateless-rpc", "--", "../receive-fixture.git"], b"0000"),
]

# Keep annotation, signing and local-user selection independently configurable.
TAG_CONFIG_CASES = [
    (False, False, ["-u", "TESTKEY", "--no-sign"]),
    (False, False, ["-u", "TESTKEY", "--no-local-user"]),
    (False, False, ["-s", "-u", "TESTKEY", "--no-local-user"]),
    (False, False, ["-u", "", "--no-sign"]),
    (True, False, ["-s", "--no-sign"]),
    (True, False, ["-s", "--no-sig"]),
    (True, False, ["-a", "--no-sign"]),
    (True, False, ["--no-sign"]),
    (True, False, ["-e"]),
    (True, False, ["-e", "--no-edit"]),
    (True, True, ["-s", "--no-annotate", "--no-sign"]),
    (False, True, ["-u", "TESTKEY", "--no-local-user", "--no-sign"]),
]


# Global configuration operands apply in order and can be given without a value.
CONFIG_ARGV_CASES = [
    (["gpg.format=OPENPGP"], "commit-tree", ["-S", "-m", "format", "$TREE"]),
    (["gpg.format"], "commit-tree", ["-S", "-m", "format", "$TREE"]),
    (["gpg.format=invalid", "gpg.format=openpgp"], "verify-commit", ["HEAD"]),
    (["gpg.minTrustLevel"], "verify-commit", ["HEAD"]),
    (["gpg.minTrustLevel=ULTIMATE"], "verify-commit", ["HEAD"]),
    (["gpg.minTrustLevel=invalid", "gpg.minTrustLevel=fully"], "verify-commit", ["HEAD"]),
    (["user.signingKey"], "commit-tree", ["-S", "-m", "key", "$TREE"]),
    (["gpg.program"], "commit-tree", ["-S", "-m", "program", "$TREE"]),
    (["gpg.openpgp.program"], "verify-tag", ["v1"]),
    (["gpg.x509.program"], "verify-tag", ["v1"]),
    (["gpg.ssh.program"], "verify-commit", ["HEAD"]),
    (["gpg.ssh.allowedSignersFile"], "verify-commit", ["HEAD"]),
    (["gpg.ssh.revocationFile"], "verify-commit", ["HEAD"]),
    (["gpg.ssh.defaultKeyCommand"], "verify-commit", ["HEAD"]),
    (["gpg.program=./missing-signer"], "verify-commit", ["HEAD"]),
    (["gpg.program=./missing-signer"], "verify-commit", ["--raw", "HEAD"]),
    (["gpg.program=./missing-signer"], "verify-tag", ["--format=%(tag)", "v1"]),
    (["gpg.program=./missing-signer"], "show", ["--show-signature", "-s", "HEAD"]),
    (["gpg.program=./missing-signer"], "log", ["--format=%G?|%GG", "-1"]),
    (["gpg.program=./missing-signer"], "commit-tree", ["-S", "$TREE"]),
    (["gpg.program=missing-test-signer"], "commit-tree", ["-S", "$TREE"]),
    (["gpg.program=missing-test-signer"], "verify-tag", ["--raw", "v1"]),
    (["gpg.program=non-executable-test-signer"], "commit-tree", ["-S", "$TREE"]),
    (["gpg.program=non-executable-test-signer"], "verify-commit", ["HEAD"]),
    (["gpg.program=test-signer-without-shebang"], "commit-tree", ["-S", "$TREE"]),
    (["gpg.program=test-signer-without-shebang"], "verify-tag", ["--raw", "v1"]),
    (["gpg.program=test-signer-bad-interpreter"], "commit-tree", ["-S", "$TREE"]),
    (["gpg.program=test-signer-bad-interpreter"], "verify-commit", ["HEAD"]),
    (["gpg.format=ssh", "gpg.ssh.program=./missing-signer"], "commit-tree", ["-S", "$TREE"]),
    (["gpg.format=ssh", "user.signingKey=", "gpg.ssh.defaultKeyCommand=./missing-key-command"],
     "commit-tree", ["-S", "$TREE"]),
]


BARE_CASES = [
    ("commit", ["--allow-empty", "-S", "-m", "bare-commit"]),
    ("tag", ["-s", "-m", "bare-tag", "v2"]),
    ("verify-commit", ["HEAD"]),
    ("verify-tag", ["v1"]),
    ("log", ["--show-signature", "-1"]),
    ("show", ["--format=%G?", "--no-patch", "HEAD"]),
    ("for-each-ref", ["--format=%(refname) %(signature:grade)"]),
    ("merge", ["--verify-signatures", "topic"]),
    ("commit-tree", ["-S", "-m", "bare-tree", "$TREE", "-p", "HEAD"]),
    ("push", ["--signed=true", "origin", "master"]),
]

LINKED_CASES = [
    ("commit", ["--allow-empty", "-S", "-m", "linked-commit"]),
    ("verify-commit", ["HEAD"]),
    ("tag", ["-s", "-m", "linked-tag", "v2"]),
    ("verify-tag", ["v1"]),
    ("log", ["--show-signature", "-1"]),
    ("for-each-ref", ["--format=%(refname) %(signature:grade)"]),
    ("commit-tree", ["-S", "-m", "linked-tree", "$TREE", "-p", "HEAD"]),
    ("push", ["--signed=true", "origin", "master"]),
]

SHA256_CASES = [
    ("commit", ["--allow-empty", "-S", "-m", "sha256-commit"]),
    ("commit", ["--allow-empty", "--no-gpg-sign", "-m", "sha256-plain"]),
    ("tag", ["-s", "-m", "sha256-tag", "v2"]),
    ("verify-commit", ["-v", "HEAD"]),
    ("verify-tag", ["--raw", "v1"]),
    ("log", ["--format=%G? %GS %GF", "-1"]),
    ("show", ["--show-signature", "--no-patch", "HEAD"]),
    ("for-each-ref", ["--format=%(signature:grade) %(signature:fingerprint)"]),
    ("merge", ["--verify-signatures", "topic"]),
    ("commit-tree", ["-S", "-m", "sha256-tree", "$TREE", "-p", "HEAD"]),
    ("push", ["--signed=true", "origin", "master"]),
]


def run(args, cwd, env, data=None):
    p = subprocess.run(args, cwd=cwd, env=env, input=data,
                       stdin=subprocess.DEVNULL if data is None else None,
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
                            "MERGE_MSG", "CHERRY_PICK_HEAD", "REBASE_HEAD", "TAG_EDITMSG", "FETCH_HEAD")):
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


def linked_snapshot(repo, env):
    result = {}
    for key, args in (("head", ["rev-parse", "HEAD"]),
                      ("refs", ["for-each-ref", "--format=%(refname) %(objectname)"]),
                      ("index", ["ls-files", "--stage", "-z"]),
                      ("status", ["status", "--porcelain=v1"])):
        result[key] = run(["git", "-C", repo] + args, repo, env)
    for root, dirs, files in os.walk(repo):
        dirs[:] = sorted(d for d in dirs if d != ".git")
        for name in sorted(files):
            if name == ".git":
                continue
            path = os.path.join(root, name)
            with open(path, "rb") as f:
                result[os.path.relpath(path, repo)] = f.read()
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
               GIT_COMMITTER_DATE="@1700000000 +0000", GIT_EDITOR="true",
               SIGN_FAIL="0", VERIFY_FAIL="0")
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
    env["PATH"] = root + os.pathsep + env["PATH"]
    with open(signer, "rb") as stream:
        stream.readline()
        script = stream.read()
    for name, contents, mode in (
            ("non-executable-test-signer", script, 0o644),
            ("test-signer-without-shebang", script, 0o755),
            ("test-signer-bad-interpreter", b"#!/missing-test-interpreter\n", 0o755)):
        path = os.path.join(root, name)
        with open(path, "wb") as stream:
            stream.write(contents)
        os.chmod(path, mode)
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

    def make_patch(revision, path):
        status, data, error = run(git + ["format-patch", "-1", "--stdout", revision], root, env)
        if status:
            raise RuntimeError(error)
        with open(path, "wb") as stream:
            stream.write(data)
        return data

    run(["git", "init", "--bare", "-q", "receive-fixture.git"], root, env)
    patch = make_patch("topic", "sign-fixture.mbox")
    run(git + ["checkout", "-qb", "patch-series", "topic"], root, env)
    with open(os.path.join(base, "second patch"), "wb") as stream:
        stream.write(b"second patch\n")
    run(git + ["add", "second patch"], root, env)
    run(git + ["commit", "-qm", "next patch"], root, env)
    make_patch("patch-series", "sign-second.mbox")
    run(git + ["checkout", "-q", "master"], root, env)
    run(git + ["branch", "-D", "patch-series"], root, env)

    failures = 0
    cases = [(command, args, None, ()) for command, args in CASES]
    cases.extend((command, args, data, ()) for command, args, data in STDIN_CASES)
    cases.extend(("tag", args + ["-m", "tag", "v2"], None,
                  (("tag.forceSignAnnotated", str(force).lower()),
                   ("tag.gpgSign", str(default).lower())))
                 for force, default, args in TAG_CONFIG_CASES)
    cases = [(*case, ()) for case in cases]
    cases.extend((command, args, None, (), overrides) for overrides, command, args in CONFIG_ARGV_CASES)
    for number, (command, template, data, settings, overrides) in enumerate(cases, 1):
        if data == "patch":
            data = patch
        repos = [os.path.join(root, "git-case-%d" % number),
                 os.path.join(root, "ngit-case-%d" % number)]
        for repo in repos:
            shutil.copytree(base, repo, copy_function=shutil.copy2)
            for key, value in settings:
                run(["git", "-C", repo, "config", key, value], root, env)
        tree = (run(["git", "-C", repos[0], "write-tree"], root, env)[1].decode().strip()
                if any("$TREE" in item for item in template) else "")
        args = [item.replace("$TREE", tree) for item in template]
        invocation = [part for override in overrides for part in ("-c", override)] + [command] + args
        remote_refs = []
        if command == "push":
            remote = os.path.join(root, "remote-%d.git" % number)
            for repo in repos:
                run(["git", "-C", repo, "remote", "add", "origin", remote], root, env)
            results = []
            for exe, repo in zip(("git", ngit), repos):
                run(["git", "init", "--bare", "-q", remote], root, env)
                run(["git", "--git-dir", remote, "config", "receive.certNonceSeed", "hand-test-seed"], root, env)
                run(["git", "--git-dir", remote, "config", "gpg.program", signer], root, env)
                results.append(run([exe, "-C", repo, "push"] + args, root, dict(env, NGIT_NO_IMAGE="1")))
                remote_refs.append(run(
                    ["git", "--git-dir", remote, "for-each-ref", "--format=%(refname) %(objectname)"], root, env))
                shutil.rmtree(remote)
            expected, actual = results
        else:
            expected = run(["git", "-C", repos[0]] + invocation, root, env, data)
            actual = run([ngit, "-C", repos[1]] + invocation, root, dict(env, NGIT_NO_IMAGE="1"), data)
        left, right = snapshot(repos[0]), snapshot(repos[1])
        if expected != actual or left != right or (remote_refs and remote_refs[0] != remote_refs[1]):
            failures += 1
            print("case %d %r: git=%r ngit=%r" % (number, invocation, expected, actual))
            if remote_refs and remote_refs[0] != remote_refs[1]:
                print("  receiver refs differ: git=%r ngit=%r" % tuple(remote_refs))
            for path in sorted(set(left) | set(right)):
                if left.get(path) != right.get(path):
                    print("  state differs: %s" % path)
        shutil.rmtree(repos[0])
        shutil.rmtree(repos[1])
    bare_base = os.path.join(root, "bare-base.git")
    run(["git", "clone", "--bare", base, bare_base], root, env)
    bare_differences = 0
    for number, (command, template) in enumerate(BARE_CASES, 1):
        repos = [os.path.join(root, "bare-git-%d.git" % number),
                 os.path.join(root, "bare-ngit-%d.git" % number)]
        for repo in repos:
            shutil.copytree(bare_base, repo, copy_function=shutil.copy2)
            run(["git", "--git-dir", repo, "config", "gpg.program", signer], root, env)
            run(["git", "--git-dir", repo, "config", "user.signingKey", "TESTKEY"], root, env)
        args = [x.replace("$TREE", run(["git", "--git-dir", repos[0], "rev-parse", "HEAD^{tree}"], root, env)[1].decode().strip())
                for x in template]
        remote = os.path.join(root, "bare-remote-%d.git" % number)
        if command == "push":
            run(["git", "init", "--bare", "-q", remote], root, env)
            run(["git", "--git-dir", remote, "config", "receive.certNonceSeed", "hand-test-seed"], root, env)
            run(["git", "--git-dir", remote, "config", "gpg.program", signer], root, env)
            for repo in repos:
                run(["git", "--git-dir", repo, "remote", "add", "origin", remote], root, env)
            expected = run(["git", "-C", repos[0], "push"] + args, root, env)
            run(["git", "--git-dir", remote, "update-ref", "-d", "refs/heads/master"], root, env)
            actual = run([ngit, "-C", repos[1], "push"] + args, root, dict(env, NGIT_NO_IMAGE="1"))
        else:
            expected = run(["git", "-C", repos[0], command] + args, root, env)
            actual = run([ngit, "-C", repos[1], command] + args, root, dict(env, NGIT_NO_IMAGE="1"))
        if expected != actual or snapshot(repos[0]) != snapshot(repos[1]):
            bare_differences += 1
            print("bare case %d %s %r: git=%r ngit=%r" % (number, command, args, expected, actual))
        shutil.rmtree(repos[0])
        shutil.rmtree(repos[1])
    failures += bare_differences
    linked_differences = 0
    for number, (command, template) in enumerate(LINKED_CASES, 1):
        mains = [os.path.join(root, "linked-main-git-%d" % number),
                 os.path.join(root, "linked-main-ngit-%d" % number)]
        worktrees = [os.path.join(root, "linked-git-%d" % number),
                     os.path.join(root, "linked-ngit-%d" % number)]
        for main_repo, linked_repo in zip(mains, worktrees):
            shutil.copytree(base, main_repo, copy_function=shutil.copy2)
            run(["git", "-C", main_repo, "worktree", "add", "-qb", "linked-case", linked_repo], root, env)
        args = [x.replace("$TREE", run(["git", "-C", worktrees[0], "rev-parse", "HEAD^{tree}"], root, env)[1].decode().strip())
                for x in template]
        if command == "push":
            remote = os.path.join(root, "linked-remote.git")
            run(["git", "init", "--bare", "-q", remote], root, env)
            run(["git", "--git-dir", remote, "config", "receive.certNonceSeed", "hand-test-seed"], root, env)
            run(["git", "--git-dir", remote, "config", "gpg.program", signer], root, env)
            for main_repo in mains:
                run(["git", "-C", main_repo, "remote", "add", "origin", remote], root, env)
            expected = run(["git", "-C", worktrees[0], "push"] + args, root, env)
            run(["git", "--git-dir", remote, "update-ref", "-d", "refs/heads/master"], root, env)
            actual = run([ngit, "-C", worktrees[1], "push"] + args, root, dict(env, NGIT_NO_IMAGE="1"))
        else:
            expected = run(["git", "-C", worktrees[0], command] + args, root, env)
            actual = run([ngit, "-C", worktrees[1], command] + args, root, dict(env, NGIT_NO_IMAGE="1"))
        if expected != actual or linked_snapshot(worktrees[0], env) != linked_snapshot(worktrees[1], env):
            linked_differences += 1
            print("linked case %d %s %r: git=%r ngit=%r" % (number, command, args, expected, actual))
        for path in worktrees + mains:
            shutil.rmtree(path)
    failures += linked_differences
    sha_base = os.path.join(root, "sha256-base")
    os.mkdir(sha_base)
    sha_git = ["git", "-C", sha_base]
    run(sha_git + ["init", "-q", "-b", "master", "--object-format=sha256"], root, env)
    for key, value in (("user.name", "Test User"), ("user.email", "test@example.com"),
                       ("user.signingKey", "TESTKEY"), ("gpg.program", signer),
                       ("commit.gpgSign", "false"), ("tag.gpgSign", "false")):
        run(sha_git + ["config", key, value], root, env)
    with open(os.path.join(sha_base, "file"), "w", encoding="utf-8") as f:
        f.write("sha256 fixture\n")
    run(sha_git + ["add", "file"], root, env)
    run(sha_git + ["commit", "-q", "-m", "base"], root, env)
    run(sha_git + ["commit", "--allow-empty", "-qS", "-m", "signed-base"], root, env)
    run(sha_git + ["tag", "-s", "-m", "signed-tag", "v1"], root, env)
    run(sha_git + ["checkout", "-qb", "topic"], root, env)
    run(sha_git + ["commit", "--allow-empty", "-qS", "-m", "topic"], root, env)
    run(sha_git + ["checkout", "-q", "master"], root, env)
    sha_differences = 0
    for number, (command, template) in enumerate(SHA256_CASES, 1):
        repos = [os.path.join(root, "sha256-git-%d" % number),
                 os.path.join(root, "sha256-ngit-%d" % number)]
        for repo in repos:
            shutil.copytree(sha_base, repo, copy_function=shutil.copy2)
        args = [x.replace("$TREE", run(["git", "-C", repos[0], "rev-parse", "HEAD^{tree}"], root, env)[1].decode().strip())
                for x in template]
        if command == "push":
            remote = os.path.join(root, "sha256-remote-%d.git" % number)
            run(["git", "init", "--bare", "-q", "--object-format=sha256", remote], root, env)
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
        if expected != actual or snapshot(repos[0]) != snapshot(repos[1]):
            sha_differences += 1
            print("sha256 case %d %s %r: git=%r ngit=%r" % (number, command, args, expected, actual))
        shutil.rmtree(repos[0])
        shutil.rmtree(repos[1])
    failures += sha_differences
    print("sign-manual-cases: %d main + %d bare + %d linked + %d SHA-256 cases, %d differences" %
          (len(cases), len(BARE_CASES), len(LINKED_CASES), len(SHA256_CASES), failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
