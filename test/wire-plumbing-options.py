#!/usr/bin/env python3
"""Compare manual wire command cases with Git."""
import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys


# Each row is (case name, command arguments[, bytes on stdin]).
# @ is the local repository, % is a file:// URL, and + is the alternate target.
FETCH = [
    ("help", ["-h"]),
    ("missing-remote", []),
    ("missing-directory", ["../missing.git", "HEAD"]),
    ("empty-remote", ["", "HEAD"]),
    ("recognized-remote", ["@", "HEAD"]),
    ("no-refs", ["@"]),
    ("all", ["--all", "@"]),
    ("two-refs", ["@", "refs/heads/main", "refs/heads/topic"]),
    ("duplicate-ref", ["@", "HEAD", "HEAD"]),
    ("missing-ref", ["@", "refs/heads/no-such"]),
    ("existing-and-missing", ["@", "refs/heads/main", "refs/heads/no-such"]),
    ("empty-ref", ["@", ""]),
    ("short-ref", ["@", "main"]),
    ("head-tag", ["@", "HEAD", "refs/tags/v1"]),
    ("deref-tag", ["@", "refs/tags/v1^{}"]),
    ("utf8", ["@", "refs/heads/café"]),
    ("quoted-ref", ["@", '"refs/heads/topic"']),
    ("zero-oid", ["@", "0" * 40]),
    ("mixed-oid", ["@", "0" * 40, "HEAD"]),
    ("stdin-empty", ["--stdin", "@"], b""),
    ("stdin-all", ["--stdin", "--all", "@"], b""),
    ("stdin-one", ["--stdin", "@"], b"refs/heads/main"),
    ("stdin-two", ["--stdin", "@"], b"refs/heads/main\nrefs/heads/topic\n"),
    ("stdin-blank", ["--stdin", "@"], b"\n"),
    ("stdin-crlf", ["--stdin", "@"], b"refs/heads/topic\r\n"),
    ("stdin-utf8", ["--stdin", "@"], "refs/heads/café\n".encode()),
    ("stdin-nul", ["--stdin", "@"], b"HEAD\0ignored\n"),
    ("stdin-plus-argument", ["--stdin", "@", "HEAD"], b"refs/heads/main\n"),
    ("quiet", ["--quiet", "@", "HEAD"]),
    ("quiet-short", ["-q", "@", "HEAD"]),
    ("keep", ["--keep", "--no-progress", "@", "HEAD"]),
    ("keep-short", ["-k", "--no-progress", "@", "HEAD"]),
    ("thin", ["--thin", "@", "HEAD"]),
    ("include-tag", ["--include-tag", "@", "HEAD"]),
    ("upload-pack", ["--upload-pack=git-upload-pack", "@", "HEAD"]),
    ("upload-pack-alternate", ["--upload-pack=git upload-pack", "@", "HEAD"]),
    ("upload-pack-empty", ["--upload-pack=", "@", "HEAD"]),
    ("upload-pack-space", ["--upload-pack", "git-upload-pack", "@", "HEAD"]),
    ("depth", ["--depth=1", "%", "HEAD"]),
    ("depth-two", ["--depth=2", "%", "HEAD"]),
    ("depth-separated", ["--depth", "1", "%", "HEAD"]),
    ("depth-zero", ["--depth=0", "%", "HEAD"]),
    ("depth-suffix", ["--depth=1a", "%", "HEAD"]),
    ("no-progress", ["--no-progress", "@", "HEAD"]),
    ("diagnostic-local", ["--diag-url", "@"]),
    ("diagnostic-file", ["--diag-url", "%"]),
    ("diagnostic-ssh", ["--diag-url", "ssh://user@[::1]:22/path"]),
    ("diagnostic-classic", ["--diag-url", "user@host:/path"]),
    ("diagnostic-empty", ["--diag-url", ""]),
    ("verbose", ["-v", "@", "HEAD", "refs/heads/main"]),
    ("verbose-long", ["--verbose", "@", "HEAD"]),
    ("unknown-short", ["-Z", "@"]),
    ("unknown-long", ["--unknown", "@"]),
    ("short-cluster", ["-qk", "@", "HEAD"]),
    ("prefix", ["--qui", "@", "HEAD"]),
    ("prefix-depth", ["--dep=1", "@", "HEAD"]),
    ("end-options", ["--", "@", "HEAD"]),
    ("trailing-options", ["@", "--all"]),
    ("keep-check-connected", ["--keep", "--check-self-contained-and-connected", "--no-progress", "@", "HEAD"]),
    ("no-filter", ["--filter=blob:none", "--no-filter", "@", "HEAD"]),
    ("shallow-since", ["--shallow-since=2000-01-01", "%", "HEAD"]),
    ("shallow-exclude", ["--shallow-exclude=topic", "%", "HEAD"]),
    ("update-shallow", ["--update-shallow", "@", "HEAD"]),
    ("rpc-empty", ["--stateless-rpc", "@"], b""),
    ("rpc-malformed", ["--stateless-rpc", "@"], b"oops"),
]

SEND = [
    ("help", ["-h"]),
    ("missing-remote", []),
    ("missing-directory", ["../missing.git", "HEAD"]),
    ("empty-remote", ["", "HEAD"]),
    ("matching-default", ["@"]),
    ("all", ["--all", "@"]),
    ("mirror", ["--mirror", "@"]),
    ("all-and-mirror", ["--all", "--mirror", "@"]),
    ("all-and-argument", ["--all", "@", "HEAD"]),
    ("mirror-and-argument", ["--mirror", "@", "HEAD"]),
    ("force", ["--force", "@", "HEAD:main"]),
    ("force-short", ["-f", "@", "HEAD:main"]),
    ("negated-force", ["--force", "--no-force", "@", "HEAD:main"]),
    ("dry-run", ["--dry-run", "@", "HEAD:refs/heads/new"]),
    ("dry-short", ["-n", "@", "HEAD:refs/heads/new"]),
    ("last-dry-run", ["--dry-run", "--no-dry-run", "@", "HEAD:refs/heads/new"]),
    ("tag", ["@", "refs/tags/v1"]),
    ("refspec", ["@", "HEAD:refs/heads/new"]),
    ("two-refspecs", ["@", "HEAD:refs/heads/new", "refs/heads/topic:refs/heads/other"]),
    ("matching-refspec", ["@", ":"]),
    ("deletion", ["@", ":refs/heads/topic"]),
    ("missing-source", ["@", "missing:refs/heads/topic"]),
    ("invalid-destination", ["@", "HEAD:refs/heads/bad..name"]),
    ("unqualified-destination", ["@", "HEAD:other"]),
    ("multiple-colons", ["@", "HEAD:bad:also-bad"]),
    ("empty-refspec", ["@", ""]),
    ("utf8-refspec", ["@", "refs/heads/café:refs/heads/café"]),
    ("receive-pack", ["--receive-pack=git-receive-pack", "@", "HEAD:main"]),
    ("receive-pack-separated", ["--receive-pack", "git-receive-pack", "@", "HEAD:main"]),
    ("receive-pack-exec", ["--exec=git receive-pack", "@", "HEAD:main"]),
    ("receive-pack-empty", ["--receive-pack=", "@", "HEAD:main"]),
    ("remote", ["--remote=origin", "@", "HEAD:main"]),
    ("remote-separated", ["--remote", "origin", "@", "HEAD:main"]),
    ("remote-mismatch", ["--remote=origin", "+", "HEAD:main"]),
    ("remote-unknown", ["--remote=unknown", "@", "HEAD:main"]),
    ("verbose", ["--verbose", "@", "HEAD:main"]),
    ("verbose-short", ["-v", "@", "HEAD:main"]),
    ("quiet", ["--quiet", "@", "HEAD:main"]),
    ("quiet-short", ["-q", "@", "HEAD:main"]),
    ("thin", ["--thin", "@", "HEAD:main"]),
    ("no-thin", ["--no-thin", "@", "HEAD:main"]),
    ("progress", ["--progress", "@", "HEAD:main"]),
    ("no-progress", ["--no-progress", "@", "HEAD:main"]),
    ("atomic", ["--atomic", "@", "HEAD:main", ":refs/heads/topic"]),
    ("no-atomic", ["--no-atomic", "@", "HEAD:main"]),
    ("option", ["--push-option=one", "@", "HEAD:main"]),
    ("two-options", ["--push-option", "one", "--push-option=two", "@", "HEAD:main"]),
    ("empty-option", ["--push-option=", "@", "HEAD:main"]),
    ("signed", ["--signed", "@", "HEAD:main"]),
    ("signed-if-asked", ["--signed=if-asked", "@", "HEAD:main"]),
    ("signed-false", ["--signed=false", "@", "HEAD:main"]),
    ("no-signed", ["--no-signed", "@", "HEAD:main"]),
    ("signed-invalid", ["--signed=maybe", "@", "HEAD:main"]),
    ("stdin-none", ["--stdin", "@"], b""),
    ("stdin-refs", ["--stdin", "@"], b"HEAD:main\nrefs/heads/topic:refs/heads/other\n"),
    ("stdin-crlf", ["--stdin", "@"], b"HEAD:main\r\n"),
    ("stdin-nul", ["--stdin", "@"], b"HEAD:main\0ignored\n"),
    ("helper-status", ["--helper-status", "@", "HEAD:main"]),
    ("rpc-empty", ["--stateless-rpc", "@", "HEAD:main"], b""),
    ("rpc-malformed", ["--stateless-rpc", "@", "HEAD:main"], b"oops"),
    ("lease-implicit", ["--force-with-lease", "@", "HEAD:main"]),
    ("lease-ref", ["--force-with-lease=refs/heads/main", "@", "HEAD:main"]),
    ("lease-new", ["--force-with-lease=refs/heads/new:", "@", "HEAD:refs/heads/new"]),
    ("lease-invalid-oid", ["--force-with-lease=refs/heads/main:garbage", "@", "HEAD:main"]),
    ("force-if-includes", ["--force-if-includes", "@", "HEAD:main"]),
    ("unknown", ["--unknown", "@"]),
    ("unknown-short", ["-Z", "@"]),
    ("ambiguous-prefix", ["--for", "@"]),
    ("unambiguous-prefix", ["--mir", "@"]),
    ("end-options", ["--", "@", "HEAD:main"]),
    ("option-after-remote", ["@", "--dry-run", "HEAD:main"]),
]


# These rows use the same fixture and compare only paths changed by the command.
def options_for(options, operands):
    return [(name, [*flags, *operands]) for name, flags in options]


LS_REMOTE = options_for([
    ("heads", ["--heads"]), ("branches", ["--branches"]), ("heads-short", ["-h"]),
    ("tags", ["--tags"]), ("tags-short", ["-t"]), ("heads-tags", ["--heads", "--tags"]),
    ("ref-only", ["--refs"]), ("tags-ref-only", ["--tags", "--refs"]),
    ("symref", ["--symref"]), ("symref-refs", ["--symref", "--refs"]),
    ("quiet", ["-q"]), ("quiet-long", ["--quiet"]), ("exit-code", ["--exit-code"]),
    ("get-url", ["--get-url"]), ("upload-pack", ["--upload-pack=git-upload-pack"]),
    ("upload-pack-spaced", ["--upload-pack", "git-upload-pack"]),
    ("alternate-service", ["--upload-pack=git upload-pack"]),
    ("empty-service", ["--upload-pack="]), ("sort-name", ["--sort=refname"]),
    ("sort-name-descending", ["--sort=-refname"]), ("sort-version", ["--sort=v:refname"]),
    ("sort-version-long", ["--sort=version:refname"]),
    ("sort-separated", ["--sort", "refname"]), ("sort-invalid", ["--sort=wrong"]),
    ("sort-object", ["--sort=committerdate"]), ("sort-size", ["--sort=objectsize"]),
    ("server-option", ["--server-option=wire"]), ("server-option-short", ["-o", "wire"]),
    ("server-option-twice", ["-o", "wire", "--server-option=test"]),
    ("head-prefix", ["--hea"]), ("branch-prefix", ["--bran"]),
    ("ambiguous-prefix", ["--s"]), ("unknown", ["--unspecified"]),
    ("unknown-short", ["-K"]), ("cluster", ["-qth"]), ("end-options", ["--"]),
], ["@"]) + [
    ("help", ["-h"]), ("default-remote", []), ("configured-remote", ["origin"]),
    ("empty-remote", [""]), ("missing-remote", ["../missing"]),
    ("empty-pattern", ["@", ""]), ("head-pattern", ["@", "HEAD"]),
    ("branch-pattern", ["@", "main"]), ("glob-pattern", ["@", "refs/heads/*"]),
    ("tag-pattern", ["@", "v1"]), ("tag-glob", ["@", "v1*"]),
    ("peeled-pattern", ["@", "v1^{}"]), ("peeled-descending", ["--sort=-refname", "@", "v1*"]),
    ("peeled-with-refs", ["--refs", "@", "v1^{}"]), ("no-match", ["@", "absent"]),
    ("no-match-exit", ["--exit-code", "@", "absent"]),
    ("multi-pattern", ["@", "main", "topic"]), ("multi-match", ["@", "main", "refs/heads/main"]),
    ("utf8-pattern", ["@", "café"]), ("quoted-pattern", ["@", '"café"']),
    ("pattern-dash", ["--", "@", "-name"]), ("not-a-negation", ["@", "^main"]),
    ("file-url", ["%"]), ("get-default-url", ["--get-url"]),
]

FETCH_PORCELAIN = options_for([
    ("plain", []), ("append", ["--append"]), ("atomic", ["--atomic"]),
    ("force", ["-f"]), ("keep", ["-k"]), ("quiet", ["-q"]), ("verbose", ["-v"]),
    ("dry-run", ["--dry-run"]), ("porcelain", ["--porcelain"]), ("prune", ["--prune"]),
    ("prune-tags", ["--prune-tags"]), ("no-prune", ["--no-prune"]),
    ("tags", ["--tags"]), ("no-tags", ["--no-tags"]),
    ("depth-one", ["--depth=1"]), ("depth-two", ["--depth", "2"]),
    ("depth-zero", ["--depth=0"]), ("deepen", ["--deepen=1"]),
    ("since", ["--shallow-since=2000-01-01"]), ("exclude", ["--shallow-exclude=topic"]),
    ("unshallow", ["--unshallow"]), ("update-shallow", ["--update-shallow"]),
    ("no-update-shallow", ["--no-update-shallow"]), ("prefetch", ["--prefetch"]),
    ("set-upstream", ["--set-upstream"]), ("no-write-head", ["--no-write-fetch-head"]),
    ("no-forced-updates", ["--no-show-forced-updates"]),
    ("forced-updates", ["--show-forced-updates"]),
    ("negotiate", ["--negotiate-only"]), ("negotiate-head", ["--negotiate-only", "--negotiation-tip=HEAD"]),
    ("negotiate-missing", ["--negotiation-tip=missing"]), ("refetch", ["--refetch"]),
    ("server-option", ["-o", "wire"]), ("server-option-long", ["--server-option=wire"]),
    ("recursive", ["--recurse-submodules=yes"]), ("on-demand", ["--recurse-submodules=on-demand"]),
    ("no-recurse", ["--no-recurse-submodules"]), ("no-auto-gc", ["--no-auto-gc"]),
    ("no-commit-graph", ["--no-write-commit-graph"]), ("filter", ["--filter=blob:none"]),
    ("no-filter", ["--filter=blob:none", "--no-filter"]), ("progress", ["--progress"]),
    ("no-progress", ["--no-progress"]), ("shallow-invalid", ["--shallow-since=invalid"]),
    ("jobs", ["--jobs=2"]), ("jobs-default", ["-j0"]),
    ("upload-pack", ["--upload-pack=git-upload-pack"]),
    ("refmap-empty", ["--refmap="]), ("unknown", ["--unexpected"]),
    ("short-prefix", ["--atom"]), ("ambiguous-prefix", ["--pr"]),
], ["origin", "main"]) + [
    ("help", ["-h"]), ("without-remote", []), ("missing-ref", ["origin", "absent"]),
    ("empty-ref", ["origin", ""]), ("two-refs", ["origin", "main", "topic"]),
    ("mirror-refs", ["origin", "+refs/heads/*:refs/heads/*"]),
    ("utf8-ref", ["origin", "refs/heads/café"]),
    ("stdin-two", ["--stdin", "origin"], b"main\ntopic\n"),
    ("stdin-blank", ["--stdin", "origin"], b"\n\n"),
    ("stdin-empty", ["--stdin", "origin"], b""),
    ("stdin-invalid", ["--stdin", "origin"], b"HEAD\r\n"),
    ("stdin-and-argument", ["--stdin", "origin", "main"], b"topic\n"),
    ("all", ["--all"]), ("multiple", ["--multiple", "--jobs=2", "origin", "second"]),
    ("group", ["team"]), ("group-quiet", ["-q", "team"]),
    ("end-options", ["--", "origin", "main"]), ("missing-repository", ["../missing"]),
]

PUSH_PORCELAIN = options_for([
    ("update", []), ("dry-run", ["--dry-run"]), ("porcelain", ["--porcelain"]),
    ("quiet", ["--quiet"]), ("verbose", ["-v"]), ("force", ["--force"]),
    ("atomic", ["--atomic"]), ("no-atomic", ["--no-atomic"]),
    ("force-if-includes", ["--force-if-includes"]), ("no-force-if-includes", ["--no-force-if-includes"]),
    ("lease-all", ["--force-with-lease"]), ("lease-ref", ["--force-with-lease=refs/heads/main"]),
    ("lease-expect", ["--force-with-lease=refs/heads/main:HEAD^"]),
    ("lease-missing", ["--force-with-lease=refs/heads/main:"]),
    ("lease-invalid", ["--force-with-lease=refs/heads/main=bad"]),
    ("no-lease", ["--force-with-lease", "--no-force-with-lease"]),
    ("follow-tags", ["--follow-tags"]), ("no-follow-tags", ["--no-follow-tags"]),
    ("set-upstream", ["--set-upstream"]), ("no-verify", ["--no-verify"]),
    ("thin", ["--thin"]), ("no-thin", ["--no-thin"]),
    ("progress", ["--progress"]), ("no-progress", ["--no-progress"]),
    ("push-option", ["--push-option=wire"]), ("push-options", ["-o", "wire", "-o", "two"]),
    ("empty-option", ["-o", ""]), ("recurse-check", ["--recurse-submodules=check"]),
    ("recurse-on-demand", ["--recurse-submodules=on-demand"]),
    ("recurse-only", ["--recurse-submodules=only"]), ("recurse-no", ["--recurse-submodules=no"]),
    ("recurse-invalid", ["--recurse-submodules=bad"]),
    ("signed", ["--signed"]), ("signed-conditional", ["--signed=if-asked"]),
    ("signed-off", ["--no-signed"]), ("receive-pack", ["--receive-pack=git-receive-pack"]),
    ("alternate-service", ["--exec=git receive-pack"]), ("force-prefix", ["--forc"]),
    ("ambiguous-prefix", ["--re"]), ("unknown", ["--unexpected"]), ("ipv4", ["-4"]),
], ["origin", "HEAD:refs/heads/main"]) + [
    ("help", ["-h"]), ("default", []), ("empty-url", [""]), ("missing-url", ["../missing"]),
    ("all", ["--all", "@"]), ("branches", ["--branches", "@"]),
    ("mirror", ["--mirror", "@"]), ("all-and-mirror", ["--all", "--mirror", "@"]),
    ("prune", ["--prune", "@", "refs/heads/*:refs/heads/*"]),
    ("tags", ["--tags", "@"]), ("matching", ["@", ":"]),
    ("delete", ["--delete", "@", "topic"]), ("delete-refspec", ["@", ":refs/heads/topic"]),
    ("new-target", ["@", "HEAD:refs/heads/new"]), ("short-target", ["@", "HEAD:new"]),
    ("two-refs", ["@", "HEAD:refs/heads/main", "topic:refs/heads/second"]),
    ("wildcard", ["@", "refs/heads/*:refs/heads/wire/*"]),
    ("negative", ["@", "^topic"]),
    ("quoted-source", ["@", '"refs/heads/café"']),
    ("utf8-source", ["@", "refs/heads/café"]),
    ("missing-source", ["@", "absent"]), ("invalid-source", ["@", "HEAD::bad"]),
    ("end-options", ["--", "@", "HEAD:main"]),
]

CLONE = options_for([
    ("plain", []), ("bare", ["--bare"]), ("mirror", ["--mirror"]),
    ("no-checkout", ["--no-checkout"]), ("quiet", ["-q"]), ("verbose", ["-v"]),
    ("progress", ["--progress"]), ("no-progress", ["--no-progress"]),
    ("origin-name", ["--origin=wire"]), ("origin-short", ["-o", "wire"]),
    ("branch-main", ["--branch=main"]), ("branch-topic", ["-b", "topic"]),
    ("branch-tag", ["--branch=v1"]), ("branch-utf8", ["--branch=café"]),
    ("branch-missing", ["--branch=absent"]), ("single-branch", ["--single-branch"]),
    ("all-branches", ["--no-single-branch"]), ("depth-one", ["--depth=1"]),
    ("depth-two", ["--depth", "2"]), ("depth-zero", ["--depth=0"]),
    ("depth-not-single", ["--depth=1", "--no-single-branch"]),
    ("since", ["--shallow-since=2000-01-01"]), ("exclude", ["--shallow-exclude=topic"]),
    ("reject-shallow", ["--reject-shallow"]), ("accept-shallow", ["--no-reject-shallow"]),
    ("tags", ["--tags"]), ("no-tags", ["--no-tags"]), ("config", ["-c", "core.abbrev=10"]),
    ("config-long", ["--config=core.abbrev=11"]),
    ("config-twice", ["-c", "core.abbrev=10", "-c", "core.abbrev=11"]),
    ("server-option", ["--server-option=wire"]), ("upload-pack", ["--upload-pack=git-upload-pack"]),
    ("alternate-service", ["--upload-pack=git upload-pack"]), ("template", ["--template="]),
    ("separate-git-dir", ["--separate-git-dir=store"]),
    ("share", ["--shared"]), ("reference", ["--reference=upstream.git"]),
    ("reference-if-able", ["--reference-if-able=not-there"]),
    ("reference-missing", ["--reference=not-there"]),
    ("dissociate", ["--reference=upstream.git", "--dissociate"]),
    ("recurse", ["--recurse-submodules"]), ("shallow-submodules", ["--shallow-submodules"]),
    ("remote-submodules", ["--remote-submodules"]), ("jobs", ["--jobs=2"]),
    ("filter", ["--filter=blob:none"]), ("also-filter", ["--filter=blob:none", "--recurse-submodules",
                                                        "--also-filter-submodules"]),
    ("filter-submodules-alone", ["--also-filter-submodules"]),
    ("bundle-uri", ["--bundle-uri=bootstrap.bundle"]), ("bundle-uri-missing", ["--bundle-uri=missing"]),
    ("bundle-uri-with-depth", ["--bundle-uri=bootstrap.bundle", "--depth=1"]),
    ("sparse", ["--sparse"]), ("prefix", ["--sing"]), ("ambiguous-prefix", ["--no-"]),
    ("unknown", ["--unexpected"]), ("unknown-short", ["-P"]),
], ["%", "checkout"]) + [
    ("help", ["-h"]), ("missing-source", []), ("empty-source", ["", "checkout"]),
    ("absent-source", ["absent", "checkout"]), ("source-only", ["@"]),
    ("local", ["--local", "@", "checkout"]), ("no-local", ["--no-local", "@", "checkout"]),
    ("no-hardlinks", ["--no-hardlinks", "@", "checkout"]),
    ("nested-destination", ["@", "missing-parent/checkout"]),
    ("empty-destination", ["@", ""]), ("existing-worktree", ["@", "work"]),
    ("trailing-argument", ["@", "checkout", "extra"]),
    ("marker", ["--", "@", "checkout"]), ("utf8-destination", ["@", "café"]),
]

def packet_request(command, *args):
    def packet(line):
        line = line.encode() + b"\n"
        return f"{len(line) + 4:04x}".encode() + line
    return packet("command=" + command) + b"0001" + b"".join(map(packet, args)) + b"0000"


UPLOAD_REF_REQUEST = packet_request("ls-refs", "symrefs", "peel", "unborn")
UPLOAD = [
    (label + suffix, [*options, path], data)
    for label, options, data in [
        ("stateful", [], UPLOAD_REF_REQUEST),
        ("stateless", ["--stateless-rpc"], UPLOAD_REF_REQUEST),
        ("stateless-prefix", ["--stateless"], UPLOAD_REF_REQUEST),
        ("no-stateless", ["--stateless-rpc", "--no-stateless-rpc"], UPLOAD_REF_REQUEST),
        ("strict", ["--strict"], UPLOAD_REF_REQUEST),
        ("strict-prefix", ["--str"], UPLOAD_REF_REQUEST),
        ("no-strict", ["--strict", "--no-strict"], UPLOAD_REF_REQUEST),
        ("advertise", ["--advertise-refs"], b""),
        ("advertise-prefix", ["--adv"], b""),
        ("advertise-stateless", ["--stateless-rpc", "--advertise-refs"], b""),
        ("no-advertise", ["--advertise-refs", "--no-advertise-refs"], UPLOAD_REF_REQUEST),
        ("timeout", ["--timeout=2"], UPLOAD_REF_REQUEST),
        ("timeout-separate", ["--timeout", "2"], UPLOAD_REF_REQUEST),
        ("timeout-prefix", ["--ti=2"], UPLOAD_REF_REQUEST),
        ("timeout-zero", ["--timeout=0"], UPLOAD_REF_REQUEST),
        ("timeout-off", ["--timeout=1", "--no-timeout"], UPLOAD_REF_REQUEST),
    ]
    for suffix, path in (("-bare", "@"), ("-worktree", "."), ("-missing", "../missing"))
] + [
    ("help", ["-h"]),
    ("help-after-path", ["@", "-h"]),
    ("missing-path", []),
    ("empty-path", [""]),
    ("extra-path", ["@", "second"]),
    ("end-options", ["--", "@"], UPLOAD_REF_REQUEST),
    ("marker-argument", ["--", "-h"]),
    ("unknown", ["--unsupported", "@"]),
    ("unknown-short", ["-Z", "@"]),
    ("ambiguous", ["--s", "@"]),
    ("timeout-missing", ["--timeout"]),
    ("timeout-malformed", ["--timeout=no", "@"]),
    ("strict-with-value", ["--strict=yes", "@"]),
    ("advertise-with-value", ["--advertise-refs=yes", "@"]),
    ("stateless-with-value", ["--stateless-rpc=yes", "@"]),
    ("stateful-no-input", ["@"]),
    ("stateless-no-input", ["--stateless-rpc", "@"]),
    ("stateless-two-requests", ["--stateless-rpc", "@"], UPLOAD_REF_REQUEST * 2),
    ("stateful-two-requests", ["@"], UPLOAD_REF_REQUEST * 2),
    ("refs-subset", ["--stateless-rpc", "@"],
     packet_request("ls-refs", "ref-prefix refs/heads/café", "ref-prefix refs/tags/")),
    ("refs-empty-subset", ["--stateless-rpc", "@"],
     packet_request("ls-refs", "ref-prefix refs/heads/missing")),
    ("object-info-empty", ["--stateless-rpc", "@"], packet_request("object-info", "size")),
    ("bundle-uri-empty", ["--stateless-rpc", "@"], packet_request("bundle-uri")),
    ("malformed-length", ["--stateless-rpc", "@"], b"xxxx"),
    ("oversized-packet", ["--stateless-rpc", "@"], b"ffff"),
    ("truncated-packet", ["--stateless-rpc", "@"], b"0010bad"),
]


def archive_request(arguments):
    records = [("argument " + arg + "\n").encode() for arg in arguments]
    return b"".join(f"{len(record) + 4:04x}".encode() + record for record in records) + b"0000"


UPLOAD_ARCHIVE = [
    (label, ["@"], archive_request(args))
    for label, args in [
        ("head", ["HEAD"]), ("branch", ["main"]), ("full-ref", ["refs/heads/main"]),
        ("tag", ["v1"]), ("utf8-branch", ["café"]), ("missing-ref", ["missing"]),
        ("empty-ref", [""]), ("unreachable-expression", ["HEAD^"]),
        ("directory-treeish", ["HEAD:dir"]), ("empty-treeish-path", ["HEAD:"]),
        ("single-file", ["HEAD", "first"]), ("two-files", ["HEAD", "first", "dir/second"]),
        ("directory", ["HEAD", "dir"]), ("missing-file", ["HEAD", "missing"]),
        ("listed-file", ["HEAD", "--", "first"]), ("absolute-file", ["HEAD", "/first"]),
        ("glob", ["HEAD", "dir/*"]), ("repeated-path", ["HEAD", "first", "first"]),
        ("format-tar", ["--format=tar", "HEAD"]), ("format-separate", ["--format", "tar", "HEAD"]),
        ("format-zip", ["--format=zip", "HEAD"]), ("format-tgz", ["--format=tgz", "HEAD"]),
        ("format-unknown", ["--format=unknown", "HEAD"]), ("format-empty", ["--format=", "HEAD"]),
        ("format-cleared", ["--format=zip", "--no-format", "HEAD"]),
        ("prefix", ["--prefix=top/", "HEAD"]), ("prefix-separate", ["--prefix", "top/", "HEAD"]),
        ("prefix-utf8", ["--prefix=café/", "HEAD"]), ("prefix-empty", ["--prefix=", "HEAD"]),
        ("prefix-cleared", ["--prefix=top/", "--no-prefix", "HEAD"]),
        ("compression-fast", ["--format=tgz", "-1", "HEAD"]),
        ("compression-best", ["--format=tgz", "-9", "HEAD"]),
        ("compression-invalid", ["--format=zip", "-10", "HEAD"]),
        ("compression-tar", ["--format=tar", "-1", "HEAD"]),
        ("mtime", ["--mtime=2000-01-01T00:00:00+00:00", "HEAD"]),
        ("mtime-invalid", ["--mtime=not-a-date", "HEAD"]),
        ("worktree-attributes", ["--worktree-attributes", "HEAD"]),
        ("no-worktree-attributes", ["--no-worktree-attributes", "HEAD"]),
        ("verbose", ["--verbose", "HEAD"]), ("quiet-verbose", ["-v", "--no-verbose", "HEAD"]),
        ("list", ["--list"]), ("short-list", ["-l"]), ("no-list", ["--no-list", "HEAD"]),
        ("virtual-file-rejected", ["--add-virtual-file=extra:content", "HEAD"]),
        ("virtual-file-cleared", ["--add-virtual-file=extra:content", "--no-add-virtual-file", "HEAD"]),
        ("output", ["--output=archive.tar", "HEAD"]),
        ("output-folder-missing", ["-o", "absent/archive.tar", "HEAD"]),
        ("no-output", ["--output=archive.tar", "--no-output", "HEAD"]),
        ("remote-unexpected", ["--remote=missing", "HEAD"]),
        ("exec-unexpected", ["--exec=unused", "HEAD"]),
        ("end-options", ["--", "HEAD", "first"]), ("just-marker", ["--"]),
        ("help", ["-h"]), ("unknown-long", ["--unsupported", "HEAD"]),
        ("unknown-short", ["-Z", "HEAD"]), ("format-prefix", ["--for=tar", "HEAD"]),
        ("prefix-prefix", ["--pre=top/", "HEAD"]), ("ambiguous-prefix", ["--a", "HEAD"]),
        ("missing-option-value", ["--format"]), ("no-arguments", []),
    ]
] + [
    ("command-help", ["-h"]), ("command-missing-repository", []),
    ("command-extra-argument", ["@", "extra"]), ("command-unknown-option", ["--unknown"]),
    ("command-marker", ["--", "@"]), ("command-missing-path", ["missing"]),
    ("command-empty-path", [""], archive_request(["HEAD"])),
    ("command-empty-input", ["@"]), ("malformed-length", ["@"], b"xxxx"),
    ("oversized-packet", ["@"], b"ffff"), ("truncated-packet", ["@"], b"0010bad"),
]


HELPER_ARGUMENTS = [
    ("help", ["-h"]), ("long-help", ["--help"]), ("missing", []),
    ("one", ["origin"]), ("empty-remote", [""]), ("marker", ["--"]),
    ("marker-url", ["--", "bad"]), ("unknown-option", ["--unknown"]),
    ("option-prefix", ["--he"]), ("extra", ["origin", "bad", "extra"]),
    ("four-args", ["--", "origin", "bad", "extra"]),
]
HELPER_REQUESTS = [
    ("control-eof", b""), ("control-blank", b"\n"),
    ("capabilities", b"capabilities\n"), ("capabilities-eof", b"capabilities"),
    ("capabilities-repeated", b"capabilities\ncapabilities\n"),
    ("capabilities-crlf", b"capabilities\r\n"),
    ("capabilities-space", b"capabilities \n"),
    ("capabilities-tab", b"capabilities\t\n"),
    ("capabilities-nul", b"capabilities\0suffix\n"),
    ("capabilities-extra", b"capabilities option\n"),
    ("list", b"list\n"), ("list-for-push", b"list for-push\n"),
    ("option", b"option verbosity 1\n"),
    ("fetch-command", b"fetch deadbeef refs/heads/main\n"),
    ("push-command", b"push refs/heads/main:refs/heads/topic\n"),
    ("connect-missing", b"connect\n"), ("unknown-command", b"unknown\n"),
    ("capabilities-then-blank", b"capabilities\n\n"),
]
HELPER_CONNECT = b"capabilities\nconnect git-upload-pack\n"
REMOTE_FD = (
    [(name, args, b"") for name, args in HELPER_ARGUMENTS]
    + [(name, ["origin", "0,1"], request) for name, request in HELPER_REQUESTS]
    + [(name, ["origin", url], b"capabilities\n") for name, url in [
        ("empty-url", ""), ("one-descriptor", "0"), ("two-descriptors", "0,1"),
        ("zero-padded", "000,001"), ("slash", "0/"), ("path", "0/dir/sub"),
        ("quoted-path", '0/"a b"'), ("unicode-path", "0,1/café"),
        ("newline-path", "0,1/first\nsecond"), ("empty-input-fd", ",1"),
        ("empty-output-fd", "0,"), ("extra-descriptor", "0,1,2"),
        ("extra-comma", "0,1,"), ("negative-descriptor", "-1"),
        ("plus-descriptor", "+0,+1"), ("minus-zero", "-0"),
        ("leading-space", " 0,1"), ("internal-space", "0, 1"),
        ("leading-tab", "\t0,1"), ("trailing-space", "0 "),
        ("embedded-space", "0 ,1"), ("hexadecimal", "0x1"),
        ("wrap-input", "4294967296"), ("wrap-output", "0,4294967297"),
        ("large-descriptor", "2147483648"), ("long-overflow", "9223372036854775808"),
        ("negative-overflow", "-9223372036854775809"), ("nondigit", "f"),
        ("dot-in-number", "1.0"), ("prefix-fd", "fd::0"),
        ("bare-path", "/path"), ("remote-empty", "0,1/"),
    ]]
    + [("empty-remote-name", ["", "0,1"], b"capabilities\n"),
       ("connect-closed-input", ["origin", "-1,1"], HELPER_CONNECT),
       ("connect-two-closed", ["origin", "97,98"], HELPER_CONNECT),
       ("connect-to-self", ["origin", "0,1"], HELPER_CONNECT),
       ("connect-path", ["origin", "0,1/dir"], HELPER_CONNECT)]
)
REMOTE_EXT = (
    [(name, args, b"") for name, args in HELPER_ARGUMENTS]
    + [(name, ["origin", "/bin/true"], request) for name, request in HELPER_REQUESTS]
    + [(name, ["origin", url], HELPER_CONNECT) for name, url in [
        ("empty-url", ""), ("missing-program", "missing-ngit-wire-helper"),
        ("missing-program-path", "./missing/ngit-wire-helper"),
        ("true", "/bin/true"), ("false", "/bin/false"),
        ("arguments", "/bin/echo first second third"),
        ("internal-space", "/bin/echo a  b"), ("trailing-space", "/bin/echo a "),
        ("leading-space", " /bin/echo a"), ("literal-tab", "/bin/echo a\tb"),
        ("literal-space", "/bin/echo a% b"), ("literal-percent", "/bin/echo a%%b"),
        ("literal-quotes", '/bin/echo "a b"'), ("literal-backslash", r"/bin/echo a\ b"),
        ("literal-semicolon", "/bin/echo a;b"), ("unicode", "/bin/echo café"),
        ("service-short", "/bin/echo %s"), ("service-long", "/bin/echo %S"),
        ("service-mixed", "/bin/echo prefix-%s-%S"),
        ("literal-service", "/bin/echo %%S"), ("unsupported", "/bin/echo %Q"),
        ("incomplete", "/bin/echo %"), ("no-host", "/bin/cat %Grepo"),
        ("daemon-host", "/bin/cat %Grepo %Vlocalhost"),
        ("empty-repository", "/bin/cat %G"), ("empty-host", "/bin/cat %Grepo %V"),
        ("host-without-repository", "/bin/cat %Vlocalhost"),
        ("embedded-repository", "/bin/cat prefix%Grepo"),
        ("embedded-host", "/bin/cat prefix%Vlocalhost"),
        ("multiple-repositories", "/bin/cat %Gfirst %Gsecond"),
        ("multiple-hosts", "/bin/cat %Grepo %Vfirst %Vsecond"),
        ("repository-space", "/bin/cat %Grepo% path"),
        ("repository-unicode", "/bin/cat %Gcafé"),
    ]]
    + [("empty-remote-name", ["", "/bin/echo %S"], HELPER_CONNECT),
       ("receive-pack", ["origin", "/bin/echo %s %S"], b"connect git-receive-pack\n"),
       ("upload-archive", ["origin", "/bin/echo %s %S"], b"connect git-upload-archive\n"),
       ("arbitrary-service", ["origin", "/bin/echo %s %S"], b"connect special-service\n")]
)


def run(args, cwd, env, data=None):
    result = subprocess.run(args, cwd=cwd, env=env, input=data, capture_output=True, timeout=20)
    return result.returncode, result.stdout, result.stderr


def git_ok(git, args, cwd, env):
    status, stdout, stderr = run([git, *args], cwd, env, b"")
    if status:
        raise RuntimeError((args, status, stdout, stderr))
    return stdout


def fixture(git, root, env, object_format):
    root.mkdir()
    for name in ("upstream.git", "alternate.git"):
        git_ok(git, ["init", "--quiet", "--bare", "--initial-branch=main",
                     "--object-format=" + object_format, name], root, env)
        git_ok(git, ["-C", name, "config", "receive.advertisePushOptions", "true"], root, env)
        git_ok(git, ["-C", name, "config", "uploadpack.allowFilter", "true"], root, env)
    git_ok(git, ["init", "--quiet", "--initial-branch=main",
                 "--object-format=" + object_format, "work"], root, env)
    work = root / "work"
    (work / "dir").mkdir()
    for index in (1, 2, 3):
        (work / ("first" if index % 2 else "dir/second")).write_text(str(index) + "\n")
        git_ok(git, ["add", "."], work, env)
        git_ok(git, ["commit", "--quiet", "-m", f"commit {index}"], work, env)
        if index == 1:
            git_ok(git, ["branch", "topic"], work, env)
            git_ok(git, ["tag", "-a", "v1", "-m", "release"], work, env)
        if index == 2:
            git_ok(git, ["branch", "café"], work, env)
            git_ok(git, ["push", "--quiet", "../upstream.git", "--all"], work, env)
            git_ok(git, ["push", "--quiet", "../upstream.git", "--tags"], work, env)
    git_ok(git, ["remote", "add", "origin", "../upstream.git"], work, env)
    git_ok(git, ["clone", "--quiet", "--bare", "work", "bare.git"], root, env)
    git_ok(git, ["-C", "work", "bundle", "create", str(root / "bootstrap.bundle"), "--all"], root, env)
    for name in ("empty", "blank"):
        git_ok(git, ["init", "--quiet", "--initial-branch=main",
                     "--object-format=" + object_format, name], root, env)
    for name in ("work", "blank"):
        if name == "blank":
            git_ok(git, ["-C", name, "remote", "add", "origin", "../upstream.git"], root, env)
        git_ok(git, ["-C", name, "remote", "add", "second", "../upstream.git"], root, env)
        git_ok(git, ["-C", name, "config", "remotes.team", "origin second"], root, env)


def files(root):
    result = {}
    for path in root.rglob("*"):
        mode = path.lstat().st_mode
        name = str(path.relative_to(root))
        if stat.S_ISLNK(mode):
            result[name] = (mode, os.readlink(path))
        elif stat.S_ISREG(mode):
            result[name] = (mode, path.read_bytes())
        elif stat.S_ISDIR(mode):
            result[name] = (mode, None)
    return result


def case(git, ngit, root, template, command, row, env, layout):
    label, args, *inputs = row
    states = []
    for program in (git, ngit):
        folder = root / "case"
        shutil.copytree(template, folder)
        address = {"work/dir": "../../upstream.git", ".": "upstream.git"}.get(
            layout, "../upstream.git")
        replace = {"@": address, "%": (folder / "upstream.git").as_uri(), "+": "../alternate.git"}
        cwd = folder / layout
        if layout == "linked":
            git_ok(git, ["-C", "work", "worktree", "add", "--quiet", "../linked", "topic"], folder, env)
        command_env = env
        if command == "upload-pack":
            command_env = dict(env, GIT_PROTOCOL="version=2", GIT_USER_AGENT="ngit/2.47.3")
            for key in ("transfer.advertiseObjectInfo", "uploadpack.advertiseBundleURIs"):
                git_ok(git, ["-C", "upstream.git", "config", key, "true"], folder, env)
        before = files(folder)
        result = run([program, command, *(replace.get(arg, arg) for arg in args)],
                     cwd, command_env, inputs[0] if inputs else b"")
        after = files(folder)
        changes = {path: after.get(path) for path in before.keys() | after.keys()
                   if before.get(path) != after.get(path)}
        states.append((result, changes))
        shutil.rmtree(folder)
    expected, actual = states
    if expected == actual:
        return True
    a, b = expected[1], actual[1]
    paths = sorted(path for path in a.keys() | b.keys() if a.get(path) != b.get(path))
    print(f"{command} {label} ({layout}) Git={expected[0]!r} ngit={actual[0]!r} files={paths!r}")
    return False


def main():
    ngit = os.path.abspath(sys.argv[1])
    commands = sys.argv[2:]
    suites = (("fetch-pack", FETCH, "empty"), ("send-pack", SEND, "work"),
              ("ls-remote", LS_REMOTE, "blank"), ("fetch", FETCH_PORCELAIN, "blank"),
              ("push", PUSH_PORCELAIN, "work"), ("clone", CLONE, "."),
              ("upload-pack", UPLOAD, "work"), ("upload-archive", UPLOAD_ARCHIVE, "work"),
              ("remote-fd", REMOTE_FD, "work"), ("remote-ext", REMOTE_EXT, "work"))
    if any(command not in {suite[0] for suite in suites} for command in commands):
        raise SystemExit("usage: wire-plumbing-options.py NGIT [COMMAND...]")
    git = shutil.which("git")
    if not git:
        raise SystemExit("git is required on PATH")
    workdir = subprocess.check_output(
        ["sh", "-c", 'cd "$(mktemp -d)" || exit 1\npwd'], text=True).rstrip("\n")
    root = Path(workdir)
    try:
        home = root / "home"
        home.mkdir()
        templates = root / "templates"
        templates.mkdir()
        env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
        env.update(HOME=str(home), LC_ALL="C", TZ="UTC", GIT_CONFIG_NOSYSTEM="1",
                   GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_SYSTEM="/dev/null",
                   GIT_TEMPLATE_DIR=str(templates),
                   GIT_AUTHOR_NAME="Wire Test", GIT_AUTHOR_EMAIL="wire@example.invalid",
                   GIT_COMMITTER_NAME="Wire Test", GIT_COMMITTER_EMAIL="wire@example.invalid",
                   GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
        template = root / "fixture"
        sha256 = root / "sha256"
        fixture(git, template, env, "sha1")
        fixture(git, sha256, env, "sha256")
        failed = 0
        for command, rows, default in suites:
            if commands and command not in commands:
                continue
            cases = [(template, row, default) for row in rows]
            smoke = {
                "fetch-pack": ("layout", ["--no-progress", "@", "HEAD"]),
                "send-pack": ("layout", ["--dry-run", "@", "HEAD:refs/heads/new"]),
                "ls-remote": ("layout", ["--symref", "@"]),
                "fetch": ("layout", ["--dry-run", "@", "HEAD"]),
                "push": ("layout", ["--dry-run", "@", "HEAD:refs/heads/new"]),
                "clone": ("layout", ["--no-checkout", "%", "checkout"]),
                "upload-pack": ("layout", ["--stateless-rpc", "@"], UPLOAD_REF_REQUEST),
                "upload-archive": ("layout", ["@"], archive_request(["HEAD"])),
                "remote-fd": ("layout", ["origin", "0,1"], b"capabilities\n"),
                "remote-ext": ("layout", ["origin", "/bin/echo %S"], HELPER_CONNECT),
            }[command]
            if command != "clone":
                cases.extend((template, smoke, layout) for layout in ("bare.git", "work/dir", "linked"))
            cases.append((sha256, smoke, default))
            differences = sum(not case(git, ngit, root, selected, command, row, env, layout)
                              for selected, row, layout in cases)
            print(f"{command}: {len(cases)} hand cases, {differences} differences")
            failed += differences
        return bool(failed)
    finally:
        shutil.rmtree(root)


if __name__ == "__main__":
    raise SystemExit(main())
