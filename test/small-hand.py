#!/usr/bin/env python3
"""Deterministic synopsis and option cases for the small-command scope."""
import importlib.util
import os
from pathlib import Path
import random
import shutil
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("small_random", ROOT / "test" / "small-random.py")
small = importlib.util.module_from_spec(spec)
spec.loader.exec_module(small)

# (fixture command, argv, optional stdin). Cases are kept explicit so every
# option spelling and argument shape is reviewable beside the comparator.
CASES = [
    ("init-db", []), ("init-db", ["-q"]), ("init-db", ["--bare"]),
    ("init-db", ["--object-format=sha256"]), ("init-db", ["--ref-format=files"]),
    ("init-db", ["--initial-branch=topic"]),
    ("init-db", ["--", "one", "two"]), ("init-db", ["--shared="]),
    ("init-db", ["-h"]),
    ("init-db", ["--bad-option"]),
    ("stage", ["-A"]), ("stage", ["."]), ("stage", ["plain"]),
    ("stage", ["--dry-run", "."]),
    ("stage", ["--intent-to-add", "plain"]),
    ("stage", ["--intent-to-add"]), ("stage", ["--", "space name"]),
    ("stage", ["-h"]),
    ("stage", ["--bad-option"]),
    ("fsck-objects", []), ("fsck-objects", ["--full"]),
    ("fsck-objects", ["--no-dangling"]),
    ("fsck-objects", ["--connectivity-only"]),
    ("fsck-objects", ["--no-progress"]), ("fsck-objects", ["--strict"]),
    ("fsck-objects", ["--unreachable"]), ("fsck-objects", ["--lost-found"]),
    ("fsck-objects", ["--", "plain"]),
    ("fsck-objects", ["-h"]),
    ("fsck-objects", ["--bad-option"]),
    ("column", ["--mode=auto"]), ("column", ["--mode=column"]),
    ("column", ["--mode=row"]), ("column", ["--mode=plain"]),
    ("column", ["--mode=dense"]), ("column", ["--mode=nodense"]),
    ("column", ["--mode=always"]), ("column", ["--mode=never"]),
    ("column", ["--no-mode"]), ("column", ["--width", "12"]),
    ("column", ["--padding=2"]), ("column", ["--indent", ">"]),
    ("column", ["--nl", ":"]), ("column", ["--raw-mode", "1"]),
    ("column", ["--command=column"]),
    ("column", ["--command=case"]),
    ("column", ["--mode=always,row,dense"]),
    ("column", ["--mode=column", "--width=12"]),
    ("column", ["--mode=plain", "--indent=>", "--nl=:"]),
    ("column", ["--wid=12"]), ("column", ["--width"]),
    ("column", ["--padding="]), ("column", ["--width="]),
    ("column", ["--mode=unknown"]), ("column", ["--"]),
    ("column", ["--bad-option"]), ("column", [], b""),
    ("check-mailmap", ["Old Person <old@x>"]),
    ("check-mailmap", ["<only@x>"]),
    ("check-mailmap", ["--stdin"], b"Old Person <old@x>\n<only@x>\n"),
    ("check-mailmap", ["--stdin"], b""),
    ("check-mailmap", ["--mailmap-file=extra.map", "Other <other@x>"]),
    ("check-mailmap", ["--mailmap-file", "extra.map", "Other <other@x>"]),
    ("check-mailmap", ["--mailmap-file"]), ("check-mailmap", []),
    ("check-mailmap", ["--mailmap-blob=$BLOB", "Other <other@x>"]),
    ("check-mailmap", ["--no-stdin", "Old Person <old@x>"]),
    ("check-mailmap", ["--no-mailmap-file", "Old Person <old@x>"]),
    ("check-mailmap", ["--no-mailmap-blob", "Old Person <old@x>"]),
    ("check-mailmap", ["--", "Old Person <old@x>"]),
    ("check-mailmap", ["-h"]), ("check-mailmap", ["--bad-option"]),
    ("for-each-repo", ["--config=maintenance.repo", "--", "status", "--short"]),
    ("for-each-repo", ["--config=maintenance.repo", "status", "--short"]),
    ("for-each-repo", ["--config=maintenance.repo", "status", "--short", "--untracked-files=all"]),
    ("for-each-repo", ["--keep-going", "--config=maintenance.repo", "--", "status", "--short"]),
    ("for-each-repo", ["--config"]), ("for-each-repo", ["-h"]),
    ("hook", ["run", "post-checkout", "--", "arg"]),
    ("hook", ["run", "--ignore-missing", "absent"]),
    ("hook", ["run", "--to-stdin=input", "post-checkout"]),
    ("hook", ["run", "absent"]), ("hook", ["run"]), ("hook", ["run", "-h"]),
    ("hook", ["run", "--bad-option"]),
    ("request-pull", ["main", "local.git", "main"]),
    ("request-pull", ["main", "local.git", "topic"]),
    ("request-pull", ["-p", "main", "local.git", "topic"]),
    ("request-pull", ["-h"]), ("request-pull", []),
    ("request-pull", ["--bad-option"]),
    ("help", ["-h"]), ("help", ["-a"]), ("help", ["--all"]),
    ("help", ["-g"]), ("help", ["--guides"]),
    ("help", ["--config"]), ("help", ["--unknown"]), ("help", []),
    ("refs", ["verify"]), ("refs", ["verify", "--strict"]),
    ("refs", ["verify", "--verbose"]), ("refs", ["verify", "-h"]),
    ("refs", ["verify", "unexpected"]),
    ("refs", ["migrate", "--ref-format=files"]),
    ("refs", ["migrate", "--ref-format=reftable"]),
    ("refs", ["migrate", "--dry-run"]), ("refs", ["migrate", "-h"]),
    ("refs", ["-h"]), ("refs", ["--bad-option"]),
    ("refs-verify-populated", ["verify", "--verbose"]),
    ("bugreport", ["-h"]), ("bugreport", ["--output-directory", "missing-dir"]),
    ("bugreport", ["--suffix=case"]), ("bugreport", ["--no-suffix"]),
    ("bugreport", ["--output-directory"]), ("bugreport", ["--suffix"]),
    ("bugreport", ["--diagnose=all", "--suffix=case"]),
    ("bugreport", ["--no-diagnose", "--suffix=case"]),
    ("bugreport", ["--bad-option"]),
    ("diagnose", ["-h"]), ("diagnose", ["--mode=stats", "--suffix=case"]),
    ("diagnose", ["--mode=all", "--no-suffix"]), ("diagnose", ["--mode"]),
    ("diagnose", ["--output-directory=missing-dir"]),
    ("diagnose", ["--bad-option"]),
    ("replace", ["-l"]), ("replace", ["--format=long", "-l"]),
    ("replace", ["-f", "$OLD", "$NEW"]), ("replace", ["--graft", "$OLD"]),
    ("replace", ["-d", "0000000000000000000000000000000000000000"]),
    ("replace", ["-d"]), ("replace", ["--format=bogus", "-l"]),
    ("replace", ["--format=short", "-l"]), ("replace", ["-h"]),
    ("replace", ["--bad-option"]),
    ("replace-read", ["cat-file", "-t", "0000000000000000000000000000000000000000"]),
    ("replace-read", ["rev-list", "--count", "HEAD"]),
    ("replace-read-disabled", ["cat-file", "-t", "HEAD"]),
    ("replace-read-disabled", ["log", "-1", "--format=%s", "HEAD"]),
    ("replace-fsck", ["--full"]),
    ("replace-gc", []), ("replace-gc", ["--aggressive"]),
    ("replace-repack", ["-ad"]),
    ("replace-clone", ["--no-hardlinks", ".", "../clone"]),
    ("replace-convert", ["--convert-graft-file"]),
    ("replace-edit", ["--edit", "$OLD"]),
    ("tag-trailer", ["-a", "v1", "-m", "body", "--trailer=Reviewed-by: Me"]),
    ("tag-trailer", ["-h"]),
    ("tag-trailer", ["-a", "v2", "-m", "body", "--trailer", "Reviewed-by: You"]),
    ("tag-trailer", ["-a", "v3", "-m", "body", "--trailer"]),
    ("tag-trailer", ["-a", "v1", "-m", "body", "--trailer=Acked-by: A", "--trailer=Tested-by: B"]),
    ("commit-options", ["--dry-run", "--short", "--null", "--untracked-files=all"]),
    ("commit-options", ["--dry-run", "--short", "--untracked-files=no"]),
    ("commit-options", ["--dry-run", "--verify"]),
    ("commit-options", ["--dry-run", "--post-rewrite"]),
    ("commit-options", ["-h"]), ("commit-options", ["--bad-option"]),
    ("add-options", ["--edit", "plain"]), ("add-options", ["-e", "plain"]),
    ("add-options", ["-e"]),
    ("add-options", ["--warn-embedded-repo", "nested"]),
    ("add-options", ["--no-warn-embedded-repo", "nested"]),
    ("add-options", ["--", "space name"]), ("add-options", ["-h"]),
    ("add-options", ["--edit"]), ("add-options", ["--bad-option"]),
    ("check-attr-source", ["--source", "HEAD", "source", "plain"]),
    ("check-attr-source", ["--source=HEAD", "source", "plain"]),
    ("check-attr-source", ["--source", "HEAD", "-a", "plain"]),
    ("check-attr-source", ["--source"]), ("check-attr-source", []),
    ("check-attr-source", ["-h"]),
    ("ls-files-format", ["--format=%(path)"]),
    ("ls-files-format", ["--format=%(path)|%(stage)|%(objectmode)|%(objectname)"]),
    ("ls-files-format", ["--format", "%(objecttype) %(path)"]),
    ("ls-files-format", ["--format=%(unknown)"]),
    ("ls-files-format", ["--f"]),
    ("ls-files-format", ["--format"]), ("ls-files-format", ["-h"]),
    ("ls-files-format", ["--bad-option"]),
    ("name-rev-all", ["--all"]), ("name-rev-all", ["--name-only", "--all"]),
    ("name-rev-all", ["--refs"]), ("name-rev-all", ["-h"]),
    ("name-rev-all", ["--bad-option"]),
]


def scoped_difference(case):
    """Return the task-authorized reason for an unavoidable text difference."""
    command, args = case[0], case[1]
    if command == "help" and args in ([], ["-a"], ["--all"], ["-g"], ["--guides"], ["--config"]):
        return "ngit lists its own commands or points to installed manual text"
    if command == "refs" and args == ["migrate", "--ref-format=reftable"]:
        return "the requested scope requires an explicit reftable refusal"
    if case[1] == ["--no-warn-embedded-repo", "nested"]:
        return "git 2.47.3 records a cut object name for a submodule of another hash; ngit refuses"
    if command == "bugreport" and any(arg.startswith("--diagnose") for arg in args):
        return "diagnostic report content and wording are ngit's own"
    if command == "diagnose" and "--no-suffix" in args and "--mode=all" in args:
        return "the reference git 2.47.3 crashes in this diagnostic mode"
    if command == "diagnose":
        return "diagnostic report content and wording are ngit's own"
    return None


def main():
    ngit = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else ROOT / "bin" / "ngit")
    selected = int(sys.argv[2]) if len(sys.argv) > 2 else None
    small.NGIT = ngit
    failed = 0
    checked = 0
    allowed = 0
    for index, case in enumerate(CASES):
        if selected is not None and selected != index:
            continue
        checked += 1
        root = tempfile.mkdtemp(prefix="ngit-small-hand-")
        os.chdir(root)
        argv, want, got, same_tree, root = small.command_case(
            random.Random(index), root, index, [case[0]], forced=case)
        if want != got or not same_tree:
            reason = scoped_difference(case)
            if reason:
                allowed += 1
                print("allowed hand case %d %s: %s" % (index, case[0], reason))
                shutil.rmtree(root)
                continue
            failed += 1
            print("hand case %d %s: %s" % (index, case[0], " ".join(map(repr, argv))))
            if want != got:
                print("  git:  status=%d stdout=%r stderr=%r" % (want[0], want[1][:200], want[2][:200]))
                print("  ngit: status=%d stdout=%r stderr=%r" % (got[0], got[1][:200], got[2][:200]))
                for label, left, right in (("stdout", want[1], got[1]), ("stderr", want[2], got[2])):
                    if left != right:
                        at = next((i for i, pair in enumerate(zip(left, right)) if pair[0] != pair[1]),
                                  min(len(left), len(right)))
                        print("  %s differs at byte %d (lengths %d/%d): %r / %r" %
                              (label, at, len(left), len(right), left[at:at + 100], right[at:at + 100]))
                        if label == "stdout":
                            print("  output tails: %r / %r" % (left[-100:], right[-100:]))
            if not same_tree:
                print("  repository differs")
        shutil.rmtree(root)
    print("%d hand cases, %d unexpected differences, %d scoped differences" %
          (checked, failed, allowed))
    return 1 if failed else 0


if __name__ == "__main__":
    raise SystemExit(main())
