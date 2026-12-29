#!/usr/bin/env python3
"""Random differential checks for ngit show-related inspection commands."""
import argparse
import os
import random
import shutil
import subprocess
import tempfile
import time

BASE_ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
                LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
                GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
                GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x",
                GIT_AUTHOR_DATE="1700000999 +0000",
                GIT_COMMITTER_DATE="1700000999 +0000")


def run(argv, cwd):
    p = subprocess.run(argv, cwd=cwd, env=BASE_ENV, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=30)
    return p.returncode, p.stdout, p.stderr


def snapshot(path):
    return tuple(run(["git"] + args, path) for args in (
        ["show-ref"], ["ls-files", "--stage", "-z"], ["status", "--porcelain=v2", "-z"],
        ["count-objects", "-v"]))


def clipped(data):
    text = repr(data[:300])
    return text + ("..." if len(data) > 300 else "")


def first_difference(want, got):
    """Return short byte context for the first exact comparison failure."""
    if want == got:
        return "equal"
    limit = min(len(want), len(got))
    offset = next((i for i in range(limit) if want[i] != got[i]), limit)
    return "offset %d lengths %d/%d git=%s ngit=%s" % (
        offset, len(want), len(got), clipped(want[max(0, offset - 60):offset + 120]),
        clipped(got[max(0, offset - 60):offset + 120]))


def seeds(text):
    result = []
    for part in text.split(","):
        lo, sep, hi = part.partition("-")
        result.extend(range(int(lo), int(hi if sep else lo) + 1))
    return result


def diff_index_case(seed, case, ngit, keep):
    """Compare combined diff-index output for an unresolved merge."""
    path = tempfile.mkdtemp(prefix="ngit-show-index-")
    run(["git", "init", "-q", "-b", "main", path], os.getcwd())
    with open(os.path.join(path, "conflict"), "w", encoding="utf-8") as f:
        f.write("base line\n")
    run(["git", "add", "conflict"], path)
    subprocess.run(["git", "commit", "-qm", "base"], cwd=path, env=BASE_ENV,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "-b", "side"], path)
    with open(os.path.join(path, "conflict"), "w", encoding="utf-8") as f:
        f.write("side value %d\n" % case)
    subprocess.run(["git", "commit", "-qam", "side"], cwd=path, env=BASE_ENV,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "main"], path)
    with open(os.path.join(path, "conflict"), "w", encoding="utf-8") as f:
        f.write("main value %d\n" % seed)
    subprocess.run(["git", "commit", "-qam", "main"], cwd=path, env=BASE_ENV,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "merge", "side"], path)
    before = snapshot(path)
    args = (["diff-index", "-c", "HEAD"], ["diff-index", "--cc", "HEAD"],
            ["diff-index", "-c", "--cached", "HEAD"],
            ["diff-index", "--cc", "--cached", "HEAD"],
            ["diff-index", "-c", "--raw", "HEAD"],
            ["diff-index", "--cc", "--name-status", "-z", "HEAD"])
    differences = []
    for command in args:
        want = run(["git"] + command, path)
        got = run([ngit] + command, path)
        if want != got:
            differences.append((command, want, got))
    after = snapshot(path)
    if differences or before != after:
        print("seed %d case %d: diff-index combined" % (seed, case))
        for command, want, got in differences:
            print("args=%r git=%d ngit=%d" % (command, want[0], got[0]))
            print("git stdout=%s stderr=%s" % (clipped(want[1]), clipped(want[2])))
            print("ngit stdout=%s stderr=%s" % (clipped(got[1]), clipped(got[2])))
        if before != after:
            print("diff-index changed repository state")
        if keep:
            print("kept %s" % path)
        else:
            shutil.rmtree(path)
        return max(1, len(differences))
    shutil.rmtree(path)
    return 0


def one_case(seed, case, ngit, keep):
    index_failed = diff_index_case(seed, case, ngit, keep)
    rng = random.Random((seed << 32) ^ case)
    path = tempfile.mkdtemp(prefix="ngit-show-")
    init = ["git", "init", "-q", "-b", "main"]
    if rng.randrange(5) == 0:
        init.append("--object-format=sha256")
    init.append(path)
    run(init, os.getcwd())
    with open(os.path.join(path, "src.c"), "w", encoding="utf-8") as f:
        f.write("int foo(void) {\n return 1;\n}\nint bar(void) {\n return 2;\n}\n")
    for i in range(rng.randrange(2, 8)):
        with open(os.path.join(path, "file"), "a", encoding="utf-8") as f:
            f.write("line %d %d\n" % (i, rng.randrange(1000)))
        run(["git", "add", "file"], path)
        env = dict(BASE_ENV, GIT_AUTHOR_DATE="170000000%d +0000" % (i % 10),
                   GIT_COMMITTER_DATE="170000000%d +0000" % (i % 10))
        subprocess.run(["git", "commit", "-qm", "case %d" % i], cwd=path, env=env,
                       stdin=subprocess.DEVNULL, check=True, capture_output=True)
    refs = ["HEAD~%d" % i for i in range(1, min(5, i + 1))]
    base = rng.choice(refs)
    base_oid = run(["git", "rev-parse", base], path)[1].decode().strip()
    branch_tips = []
    for branch, stamp in (("left", 1700100001), ("right", 1700100002)):
        run(["git", "checkout", "-q", "-b", branch, base_oid], path)
        with open(os.path.join(path, "file"), "a", encoding="utf-8") as f:
            changed = branch == "right" and case % 3 == 0
            f.write("changed patch\n" if changed else "paired patch\n")
        env = dict(BASE_ENV, GIT_AUTHOR_DATE="@%d +0000" % stamp,
                   GIT_COMMITTER_DATE="@%d +0000" % stamp)
        subprocess.run(["git", "commit", "-qam", "paired subject"], cwd=path, env=env,
                       stdin=subprocess.DEVNULL, check=True, capture_output=True)
        branch_tips.append(branch)
    extra_branch = rng.choice(["left", "right"])
    run(["git", "checkout", "-q", extra_branch], path)
    with open(os.path.join(path, "g"), "w", encoding="utf-8") as f:
        f.write("only on " + extra_branch + "\n")
    run(["git", "add", "g"], path)
    env = dict(BASE_ENV, GIT_AUTHOR_DATE="@1700100003 +0000",
               GIT_COMMITTER_DATE="@1700100003 +0000")
    subprocess.run(["git", "commit", "-qm", "extra on " + extra_branch], cwd=path, env=env,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "-b", "line-rename", base_oid], path)
    run(["git", "mv", "file", "renamed-file"], path)
    subprocess.run(["git", "commit", "-qm", "rename file"], cwd=path, env=BASE_ENV,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "right"], path)
    run(["git", "checkout", "-q", "-b", "line-shift"], path)
    with open(os.path.join(path, "file"), "r+", encoding="utf-8") as f:
        content = f.read()
        f.seek(0)
        f.write("inserted before range\n" + content)
        f.truncate()
    run(["git", "add", "file"], path)
    subprocess.run(["git", "commit", "-qm", "insert before line range"], cwd=path,
                   env=BASE_ENV, stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "-b", "line-merge", "right"], path)
    run(["git", "checkout", "-q", "-b", "line-topic", base_oid], path)
    with open(os.path.join(path, "topic-file"), "w", encoding="utf-8") as f:
        f.write("line introduced on side of merge\n")
    run(["git", "add", "topic-file"], path)
    subprocess.run(["git", "commit", "-qm", "line topic"], cwd=path, env=BASE_ENV,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "line-merge"], path)
    subprocess.run(["git", "merge", "--no-edit", "line-topic"], cwd=path, env=BASE_ENV,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "right"], path)
    pick = rng.randrange(4)
    if pick == 0:
        args = ["range-diff", base_oid + "..left", base_oid + "..right"]
    elif pick == 1:
        args = ["range-diff", base_oid, "main", "main"]
    elif pick == 2:
        args = ["range-diff", "left...right"]
    else:
        args = ["range-diff", base_oid + "..left", base_oid + "..left"]
    option = rng.choice([[], ["--creation-factor=65"], ["--creation-factor", "45"],
                         ["-U0"], ["-U", "1"], ["--unified=0"],
                         ["--no-dual-color"], ["--left-only"], ["--right-only"],
                         ["--cre=60"], ["--left"], ["--right"],
                         ["--no-creation-factor"], ["--notes"], ["--no-notes"],
                         ["--diff-merges=off"], ["--color=always"], ["--color=never"],
                         ["--color=auto"], ["--no-color"]])
    if case == 0:
        # Start with the smallest successful range-diff: the same non-empty
        # range on both sides, with no formatting options or pathspec.
        args = ["range-diff", base_oid + "..left", base_oid + "..left"]
        option = []
    elif case == 1:
        option = ["--right-only"]
    args[1:1] = option
    if case != 0 and rng.random() < 0.3:
        args += ["--", "file"]
    diagnostic = None if case == 0 else rng.randrange(15)
    if diagnostic == 0:
        args = ["range-diff"]
    elif diagnostic == 1:
        args = ["range-diff", "-h"]
    elif diagnostic == 2:
        args = ["range-diff", "--unknown-option"]
    elif diagnostic == 3:
        args = ["range-diff", "--diff-merges=off"]
    for branch, subject in (("message-left", "left message"),
                            ("message-right", "right message")):
        run(["git", "checkout", "-q", "-b", branch, base_oid], path)
        with open(os.path.join(path, "message-file"), "w", encoding="utf-8") as f:
            f.write("same patch content\n")
        run(["git", "add", "message-file"], path)
        subprocess.run(["git", "commit", "-qm", subject], cwd=path, env=BASE_ENV,
                       stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "-b", "series-base", base_oid], path)
    series_path = os.path.join(path, "series.txt")
    with open(series_path, "w", encoding="utf-8") as f:
        f.writelines("line %d\n" % i for i in range(1, 31))
    run(["git", "add", "series.txt"], path)
    subprocess.run(["git", "commit", "-qm", "series base"], cwd=path, env=BASE_ENV,
                   stdin=subprocess.DEVNULL, check=True, capture_output=True)
    series_base = run(["git", "rev-parse", "HEAD"], path)[1].decode().strip()
    for branch, steps in (("series-left", ((8, "T1", "topic 1"),
                                             (17, "T2", "topic 2"),
                                             (24, "T3", "topic 3"))),
                          ("series-right", ((2, "prep", "prep"),
                                              (8, "T11", "topic 1"),
                                              (24, "T33", "topic 3"),
                                              (30, "new one", "new one")))):
        run(["git", "checkout", "-q", "-b", branch, series_base], path)
        for line_number, value, subject in steps:
            with open(series_path, "r", encoding="utf-8") as f:
                series_lines = f.readlines()
            series_lines[line_number - 1] = value + "\n"
            with open(series_path, "w", encoding="utf-8") as f:
                f.writelines(series_lines)
            run(["git", "add", "series.txt"], path)
            subprocess.run(["git", "commit", "-qm", subject], cwd=path, env=BASE_ENV,
                           stdin=subprocess.DEVNULL, check=True, capture_output=True)
    run(["git", "checkout", "-q", "right"], path)
    message_args = ["range-diff", base_oid + "..message-left",
                    base_oid + "..message-right"]
    branch_range_args = ["range-diff", base_oid + "..left", base_oid + "..right"]
    path_range_args = ["range-diff", "--no-patch", base_oid + "..left",
                       base_oid + "..right", "--", "file"]
    conflicting_range_args = ["range-diff", "--left-only", "--right-only",
                              base_oid + "..left", base_oid + "..right"]
    series_args = ["range-diff", series_base + "..series-left",
                   series_base + "..series-right"]
    before = snapshot(path)
    want = run(["git"] + args, path)
    got = run([ngit] + args, path)
    message_want = run(["git"] + message_args, path)
    message_got = run([ngit] + message_args, path)
    branch_range_want = run(["git"] + branch_range_args, path)
    branch_range_got = run([ngit] + branch_range_args, path)
    path_range_want = run(["git"] + path_range_args, path)
    path_range_got = run([ngit] + path_range_args, path)
    conflicting_range_want = run(["git"] + conflicting_range_args, path)
    conflicting_range_got = run([ngit] + conflicting_range_args, path)
    series_want = run(["git"] + series_args, path)
    series_got = run([ngit] + series_args, path)
    patch_tip = "left" if case == 0 else "right"
    patch_args = ["format-patch", "--stdout", "--cover-letter",
                  "--range-diff=" + base_oid + "..left", base_oid + ".." + patch_tip]
    patch_want = run(["git"] + patch_args, path)
    patch_got = run([ngit] + patch_args, path)
    multi_args = ["format-patch", "--stdout",
                  "--range-diff=" + base_oid + "..left", base_oid + ".." + patch_tip]
    multi_want = run(["git"] + multi_args, path)
    multi_got = run([ngit] + multi_args, path)
    word_args = ["format-patch", "--stdout", "--word-diff", "--word-diff=porcelain",
                 base_oid + "..right"]
    word_want = run(["git"] + word_args, path)
    word_got = run([ngit] + word_args, path)
    line_args = ["log", "-L1,1:file", "-s", "--oneline", "right"]
    line_want = run(["git"] + line_args, path)
    line_got = run([ngit] + line_args, path)
    patch_line_args = ["log", "-L1,1:file", "-p", "--oneline", "right"]
    patch_line_want = run(["git"] + patch_line_args, path)
    patch_line_got = run([ngit] + patch_line_args, path)
    graph_line_args = ["log", "-L1,1:file", "-s", "--graph", "--oneline", "right"]
    graph_line_want = run(["git"] + graph_line_args, path)
    graph_line_got = run([ngit] + graph_line_args, path)
    multi_line_args = ["log", "-L1,1:file", "-L2,2:file", "-s", "--oneline", "right"]
    multi_line_want = run(["git"] + multi_line_args, path)
    multi_line_got = run([ngit] + multi_line_args, path)
    multi_line_patch_args = ["log", "-L1,1:file", "-L2,2:file", "-p", "--oneline", "right"]
    multi_line_patch_want = run(["git"] + multi_line_patch_args, path)
    multi_line_patch_got = run([ngit] + multi_line_patch_args, path)
    disjoint_line_args = ["log", "-L1,1:file", "-L3,3:file", "-p", "--oneline", "right"]
    disjoint_line_want = run(["git"] + disjoint_line_args, path)
    disjoint_line_got = run([ngit] + disjoint_line_args, path)
    limited_line_args = ["log", "-L1,1:file", "--oneline", "-1", "right"]
    limited_line_want = run(["git"] + limited_line_args, path)
    limited_line_got = run([ngit] + limited_line_args, path)
    reverse_line_args = ["log", "--reverse", "-L1,1:file", "--format=%s", "-s", "right"]
    reverse_line_want = run(["git"] + reverse_line_args, path)
    reverse_line_got = run([ngit] + reverse_line_args, path)
    perl_log_args = ["log", "-P", "--grep=case \\d+", "--format=%s"]
    perl_log_want = run(["git"] + perl_log_args, path)
    perl_log_got = run([ngit] + perl_log_args, path)
    perl_grep_args = ["grep", "-P", "-n", "\\d+", "--", "file"]
    perl_grep_want = run(["git"] + perl_grep_args, path)
    perl_grep_got = run([ngit] + perl_grep_args, path)
    show_line_args = ["show", "-L1,1:file", "-s", "--format=%s", "right"]
    show_line_want = run(["git"] + show_line_args, path)
    show_line_got = run([ngit] + show_line_args, path)
    function_args = ["log", "-L:foo:src.c", "-s", "--oneline", "right"]
    function_want = run(["git"] + function_args, path)
    function_got = run([ngit] + function_args, path)
    regexp_args = ["log", "-L/return 1;/,/return 2;/:src.c", "-s", "--oneline", "right"]
    regexp_want = run(["git"] + regexp_args, path)
    regexp_got = run([ngit] + regexp_args, path)
    rename_line_args = ["log", "-L1,1:renamed-file", "-s", "--oneline", "line-rename"]
    rename_line_want = run(["git"] + rename_line_args, path)
    rename_line_got = run([ngit] + rename_line_args, path)
    rename_line_patch_args = ["log", "-L1,1:renamed-file", "-p", "--oneline", "line-rename"]
    rename_line_patch_want = run(["git"] + rename_line_patch_args, path)
    rename_line_patch_got = run([ngit] + rename_line_patch_args, path)
    shifted_line_args = ["log", "-L2,2:file", "-s", "--oneline", "line-shift"]
    shifted_line_want = run(["git"] + shifted_line_args, path)
    shifted_line_got = run([ngit] + shifted_line_args, path)
    merged_line_args = ["log", "-L1,1:topic-file", "-s", "--oneline", "line-merge"]
    merged_line_want = run(["git"] + merged_line_args, path)
    merged_line_got = run([ngit] + merged_line_args, path)
    old_patch = "left~1" if extra_branch == "left" else "left"
    new_patch = ("left" if case == 0 else
                 "right~1" if extra_branch == "right" else "right")
    interdiff_args = ["format-patch", "--stdout", "--cover-letter",
                      "--range-diff=" + base_oid + ".." + old_patch,
                      "--interdiff=" + old_patch, base_oid + ".." + new_patch]
    interdiff_want = run(["git"] + interdiff_args, path)
    interdiff_got = run([ngit] + interdiff_args, path)
    interdiff_only_args = ["format-patch", "--stdout", "--interdiff=" + old_patch,
                           base_oid + ".." + new_patch]
    only_want = run(["git"] + interdiff_only_args, path)
    only_got = run([ngit] + interdiff_only_args, path)
    multi_interdiff_args = ["format-patch", "--stdout", "--interdiff=" + old_patch,
                            base_oid + ".." + patch_tip]
    multi_inter_want = run(["git"] + multi_interdiff_args, path)
    multi_inter_got = run([ngit] + multi_interdiff_args, path)
    follow_args = ["diff", "--follow", "right~1", "right", "--", "file"]
    follow_want = run(["git"] + follow_args, path)
    follow_got = run([ngit] + follow_args, path)
    combined_formats = [[], ["--stat"], ["--name-status", "-z"], ["--raw"], ["--summary"]]
    combined_args = ["diff"] + combined_formats[case % len(combined_formats)] + [
        base_oid, "left", "right"]
    combined_want = run(["git"] + combined_args, path)
    combined_got = run([ngit] + combined_args, path)
    combined4_args = ["diff", base_oid, "left", "right", "line-rename"]
    combined4_want = run(["git"] + combined4_args, path)
    combined4_got = run([ngit] + combined4_args, path)
    prefix_args = ["diff", "--name-status", "-z", "--line-prefix=@",
                   base_oid, "right"]
    prefix_want = run(["git"] + prefix_args, path)
    prefix_got = run([ngit] + prefix_args, path)
    git_output = os.path.join(path, "git-diff-output")
    ngit_output = os.path.join(path, "ngit-diff-output")
    output_args = ["diff", "--summary", "--relative", base_oid, "right"]
    output_want = run(["git", "--no-pager", "diff", "--summary", "--relative",
                       "--output=" + git_output, base_oid, "right"], path)
    output_got = run([ngit, "diff", "--summary", "--relative",
                      "--output=" + ngit_output, base_oid, "right"], path)
    output_want_file = open(git_output, "rb").read() if os.path.exists(git_output) else None
    output_got_file = open(ngit_output, "rb").read() if os.path.exists(ngit_output) else None
    for output_path in (git_output, ngit_output):
        if os.path.exists(output_path):
            os.unlink(output_path)
    after = snapshot(path)
    if (want != got or patch_want != patch_got or multi_want != multi_got
            or word_want != word_got or line_want != line_got
            or conflicting_range_want != conflicting_range_got
            or path_range_want != path_range_got
            or patch_line_want != patch_line_got
            or graph_line_want != graph_line_got
            or multi_line_want != multi_line_got or function_want != function_got
            or multi_line_patch_want != multi_line_patch_got
            or disjoint_line_want != disjoint_line_got
            or limited_line_want != limited_line_got
            or reverse_line_want != reverse_line_got
            or perl_log_want != perl_log_got
            or perl_grep_want != perl_grep_got
            or show_line_want != show_line_got
            or regexp_want != regexp_got or rename_line_want != rename_line_got
            or rename_line_patch_want != rename_line_patch_got
            or shifted_line_want != shifted_line_got
            or merged_line_want != merged_line_got
            or interdiff_want != interdiff_got
            or only_want != only_got
            or multi_inter_want != multi_inter_got or follow_want != follow_got
            or combined_want != combined_got
            or combined4_want != combined4_got
            or prefix_want != prefix_got
            or output_want != output_got or output_want_file != output_got_file
            or before != after):
        print("seed %d case %d: %r" % (seed, case, args))
        print("git status=%d ngit status=%d state_unchanged=%s" %
              (want[0], got[0], before == after))
        comparisons = (("range-diff", want, got),
                       ("range-diff message diff", message_want, message_got),
                       ("range-diff changed branches", branch_range_want, branch_range_got),
                       ("range-diff conflicting filters", conflicting_range_want,
                        conflicting_range_got),
                       ("range-diff paths", path_range_want, path_range_got),
                       ("range-diff series pairing", series_want, series_got),
                       ("format-patch cover", patch_want, patch_got),
                       ("format-patch", multi_want, multi_got), ("word-diff", word_want, word_got),
                       ("log -L", line_want, line_got), ("log -L graph", graph_line_want, graph_line_got),
                       ("log -L patch", patch_line_want, patch_line_got),
                       ("log -L multiple", multi_line_want, multi_line_got),
                       ("log -L disjoint ranges", disjoint_line_want,
                        disjoint_line_got),
                       ("log -L limit", limited_line_want, limited_line_got),
                       ("log -L reverse", reverse_line_want, reverse_line_got),
                       ("log -P", perl_log_want, perl_log_got),
                       ("grep -P", perl_grep_want, perl_grep_got),
                       ("show -L", show_line_want, show_line_got),
                       ("log -L function", function_want, function_got),
                       ("log -L regexp", regexp_want, regexp_got),
                       ("log -L rename", rename_line_want, rename_line_got),
                       ("log -L rename patch", rename_line_patch_want, rename_line_patch_got),
                       ("log -L shift", shifted_line_want, shifted_line_got),
                       ("format-patch interdiff", interdiff_want, interdiff_got),
                       ("interdiff only", only_want, only_got),
                       ("multi interdiff", multi_inter_want, multi_inter_got),
                       ("diff follow", follow_want, follow_got), ("line prefix", prefix_want, prefix_got),
                       ("combined diff", combined_want, combined_got),
                       ("four-revision diff", combined4_want, combined4_got),
                       ("output file", output_want, output_got))
        print("different checks: %s" % ", ".join(name for name, left, right in comparisons
                                                  if left != right))
        for name, left, right in comparisons:
            if left != right:
                print("%s status=%d/%d stdout=%s stderr=%s" %
                      (name, left[0], right[0], first_difference(left[1], right[1]),
                       first_difference(left[2], right[2])))
        if want != got:
            print("git stdout=%s stderr=%s" % (clipped(want[1]), clipped(want[2])))
            print("ngit stdout=%s stderr=%s" % (clipped(got[1]), clipped(got[2])))
        if combined4_want != combined4_got:
            print("four-revision args=%r git=%d ngit=%d" %
                  (combined4_args, combined4_want[0], combined4_got[0]))
            print("four-revision stdout: %s" %
                  first_difference(combined4_want[1], combined4_got[1]))
        for label, command, expected, actual in (
                ("log -L", line_args, line_want, line_got),
                ("log -L patch", patch_line_args, patch_line_want, patch_line_got),
                ("log -L graph", graph_line_args, graph_line_want, graph_line_got),
                ("log -L multiple", multi_line_args, multi_line_want, multi_line_got),
                ("log -L multiple patch", multi_line_patch_args,
                 multi_line_patch_want, multi_line_patch_got),
                ("log -L disjoint ranges", disjoint_line_args,
                 disjoint_line_want, disjoint_line_got),
                ("log -L limit", limited_line_args,
                 limited_line_want, limited_line_got),
                ("log -L reverse", reverse_line_args,
                 reverse_line_want, reverse_line_got),
                ("log -L function", function_args, function_want, function_got),
                ("log -L regexp", regexp_args, regexp_want, regexp_got),
                ("log -L rename patch", rename_line_patch_args,
                 rename_line_patch_want, rename_line_patch_got),
                ("log -L merge", merged_line_args,
                 merged_line_want, merged_line_got)):
            if expected != actual:
                print("%s args=%r git=%d ngit=%d" %
                      (label, command, expected[0], actual[0]))
                print("git stdout=%s stderr=%s" % (clipped(expected[1]), clipped(expected[2])))
                print("ngit stdout=%s stderr=%s" % (clipped(actual[1]), clipped(actual[2])))
        if patch_want != patch_got:
            print("format-patch args=%r git=%d ngit=%d" %
                  (patch_args, patch_want[0], patch_got[0]))
            print("format-patch stdout: %s" %
                  first_difference(patch_want[1], patch_got[1]))
            print("git stdout=%s stderr=%s" %
                  (clipped(patch_want[1]), clipped(patch_want[2])))
            print("ngit stdout=%s stderr=%s" %
                  (clipped(patch_got[1]), clipped(patch_got[2])))
        if interdiff_want != interdiff_got:
            print("interdiff args=%r git=%d ngit=%d" %
                  (interdiff_args, interdiff_want[0], interdiff_got[0]))
            print("interdiff stdout: %s" %
                  first_difference(interdiff_want[1], interdiff_got[1]))
        if multi_want != multi_got:
            print("format-patch multi stdout: %s" %
                  first_difference(multi_want[1], multi_got[1]))
            print("format-patch multi status/stderr: %d/%r vs %d/%r" %
                  (multi_want[0], multi_want[2], multi_got[0], multi_got[2]))
        if only_want != only_got:
            print("interdiff-only stdout: %s" %
                  first_difference(only_want[1], only_got[1]))
        if multi_inter_want != multi_inter_got:
            print("multi interdiff stdout: %s" %
                  first_difference(multi_inter_want[1], multi_inter_got[1]))
            print("git stdout=%s stderr=%s" %
                  (clipped(interdiff_want[1]), clipped(interdiff_want[2])))
            print("ngit stdout=%s stderr=%s" %
                  (clipped(interdiff_got[1]), clipped(interdiff_got[2])))
        if only_want != only_got:
            print("interdiff-only args=%r git=%d ngit=%d" %
                  (interdiff_only_args, only_want[0], only_got[0]))
            print("git stdout=%s stderr=%s" % (clipped(only_want[1]), clipped(only_want[2])))
            print("ngit stdout=%s stderr=%s" % (clipped(only_got[1]), clipped(only_got[2])))
        if follow_want != follow_got:
            print("diff-follow args=%r git=%d ngit=%d" %
                  (follow_args, follow_want[0], follow_got[0]))
            print("git stdout=%s stderr=%s" % (clipped(follow_want[1]), clipped(follow_want[2])))
            print("ngit stdout=%s stderr=%s" % (clipped(follow_got[1]), clipped(follow_got[2])))
        if prefix_want != prefix_got:
            print("diff line-prefix -z args=%r git=%d ngit=%d" %
                  (prefix_args, prefix_want[0], prefix_got[0]))
            print("git stdout=%s stderr=%s" % (clipped(prefix_want[1]), clipped(prefix_want[2])))
            print("ngit stdout=%s stderr=%s" % (clipped(prefix_got[1]), clipped(prefix_got[2])))
        if output_want != output_got or output_want_file != output_got_file:
            print("diff output args=%r git=%d ngit=%d file_equal=%s" %
                  (output_args, output_want[0], output_got[0],
                   output_want_file == output_got_file))
            print("git stdout=%s stderr=%s" % (clipped(output_want[1]), clipped(output_want[2])))
            print("ngit stdout=%s stderr=%s" % (clipped(output_got[1]), clipped(output_got[2])))
        if keep:
            print("kept %s" % path)
        else:
            shutil.rmtree(path)
        return 1 + index_failed
    shutil.rmtree(path)
    return index_failed


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("ngit")
    p.add_argument("--seeds", default="1")
    p.add_argument("--seconds", type=float, default=0)
    p.add_argument("--cases", type=int, default=20)
    p.add_argument("--keep", action="store_true")
    a = p.parse_args()
    seed_list = seeds(a.seeds)
    if a.cases < 1 or not seed_list:
        p.error("--cases and --seeds must select at least one case and seed")
    start = time.time()
    total = failed = 0
    n = 0
    while n < len(seed_list) or (a.seconds and time.time() - start < a.seconds):
        seed = seed_list[n] if n < len(seed_list) else seed_list[-1] + n - len(seed_list) + 1
        for case in range(a.cases):
            failed += one_case(seed, case, a.ngit, a.keep)
            total += 1
            if a.seconds and time.time() - start >= a.seconds:
                break
        n += 1
        if a.seconds and time.time() - start >= a.seconds:
            break
    print("%d cases, %d differences" % (total, failed))
    return 1 if failed else 0


if __name__ == "__main__":
    raise SystemExit(main())
