#!/usr/bin/env python3
"""Differential random tests for fast-export's checked one-commit baseline."""
import argparse
import os
import random
import shutil
import subprocess
import sys
import time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="Fast Export", GIT_AUTHOR_EMAIL="fast@example.com",
           GIT_COMMITTER_NAME="Fast Import", GIT_COMMITTER_EMAIL="import@example.com",
           NGIT_NO_IMAGE="1")


def run(argv, cwd, env=ENV):
    return subprocess.run(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                          capture_output=True, timeout=30)


def seeds_arg(text):
    out = []
    for part in text.split(","):
        if "-" in part:
            first, last = map(int, part.split("-", 1))
            out.extend(range(first, last + 1))
        else:
            out.append(int(part))
    return out


def one_case(ngit, seed, keep):
    # The shell creates every test repository inside a fresh temporary folder.
    script = r'''cd "$(mktemp -d)" || exit 1
test_dir=$PWD
python3 - "$NGIT_ARG" "$SEED_ARG" <<'PY'
import os, random, shutil, subprocess, sys
ngit, seed = sys.argv[1], int(sys.argv[2])
rng = random.Random(seed)
os.environ["GIT_COMMITTER_DATE"] = "%d +0000" % (1700002000 + seed)
def call(args, cwd):
    return subprocess.run(args, cwd=cwd, env=os.environ.copy(), stdin=subprocess.DEVNULL,
                          capture_output=True, timeout=30)
def check(p, label):
    if p.returncode:
        raise RuntimeError(label + " failed: " + p.stderr.decode("utf-8", "replace"))
os.mkdir("source")
source = os.path.abspath("source")
init_args = ["git", "init", "-q", "--initial-branch=master"]
if rng.randrange(4) == 0:
    init_args += ["--object-format=sha256"]
check(call(init_args, source), "init")
check(call(["git", "config", "user.name", "Fast Export"], source), "name")
check(call(["git", "config", "user.email", "fast@example.com"], source), "email")
copy_source = "copy-source-%d" % seed
with open(os.path.join(source, copy_source), "wb") as f:
    f.write(b"x\n")
check(call(["git", "add", copy_source], source), "copy source add")
check(call(["git", "commit", "-q", "-m", "copy-source"], source), "copy source commit")
# Repeated -C may copy from unchanged files, but a modified destination stays
# an M even when its new blob exactly matches another path.
copy_unchanged = "copy-unchanged-%d" % seed
copy_modified = "copy-modified-%d" % seed
for path, content in ((copy_unchanged, b"shared\n"), (copy_modified, b"old\n")):
    with open(os.path.join(source, path), "wb") as f:
        f.write(content)
check(call(["git", "add", copy_unchanged, copy_modified], source), "copy destination setup")
check(call(["git", "commit", "-q", "-m", "copy-destination-setup"], source), "copy destination base")
with open(os.path.join(source, copy_modified), "wb") as f:
    f.write(b"shared\n")
check(call(["git", "add", copy_modified], source), "copy destination update")
check(call(["git", "commit", "-q", "-m", "copy-destination-update"], source), "copy destination update commit")
commit_count = rng.randrange(1, 5)
for index in range(commit_count):
    tracked = [p.decode("utf-8") for p in
               call(["git", "ls-files", "-z"], source).stdout.split(b"\0")
               if p and p.decode("utf-8") != copy_source]
    if index and tracked and rng.randrange(4) == 0:
        old = rng.choice(tracked)
        new = "renamed-%d-%d" % (index, seed)
        check(call(["git", "mv", old, new], source), "rename")
        if rng.randrange(2):
            with open(os.path.join(source, new), "ab") as f:
                f.write(("rename-change-%d\n" % seed).encode())
    else:
        for path_index in range(rng.randrange(0, 5)):
            name = rng.choice(["f%d" % rng.randrange(0, 7), "with space",
                               'quote"name', "caf\u00e9"])
            full = os.path.join(source, name)
            if os.path.exists(full) and rng.randrange(5) == 0:
                os.unlink(full)
            else:
                with open(full, "wb") as f:
                    f.write(bytes(rng.randrange(256) for _ in range(rng.randrange(0, 90))))
    check(call(["git", "add", "-A"], source), "add")
    env = os.environ.copy()
    env["GIT_AUTHOR_DATE"] = env["GIT_COMMITTER_DATE"] = "%d +0000" % (1700000000 + seed + index)
    p = subprocess.run(["git", "commit", "-q", "--allow-empty", "-m",
                        "subject-%d-%d" % (seed, index)], cwd=source, env=env,
                       stdin=subprocess.DEVNULL, capture_output=True, timeout=30)
    check(p, "commit")
if copy_source:
    original = copy_source
    copied = "copy-case-%d" % seed
    shutil.copyfile(os.path.join(source, original), os.path.join(source, copied))
    with open(os.path.join(source, original), "ab") as f:
        f.write(("copy-change-%d-%s\n" % (seed, "changed" * 8)).encode())
    check(call(["git", "add", "-A"], source), "copy add")
    env = os.environ.copy()
    env["GIT_AUTHOR_DATE"] = env["GIT_COMMITTER_DATE"] = "%d +0000" % (1700000000 + seed + commit_count)
    p = subprocess.run(["git", "commit", "-q", "-m", "copy-change-%d" % seed],
                       cwd=source, env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=30)
    check(p, "copy commit")
    commit_count += 1
for name in ("git-copy", "ngit-copy"):
    shutil.copytree(source, name)
options = rng.choice([[], ["--no-data"], ["--full-tree"], ["--no-full-tree"],
                      ["--show-original-ids"], ["--no-data", "--full-tree"],
                      ["--no-data", "--show-original-ids"],
                      ["--no-show-original-ids"], ["--all"],
                      ["--use-done-feature"], ["--no-use-done-feature"],
                      ["--mark-tags"], ["--all", "--mark-tags"],
                      ["--all", "--refspec=refs/heads/*:refs/heads/out/*"],
                      ["--reencode=yes"], ["--reencode=no"],
                      ["--all", "--tag-of-filtered-object=drop"],
                      ["--all", "--tag-of-filtered-object=rewrite"],
                      ["--all", "--signed-tags=verbatim"],
                      ["--all", "--signed-tags=abort"],
                      ["--all", "--signed-tags=strip"],
                      ["--all", "--signed-tags=warn"],
                      ["--all", "--signed-tags=warn-strip"],
                      ["--anonymize"], ["--all", "--anonymize"],
                      ["--anonymize", "--no-data"], ["--all", "--anonymize", "--no-data"],
                      ["--anonymize", "--anonymize-map=f0:pathX"],
                      ["--all", "--no-data"], ["--reverse"], ["-M"], ["-M50%"],
                      ["-M", "--no-data"], ["-C"], ["-C", "-C"],
                      ["--export-marks=marks"], ["--no-data", "--export-marks=marks"],
                      ["--import-marks=marks"],
                      ["--import-marks=marks", "--export-marks=next"],
                      ["--import-marks-if-exists=missing"]])
if "--all" in options:
    branch_target = "HEAD~1" if commit_count > 1 else "HEAD"
    for folder in ("source", "git-copy", "ngit-copy"):
        check(call(["git", "branch", "side", branch_target], folder), "side branch")
tags = []
if rng.randrange(2):
    for folder in ("source", "git-copy", "ngit-copy"):
        check(call(["git", "tag", "light"], folder), "lightweight tag")
    tags.append("light")
if rng.randrange(2):
    for folder in ("source", "git-copy", "ngit-copy"):
        check(call(["git", "tag", "-a", "v1", "-m", "annotated"], folder), "annotated tag")
    tags.append("v1")
if any(arg.startswith("--signed-tags=") for arg in options):
    for folder in ("source", "git-copy", "ngit-copy"):
        if call(["git", "rev-parse", "--verify", "refs/tags/v1"], folder).returncode:
            check(call(["git", "tag", "-a", "v1", "-m", "annotated"], folder), "signed tag")
        raw = call(["git", "cat-file", "tag", "v1"], folder).stdout
        signed = raw + b"\n-----BEGIN PGP SIGNATURE-----\nfake\n-----END PGP SIGNATURE-----\n"
        created = subprocess.run(["git", "hash-object", "-t", "tag", "-w", "--stdin"],
                                 cwd=folder, env=os.environ.copy(), input=signed,
                                 capture_output=True, timeout=30)
        check(created, "write signed tag")
        check(call(["git", "update-ref", "refs/tags/v1", created.stdout.decode().strip()],
                   folder), "update signed tag")
    if "v1" not in tags:
        tags.append("v1")
revision = (rng.choice(tags) if tags and "--all" not in options and rng.randrange(3) == 0 else
            "HEAD~1..HEAD" if commit_count > 1 and rng.randrange(2) else "HEAD")
tracked = [p.decode("utf-8") for p in
           call(["git", "ls-files", "-z"], source).stdout.split(b"\0") if p]
pathspecs = [rng.choice(tracked)] if tracked and rng.randrange(4) == 0 else []
if any(arg.startswith("--import-marks=") for arg in options):
    for folder, exporter in (("git-copy", "git"), ("ngit-copy", ngit)):
        check(call([exporter, "fast-export", "--export-marks=marks", "HEAD"], folder), "seed marks")
        with open(os.path.join(folder, "after-import"), "wb") as f:
            f.write(("after-%d\n" % seed).encode())
        check(call(["git", "add", "after-import"], folder), "add after marks")
        env = os.environ.copy()
        env["GIT_AUTHOR_DATE"] = env["GIT_COMMITTER_DATE"] = "%d +0000" % (1700001000 + seed)
        p = subprocess.run(["git", "commit", "-q", "-m", "after-marks"], cwd=folder,
                           env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=30)
        check(p, "commit after marks")
tail = ["--"] + pathspecs if pathspecs else []
git_result = call(["git", "fast-export"] + options + [revision] + tail, "git-copy")
ngit_result = call([ngit, "fast-export"] + options + [revision] + tail, "ngit-copy")
for probe in (["-C", "HEAD"], ["-C", "-C", "--no-data", "HEAD"],
              ["-M", "HEAD"], ["--reverse", "HEAD"]):
    git_probe = call(["git", "fast-export"] + probe, "git-copy")
    ngit_probe = call([ngit, "fast-export"] + probe, "ngit-copy")
    if (git_probe.returncode, git_probe.stdout, git_probe.stderr) != \
       (ngit_probe.returncode, ngit_probe.stdout, ngit_probe.stderr):
        left, right = git_probe.stdout, ngit_probe.stdout
        first = next((i for i, pair in enumerate(zip(left, right)) if pair[0] != pair[1]),
                     min(len(left), len(right)))
        sys.stderr.write("seed=%d copy-probe=%r statuses=%d/%d\n"
                         "stdout lengths=%d/%d first=%d around=%r/%r\n"
                         "git=%r\nngit=%r\n" %
                         (seed, probe, git_probe.returncode, ngit_probe.returncode,
                          len(left), len(right), first,
                          left[max(0, first-120):first+240],
                          right[max(0, first-120):first+240],
                          git_probe.stderr[:500], ngit_probe.stderr[:500]))
        sys.exit(1)
export_path = next((arg.split("=", 1)[1] for arg in options
                    if arg.startswith("--export-marks=")), None)
if export_path:
    mark_paths = (os.path.join("git-copy", export_path), os.path.join("ngit-copy", export_path))
    if [os.path.exists(path) for path in mark_paths] == [False, False]:
        mark_results = [None, None]
    elif all(os.path.exists(path) for path in mark_paths):
        mark_results = []
        for path in mark_paths:
            with open(path, "rb") as f:
                mark_results.append(dict(line.split() for line in f.read().splitlines()))
    else:
        sys.stderr.write("marks-file presence differs %r options=%r revision=%s\n" %
                         ([os.path.exists(path) for path in mark_paths], options, revision))
        sys.exit(1)
else:
    mark_results = [None, None]
if (git_result.returncode, git_result.stdout, git_result.stderr) != \
   (ngit_result.returncode, ngit_result.stdout, ngit_result.stderr) or \
   mark_results[0] != mark_results[1]:
    left, right = git_result.stdout, ngit_result.stdout
    first = next((i for i, pair in enumerate(zip(left, right)) if pair[0] != pair[1]),
                 min(len(left), len(right)))
    sys.stderr.write("seed=%d options=%r revision=%s paths=%r statuses=%d/%d\n"
                     "stdout lengths=%d/%d first-difference=%d tails=%r/%r\n"
                     "heads=%r/%r\n"
                     "around=%r/%r\n"
                     "stderr=%r/%r\n" %
        (seed, options, revision, pathspecs, git_result.returncode, ngit_result.returncode,
         len(left), len(right), first, left[-120:], right[-120:],
         left[:140], right[:140],
         left[max(0, first - 80):first + 160], right[max(0, first - 80):first + 160],
         git_result.stderr, ngit_result.stderr))
    sys.exit(1)

# Exercise fast-import's inline payload offsets, optional author, revision
# expressions, and nested paths on the same randomly generated history.
inline_data = ("payload-%d-%s\n" % (seed, "x" * rng.randrange(1, 12))).encode()
inline_data_2 = ("copy-%d\n" % seed).encode()
note_data = ("note-%d\n" % seed).encode()
stream = (b"commit refs/heads/imported\n"
          b"committer Fast Import <import@example.com> 1700003000 +0000\n"
          b"data 15\ninline-imported\n"
          b"from refs/heads/master^0\n"
          b"deleteall\n"
          b'M 100644 inline "new path"\n'
          b"data %d\n" % len(inline_data) + inline_data + b"\n" +
          b"M 100644 inline nested/file\n"
          b"data %d\n" % len(inline_data_2) + inline_data_2 + b"\n")
stream += (b"commit refs/heads/notes\n"
           b"committer Fast Import <import@example.com> 1700003001 +0000\n"
           b"data 12\ninline-notes\n"
           b"from refs/heads/master^0\n"
           b"N inline refs/heads/master^0\n"
           b"data %d\n" % len(note_data) + note_data + b"\n")
# Add a seeded stream that exercises marks, parent chains, C-quoted and UTF-8
# paths, deletes, copies, resets, annotated tags and marks-file output.
import json
chain_count = rng.randrange(2, 5)
first_mark = 10000 + seed * 10
blob_payload = ("marked-blob-%d\n" % seed).encode()
random_stream = (b"blob\nmark :%d\ndata %d\n" % (first_mark, len(blob_payload))
                 + blob_payload + b"\n")
last_mark = first_mark
previous_path = None
for index in range(chain_count):
    mark = first_mark + index + 1
    path = rng.choice(["quoted path-%d" % seed, "café-%d" % seed,
                       "nested/leaf-%d" % seed])
    quoted_path = json.dumps(path, ensure_ascii=False).encode("utf-8")
    payload = ("random-inline-%d-%d-%s\n" % (seed, index,
              "x" * rng.randrange(1, 14))).encode()
    parent = (b"refs/heads/master^0" if index == 0 else
              (":" + str(last_mark)).encode())
    record = (b"commit refs/heads/random-import\n"
              + b"mark :%d\n" % mark
              + b"committer Fast Import <import@example.com> %d +0000\n" % (1700003100 + index)
              + b"data %d\n" % len(("random-%d-%d" % (seed, index)).encode())
              + ("random-%d-%d" % (seed, index)).encode() + b"\n"
              + b"from " + parent + b"\n")
    if index == 0:
        record += (b"M 100644 :%d " % first_mark) + quoted_path + b"\n"
    else:
        source_path = json.dumps(previous_path, ensure_ascii=False).encode("utf-8")
        record += b"ls :" + str(last_mark).encode() + b" " + source_path + b"\n"
        record += (b"C " + source_path + b" copied-" + str(index).encode() + b"\n"
                   + b"R " + source_path + b" renamed-" + str(index).encode() + b"\n"
                   + b"D renamed-" + str(index).encode() + b"\n")
        record += (b"M 100644 inline " + quoted_path + b"\n"
                   + b"data %d\n" % len(payload) + payload + b"\n")
    record += b"ls " + quoted_path + b"\n"
    random_stream += record + (b"checkpoint\n" if index == 0 else b"") + b"\n"
    previous_path = path
    last_mark = mark
random_stream += (b"reset refs/heads/random-reset\nfrom :%d\n\n" % last_mark
                  + b"tag random-tag-%d\n" % seed
                  + b"from :%d\n" % last_mark
                  + b"tagger Fast Import <import@example.com> 1700003199 +0000\n"
                  + b"data 12\nrandom-tag!\n\n"
                  + b"cat-blob :%d\n" % first_mark
                  + b"alias\nmark :%d\nto :%d\n\nget-mark :%d\n"
                    % (last_mark + 1, last_mark, last_mark + 1))
stream = b"feature alias\n" + stream + random_stream
import_results = []
for folder, importer in (("git-copy", "git"), ("ngit-copy", ngit)):
    p = subprocess.run([importer, "fast-import", "--quiet", "--force"], cwd=folder,
                       env=os.environ.copy(), input=stream, capture_output=True, timeout=30)
    import_results.append((p.returncode, p.stdout, p.stderr))
if import_results[0] != import_results[1]:
    sys.stderr.write("seed=%d fast-import statuses=%d/%d stdout=%r/%r stderr=%r/%r\n" %
                     (seed, import_results[0][0], import_results[1][0],
                      import_results[0][1], import_results[1][1],
                      import_results[0][2], import_results[1][2]))
    sys.exit(1)
snapshots = []
for folder, inspector in (("git-copy", "git"), ("ngit-copy", ngit)):
    refs = call([inspector, "for-each-ref", "--format=%(refname) %(objectname)"], folder)
    objects = call([inspector, "cat-file", "--batch-all-objects", "--batch-check"], folder)
    if refs.returncode or objects.returncode:
        sys.stderr.write("seed=%d fast-import snapshot failed: %r/%r\n" %
                         (seed, refs.stderr, objects.stderr))
        sys.exit(1)
    snapshots.append((refs.stdout, objects.stdout))
if snapshots[0] != snapshots[1]:
    sys.stderr.write("seed=%d fast-import repository differs\n"
                     "refs=%r/%r\nobjects=%d/%d\nobjects-tail=%r/%r\n" %
                     (seed, snapshots[0][0], snapshots[1][0],
                      len(snapshots[0][1]), len(snapshots[1][1]),
                      snapshots[0][1][-500:], snapshots[1][1][-500:]))
    sys.exit(1)
PY
result=$?
if test "$result" -ne 0 && test "${KEEP_ARG-0}" = 1; then
  printf 'kept=%s\n' "$test_dir" >&2
else
  rm -rf "$test_dir"
fi
exit "$result"'''
    env = dict(ENV, NGIT_ARG=os.path.abspath(ngit), SEED_ARG=str(seed),
               KEEP_ARG="1" if keep else "0")
    p = subprocess.run(["sh", "-c", script], env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=60)
    return p


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    seed_list = seeds_arg(args.seeds)
    if not seed_list:
        seed_list = [random.SystemRandom().randrange(1, 2**31)]
    start = time.monotonic()
    case = 0
    while True:
        seed = seed_list[case % len(seed_list)] + case
        result = one_case(args.ngit, seed, args.keep)
        if result.returncode:
            sys.stderr.write("fast-random: seed %d case %d failed\n" % (seed, case + 1))
            sys.stderr.buffer.write(result.stderr[:1500])
            return 1
        case += 1
        if args.seconds <= 0 or time.monotonic() - start >= args.seconds:
            break
    if case == 0:
        print("fast-random: 0 cases", file=sys.stderr)
        return 1
    print("fast-random: %d cases" % case)
    return 0


if __name__ == "__main__":
    sys.exit(main())
