#!/usr/bin/env python3
"""Sixty differential cases from the fast-export/import command synopses."""
import difflib, os, re, shutil, subprocess, sys

NGIT, GIT = sys.argv[1:3]
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
           NGIT_NO_IMAGE="1")
ROOT = os.getcwd()

def run(args, cwd, data=None):
    return subprocess.run(args, cwd=cwd, env=ENV, input=data, capture_output=True, timeout=45)

def must(p):
    if p.returncode: raise RuntimeError(p.stderr.decode("utf-8", "replace"))

def comparable_stderr(data):
    # Git and ngit each include their process ID in this generated filename.
    # The size of a pack depends on the deltas that were found.
    data = re.sub(rb"(pack_mapped +=.*/) *[0-9]+", rb"\1 N", data)
    return re.sub(rb"fast_import_crash_[0-9]+", b"fast_import_crash_PID", data)

def snapshot(path):
    result = {}
    for base, dirs, files in os.walk(path):
        dirs[:] = [d for d in dirs if d != ".git"]
        for name in files:
            full = os.path.join(base, name)
            rel = os.path.relpath(full, path)
            result[rel] = open(full, "rb").read()
    return result

source = os.path.join(ROOT, "source")
os.mkdir(source)
must(run([GIT, "init", "-q", "-b", "main"], source))
os.mkdir(os.path.join(source, "d"))
open(os.path.join(source, "a"), "wb").write(b"one\n")
open(os.path.join(source, "d", "b"), "wb").write(b"nested\n")
must(run([GIT, "-C", source, "add", "-A"], ROOT))
must(run([GIT, "-C", source, "commit", "-qm", "first"], ROOT))
open(os.path.join(source, "a"), "wb").write(b"two\n")
must(run([GIT, "-C", source, "add", "-A"], ROOT))
must(run([GIT, "-C", source, "commit", "-qm", "second"], ROOT))
must(run([GIT, "-C", source, "tag", "light"], ROOT))
must(run([GIT, "-C", source, "-c", "user.name=A", "-c", "user.email=a@x",
          "tag", "-a", "annotated", "-m", "tag"], ROOT))
marks = run([GIT, "-C", source, "fast-export", "--all", "--export-marks=marks.in"], ROOT)
must(marks)
stream = marks.stdout
force_base_stream = (
    b"commit refs/heads/main\nmark :1\nauthor A <a@x> 1700000000 +0000\n"
    b"committer C <c@x> 1700000000 +0000\ndata 1\nA\n\ndone\n")
force_update_stream = (
    b"commit refs/heads/main\nmark :2\nauthor A <a@x> 1700000001 +0000\n"
    b"committer C <c@x> 1700000001 +0000\ndata 1\nB\n\ndone\n")
rfc_stream = (
    b"commit refs/heads/main\nmark :1\nauthor A <a@x> Mon, 01 Jan 2024 00:00:00 +0000\n"
    b"committer C <c@x> Mon, 01 Jan 2024 00:00:00 +0000\ndata 1\nx\n\ndone\n")

exports = [
    ("E01", []), ("E02", ["HEAD"]), ("E03", ["--all"]),
    ("E04", ["--all", "--no-data"]), ("E05", ["--all", "--data"]),
    ("E06", ["--all", "--full-tree"]), ("E07", ["--all", "--show-original-ids"]),
    ("E08", ["--all", "--mark-tags"]), ("E09", ["--all", "--use-done-feature"]),
    ("E10", ["--all", "--signed-tags=warn"]), ("E11", ["--all", "--signed-tags=strip"]),
    ("E12", ["--all", "--signed-tags=abort"]),
    ("E13", ["--all", "--tag-of-filtered-object=drop"]),
    ("E14", ["--all", "--tag-of-filtered-object=rewrite"]),
    ("E15", ["--all", "--tag-of-filtered-object=abort"]),
    ("E16", ["--all", "--reencode=yes"]), ("E17", ["--all", "--reencode=no"]),
    ("E18", ["--all", "--export-marks=marks.out"]),
    ("E19", ["--all", "--import-marks=marks.in"]),
    ("E20", ["--all", "--import-marks-if-exists=absent"]),
    ("E21", ["--all", "--refspec=refs/heads/main:refs/heads/copy"]),
    ("E22", ["--all", "--anonymize"]),
    ("E23", ["--all", "--anonymize", "--anonymize-map=a:renamed"]),
    ("E24", ["--all", "--progress=1"]), ("E25", ["--all", "--no-progress"]),
    ("E26", ["--reference-excluded-parents", "HEAD^..HEAD"]),
    ("E27", ["--all", "--", "a"]), ("E28", ["--all", "--", "d/b"]),
    ("E29", ["HEAD^..HEAD"]), ("E30", ["--all", "--no-anonymize"]),
    ("E31", ["--all", "--no-show-original-ids"]), ("E32", ["--all", "--no-mark-tags"]),
    ("E33", ["--all", "--no-signed-tags"]),
    ("E34", ["--all", "--no-tag-of-filtered-object"]),
    ("E35", ["--all", "--fake-missing-tagger"]),
    ("E36", ["--all", "--show-original-i"]), ("E37", ["--all", "--no-r"]),
    ("E38", ["--all", "--bogus"]), ("E39", ["--export-marks"]),
    ("E40", ["--all", "--refspec"]),
]

imports = [
    ("I01", [], stream), ("I02", ["--quiet"], stream),
    ("I03", ["--quiet", "--force"], stream), ("I04", ["--stats"], stream),
    ("I05", ["--quiet", "--max-pack-size=1m"], stream),
    ("I06", ["--quiet", "--big-file-threshold=10"], stream),
    ("I07", ["--quiet", "--depth=10"], stream),
    ("I08", ["--quiet", "--active-branches=4"], stream),
    ("I09", ["--quiet", "--date-format=raw"], stream),
    ("I10", ["--quiet", "--export-marks=marks.out"], stream),
    ("I11", ["--quiet", "--import-marks=marks.in"], stream),
    ("I12", ["--quiet", "--export-pack-edges=edges"], stream),
    ("I13", ["--quiet", "--allow-unsafe-features"], b"feature done\ndone\n"),
    ("I15", ["--quiet"], b""), ("I16", ["--bogus"], stream),
    ("I18", ["--max-pack-size"], stream), ("I19", ["--export-marks"], stream),
    ("I20", ["--import-marks=absent"], stream),
    ("I21", ["--export-marks=missing/out"], stream),
    ("I22", ["--quiet"], stream + b"get-mark :1\n"),
    ("I23", ["--quiet"], b"feature alias\n" + stream + b"alias :900 :1\nget-mark :900\n"),
    ("I24", ["--quiet"], b"\n"), ("I25", ["--quiet"], b"unknown-record\n"),
    ("I26", ["--quiet"], force_update_stream),
    ("I27", ["--quiet", "--force"], force_update_stream),
    ("I28", ["--quiet", "--import-marks-if-exists=absent"], stream),
    ("I29", ["--quiet", "--date-format=rfc2822"], rfc_stream),
    ("I30", ["--quiet", "--import-marks"], stream),
    ("I31", ["--quiet", "--export-pack-edges"], stream),
    ("I32", ["extra"], stream),
    ("I33", ["--quiet"],
     b"commit refs/heads/checkpoint\nmark :1\ncommitter A <a@x> 1 +0000\n"
     b"data 1\nx\n\ncheckpoint\nunknown-record\n"),
    ("I34", ["--quiet"],
     b"blob\nmark :10\ndata 1\nx\n"
     b"commit refs/heads/main\nmark :1\ncommitter A <a@x> 1 +0000\n"
     b"data 1\nb\nM 100644 :10 \"sp ace\"\n"
     b"commit refs/heads/main\nmark :2\ncommitter A <a@x> 2 +0000\n"
     b"data 1\nc\nfrom :1\nls :1 \"sp ace\"\nM 100644 :10 g\nls \"g\"\n"),
    ("I35", ["--quiet", "--cat-blob-fd"], stream),
]

failures = []
details = []
only = os.environ.get("NGIT_MANUAL_ONLY")
def explain(name, gp, np, gsnap=None, nsnap=None):
    parts = []
    if gp.returncode != np.returncode: parts.append("status %s/%s" % (gp.returncode, np.returncode))
    if gp.stdout != np.stdout: parts.append("stdout %r/%r" % (gp.stdout[:100], np.stdout[:100]))
    if gp.stderr != np.stderr:
        lines = list(difflib.unified_diff(
            gp.stderr.decode("utf-8", "replace").splitlines(),
            np.stderr.decode("utf-8", "replace").splitlines(),
            fromfile="git stderr", tofile="ngit stderr", n=0))
        parts.append("stderr " + " | ".join(lines[:12]))
    if gsnap is not None and gsnap != nsnap:
        keys = sorted(set(gsnap) | set(nsnap))
        key = next(k for k in keys if gsnap.get(k) != nsnap.get(k))
        parts.append("file %s %r/%r" % (key, gsnap.get(key, b"")[:60], nsnap.get(key, b"")[:60]))
    details.append(name + ": " + "; ".join(parts))
for name, args in exports:
    if only and name != only: continue
    g, n = os.path.join(ROOT, "g"+name), os.path.join(ROOT, "n"+name)
    shutil.copytree(source, g); shutil.copytree(source, n)
    gp = run([GIT, "-C", g, "fast-export"]+args, g)
    np = run([NGIT, "-C", n, "fast-export"]+args, n)
    gsnap, nsnap = snapshot(g), snapshot(n)
    if ((gp.returncode, gp.stdout, comparable_stderr(gp.stderr), gsnap) !=
        (np.returncode, np.stdout, comparable_stderr(np.stderr), nsnap)):
        failures.append(name)
        explain(name, gp, np, gsnap, nsnap)
        if name == "E19":
            diff = difflib.unified_diff(gp.stdout.decode("utf-8", "replace").splitlines(True),
                                        np.stdout.decode("utf-8", "replace").splitlines(True))
            print("".join(diff)[:700])
        if name in ("E22", "E23", "E24", "E25"):
            diff = difflib.unified_diff(gp.stdout.decode("utf-8", "replace").splitlines(True),
                                        np.stdout.decode("utf-8", "replace").splitlines(True))
            print("".join(diff)[:700])
            if name == "E24": print("git tail %r\nngit tail %r" % (gp.stdout[-250:], np.stdout[-250:]))
        if name == "E18":
            print("  git marks " + repr(gsnap.get("marks.out")))
            print("  ngit marks " + repr(nsnap.get("marks.out")))

empty = os.path.join(ROOT, "empty")
os.mkdir(empty); must(run([GIT, "init", "-q"], empty))
for name, args, data in imports:
    if only and name != only: continue
    g, n = os.path.join(ROOT, "gi"+name), os.path.join(ROOT, "ni"+name)
    template = source if name == "I11" else empty
    shutil.copytree(template, g); shutil.copytree(template, n)
    if name in ("I26", "I27"):
        must(run([GIT, "-C", g, "fast-import", "--quiet"], g, force_base_stream))
        must(run([NGIT, "-C", n, "fast-import", "--quiet"], n, force_base_stream))
    gp = run([GIT, "-C", g, "fast-import"]+args, g, data)
    np = run([NGIT, "-C", n, "fast-import"]+args, n, data)
    gs = run([GIT, "-C", g, "show-ref"], g)
    ns = run([GIT, "-C", n, "show-ref"], n)
    gsnap, nsnap = snapshot(g), snapshot(n)
    if ((gp.returncode, gp.stdout, comparable_stderr(gp.stderr),
         gs.returncode, gs.stdout, comparable_stderr(gs.stderr), gsnap) !=
        (np.returncode, np.stdout, comparable_stderr(np.stderr),
         ns.returncode, ns.stdout, comparable_stderr(ns.stderr), nsnap)):
        failures.append(name)
        explain(name, gp, np, gsnap, nsnap)
        if name == "I11":
            print("  git refs %r; ngit refs %r" % (gs.stdout, ns.stdout))

print("fast-manual-cases: %d cases, %d differences" % (len(exports)+len(imports), len(failures)))
for name in failures: print("DIFF " + name)
for line in details: print("  " + line)
sys.exit(bool(failures))
