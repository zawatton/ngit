"""Normalize run-dependent data in rebase differential tests."""

from datetime import datetime
import hashlib
import re
import subprocess


def rebase_normalizer(git, repo, env, start, end):
    """Canonicalize changing commit names while preserving their content and ancestry."""
    listing = subprocess.check_output(
        [git, "cat-file", "--batch-all-objects", "--batch-check=%(objecttype) %(objectname)"],
        cwd=repo, env=env)
    commits = [row.split()[1] for row in listing.splitlines() if row.startswith(b"commit ")]
    records = subprocess.check_output([git, "cat-file", "--batch"], input=b"\n".join(commits) + b"\n",
                                      cwd=repo, env=env) if commits else b""
    contents = {}
    cursor = 0
    for oid in commits:
        line = records.index(b"\n", cursor)
        size = int(records[cursor:line].split()[2])
        contents[oid] = records[line + 1:line + 1 + size]
        cursor = line + size + 2

    names = {}
    timestamp = re.compile(rb"(?<= )\d{10}(?= [+-]\d{4}$)")
    def identity(oid):
        if oid not in contents:
            return oid
        if oid not in names:
            header, sep, body = contents[oid].partition(b"\n\n")
            lines = []
            for line in header.split(b"\n"):
                if line.startswith(b"parent "):
                    line = b"parent " + identity(line[7:])
                elif line.startswith((b"author ", b"committer ")):
                    line = timestamp.sub(lambda m: b"NOW" if start <= int(m[0]) <= end else m[0], line)
                lines.append(line)
            normalized = b"\n".join(lines) + sep + body
            names[oid] = (hashlib.sha256(normalized).hexdigest().encode()[:len(oid)]
                          if normalized != contents[oid] else oid)
        return names[oid]

    # Require unambiguous prefixes even when only one of the colliding IDs changes.
    prefixes = {}
    for oid in commits:
        canonical = identity(oid)
        for length in range(7, len(oid) + 1):
            key = oid[:length]
            prefixes[key] = canonical[:length] if key not in prefixes else key

    raw_time = re.compile(rb"(?<![0-9A-Za-z])\d{10}(?![0-9A-Za-z])")
    display_time = re.compile(
        rb"[A-Z][a-z]{2} [A-Z][a-z]{2} +\d{1,2} \d\d:\d\d:\d\d \d{4} [+-]\d{4}")
    def display(match):
        date = datetime.strptime(match[0].decode(), "%a %b %d %H:%M:%S %Y %z")
        return b"NOW " + match[0][-5:] if start <= date.timestamp() <= end else match[0]

    ids = re.compile(rb"(?<![0-9a-f])[0-9a-f]{7,64}(?![0-9a-f])")
    def normalize(value):
        if isinstance(value, tuple):
            return tuple(map(normalize, value))
        if not isinstance(value, bytes):
            return value
        value = raw_time.sub(lambda m: b"NOW" if start <= int(m[0]) <= end else m[0], value)
        value = display_time.sub(display, value)
        return normalize_merge_file_labels(ids.sub(lambda m: prefixes.get(m[0], m[0]), value))
    return normalize

MERGE_FILE_LABEL = re.compile(
    rb"((?:<{7,}|\|{7,}|>{7,}) |error: Cannot merge binary files: )"
    rb"(\.merge_file_)([A-Za-z0-9]{6})(?![A-Za-z0-9])")


def normalize_merge_file_labels(text):
    """Replace generated suffixes, preserving the labels and their reuse."""
    suffixes = {}

    def canonical_label(match):
        index = suffixes.setdefault(match[3], len(suffixes) + 1)
        return match[1] + match[2] + str(index).encode()

    return MERGE_FILE_LABEL.sub(canonical_label, text)
