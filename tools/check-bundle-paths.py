#!/usr/bin/env python3
"""Reject known build paths anywhere in a staged bundle, including binaries."""
import os
from pathlib import Path
import re
import sys

stage = Path(sys.argv[1])
prefixes = {os.fsencode(os.path.realpath(path)) for path in sys.argv[2:] if path}
prefixes -= {b"/", b"/tmp", b"/var/tmp"}
# Catch the original build machine as well as the machine doing the packaging.
workspace = re.compile(rb"/(?:home/[^/\x00\s\"']+|root)/\.cache/tmp/(?:claude|codex)[-/]")
for file in sorted(stage.rglob("*")):
    if not file.is_file():
        continue
    data = file.read_bytes()
    if any(prefix in data for prefix in prefixes) or workspace.search(data):
        sys.exit(f"build-bundle: build-machine path in {file.relative_to(stage)}")
