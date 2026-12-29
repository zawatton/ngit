#!/bin/sh
set -eu
cd "$(mktemp -d)" || exit 1
exec python3 /tmp/ngit/test/packs-manual-cases.py /tmp/ngit/bin/ngit
