#!/bin/sh
. /tmp/nelisp-cloud/env
. /tmp/ngit/env.sh
export TMPDIR=/tmp
set -eu
cd "$(mktemp -d)" || exit 1
python3 /tmp/ngit/test/packs-manual-cases.py
