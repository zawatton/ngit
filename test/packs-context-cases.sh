#!/bin/sh
. /tmp/nelisp-cloud/env
. /tmp/ngit/env.sh
export TMPDIR=/tmp
cd "$(mktemp -d)" || exit 1
python3 /tmp/ngit/test/packs-context-cases.py
