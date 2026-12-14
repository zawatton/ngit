#!/bin/sh
# Differential apply-option coverage against the installed Git (2.47.3 baseline).
# Use a TMPDIR outside any repository; every fixture is created beneath it.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
: "${TMPDIR:?set TMPDIR to an external temporary directory}"
ulimit -v 8388608
sh "$root/tools/build-elc.sh" >/dev/null
exec python3 "$root/test/apply-options.py"
