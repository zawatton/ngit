#!/bin/sh
set -eu
ulimit -v 8388608
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
if [ "${1:-}" != --restricted ]; then
    exec taskset -c 4-7,20-23 sh "$0" --restricted "$@"
fi
shift
export PYTHONDONTWRITEBYTECODE=1
sh "$root/tools/build-elc.sh"
exec python3 "$root/test/http-transport.py" "$@"
