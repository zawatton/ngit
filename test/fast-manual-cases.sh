#!/bin/sh
set -eu
ngit=$1
gitbin=${2:-/tmp/git-ref/bin/git}
script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$(mktemp -d)" || exit 1
python3 "$script_dir/fast-manual-cases.py" "$ngit" "$gitbin"
