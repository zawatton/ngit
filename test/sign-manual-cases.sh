#!/bin/sh
script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd) || exit 1
ngit_path=$1
case "$ngit_path" in
    /*) ;;
    *) ngit_path=$(CDPATH= cd -- "$(dirname -- "$ngit_path")" && pwd)/$(basename -- "$ngit_path") || exit 1 ;;
esac
shift
cd "$(mktemp -d)" || exit 1
exec python3 "$script_dir/sign-manual-cases.py" "$ngit_path" "$@"
