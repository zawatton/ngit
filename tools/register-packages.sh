#!/bin/sh
# Usage: register-packages.sh REGISTRY [NAME...]
# Put packages/nl-* into the nelix registry folder REGISTRY, normally
# ~/.local/share/nelix/registry.  Nothing is published.
# The sources live in lisp/; packages/NAME/src holds links to them, which
# nelix-pack of nelisp-office (NELIX_PACK) follows.
set -eu
[ $# -ge 1 ] || { echo "usage: register-packages.sh REGISTRY [NAME...]" >&2; exit 2; }
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
pack=${NELIX_PACK:-$root/../nelisp-office/tools/nelix-pack}
[ -f "$pack" ] || { echo "no nelix-pack at $pack; set NELIX_PACK" >&2; exit 1; }
registry=$1
shift
if [ $# -eq 0 ]; then
  for d in "$root"/packages/*/; do set -- "$@" "$(basename "$d")"; done
fi
n=$#
while [ "$n" -gt 0 ]; do
  name=$1
  shift
  set -- "$@" "$root/packages/$name"
  n=$((n - 1))
done
exec sh "$pack" "$registry" "$@"
