#!/bin/sh
# Usage: make-nl-xdiff-code.sh
# Write packages/nl-xdiff/src/nl-xdiff-code.el from the kernel that
# tools/build-native-codecs.sh compiles out of lisp/ngit-codec-xdiff-source.el.
# The environment is that of build-native-codecs.sh.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
cache=$(mktemp -d)
trap 'rm -rf -- "$cache"' EXIT
NGIT_NATIVE_CODEC_CACHE_DIR=$cache sh "$root/tools/build-native-codecs.sh" xdiff
"${EMACS:-emacs}" --batch -Q -l "$root/tools/make-nl-code.el" "$root" "$cache" \
  nl-xdiff ngit xdiff
