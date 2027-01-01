#!/bin/sh
# Usage: make-nl-deflate-code.sh
# Write packages/nl-deflate/src/nl-deflate-code.el from the kernels that
# tools/build-native-codecs.sh compiles out of lisp/ngit-codec-*-source.el.
# The environment is that of build-native-codecs.sh.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
cache=$(mktemp -d)
trap 'rm -rf -- "$cache"' EXIT
NGIT_NATIVE_CODEC_CACHE_DIR=$cache sh "$root/tools/build-native-codecs.sh" checksum inflate deflate
"${EMACS:-emacs}" --batch -Q -l "$root/tools/make-nl-code.el" "$root" "$cache" \
  nl-deflate "" checksum inflate deflate
