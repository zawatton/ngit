#!/bin/sh
# Byte-compile lisp/*.el with the host Emacs into lisp/*.elc, then mark the
# set fresh with lisp/.elc-stamp.  ngit-main.el uses the byte code only
# while the stamp is newer than every source file; without Emacs, ngit
# keeps running from source.  Any changed source rebuilds every module,
# since a macro change in one file affects the byte code of others.
here=$(CDPATH= cd "$(dirname "$0")/.." && pwd) || exit 1
lisp=$here/lisp
emacs=${EMACS:-emacs}
stamp=$lisp/.elc-stamp

compiler=${NGIT_NELISP_COMPILER_ROOT:-${NGIT_NELISP_ROOT:-$here/../nelisp}}
if [ -f "$compiler/lisp/nelisp-aot-compiler.el" ]; then
  NGIT_NELISP_COMPILER_ROOT=$compiler sh "$here/tools/build-ngit-client.sh" ||
    echo "build-elc: optional ngit client build failed; ngit runs without it" >&2
  # The native diff and delta kernels, again only when a source or NeLisp
  # changed.
  codecs=${NGIT_NATIVE_CODEC_CACHE_DIR:-$here/target/native-codecs}
  nelisp=$(command -v "${NGIT_NELISP:-nelisp}")
  key=$(stat -L -c '%n %s %Y' "$nelisp" "$lisp/ngit-codec-xdiff-source.el" \
    "$lisp/ngit-transport-kernel-source.el" 2>/dev/null)
  if [ -n "$nelisp" ] && command -v "$emacs" >/dev/null 2>&1 &&
     [ "$key" != "$(cat "$codecs/.xdiff-key" 2>/dev/null)" ]; then
    if NGIT_NELISP_COMPILER_ROOT=$compiler sh "$here/tools/build-native-codecs.sh" xdiff delta >/dev/null; then
      printf '%s\n' "$key" >"$codecs/.xdiff-key"
    else
      echo "build-elc: optional diff/delta kernel build failed; they run in Lisp" >&2
    fi
  fi
fi

fresh() {
  [ -f "$stamp" ] && [ -z "$(find "$lisp" -maxdepth 1 -name '*.el' \( -newer "$stamp" -o -cnewer "$stamp" \))" ]
}

# nl-ffi's two sources, compiled into lisp/nl-ffi-cache/ under names that
# carry their size and modification time (see tools/compile.el), so a
# NeLisp update recompiles them while ngit's own byte code stays fresh.
ffi=${NGIT_NELISP_ROOT:-$here/../nelisp}/packages/nl-ffi/src
ffi_fresh() {
  [ -f "$ffi/nl-ffi.el" ] || return 0
  for name in nl-ffi-memory nl-ffi; do
    key=$(stat -c %s-%Y "$ffi/$name.el" 2>/dev/null) || return 0
    [ -f "$lisp/nl-ffi-cache/$name-$key.elc" ] || return 1
  done
}

fresh && ffi_fresh && exit 0
command -v "$emacs" >/dev/null 2>&1 || {
  echo "build-elc: $emacs not found; ngit runs from source" >&2
  exit 0
}
# Concurrent test runs share the tree; one builds while the others wait.
lock=$lisp/.elc-lock
until mkdir "$lock" 2>/dev/null; do sleep 1; done
tmp=$(mktemp -d) || { rmdir "$lock"; exit 1; }
trap 'rm -rf -- "${tmp:?}"; rmdir "$lock"' EXIT
if ! ffi_fresh; then
  mkdir "$tmp/nl-ffi-cache"
  if "$emacs" --batch -Q -l "$here/tools/compile.el" --nl-ffi "$tmp/nl-ffi-cache" "$ffi" \
       >"$tmp/ffi-log" 2>&1; then
    rm -rf -- "${lisp:?}/nl-ffi-cache"
    mv "$tmp/nl-ffi-cache" "$lisp/"
  else
    echo "build-elc: nl-ffi compilation failed; it loads from source" >&2
  fi
fi
fresh && exit 0

# The stamp takes the time the build started, so an edit made during the
# build still counts as newer.
touch "$tmp/stamp"
# Sources that must stay source: the entry point and profiler are loaded
# by path, and the kernel source is read as text for native compilation.
set --
for f in "$lisp"/*.el; do
  case ${f##*/} in
    ngit-main.el|ngit-profile.el|ngit-transport-kernel-source.el|ngit-codec-*-source.el|ngit-client-source.el) ;;
    *) set -- "$@" "$f" ;;
  esac
done
if ! "$emacs" --batch -Q -L "$lisp" -l "$here/tools/compile.el" "$tmp" "$@" \
     >"$tmp/log" 2>&1; then
  grep -E 'Error|FAILED' "$tmp/log" >&2
  echo "build-elc: compilation failed; ngit runs from source" >&2
  exit 1
fi
mv "$tmp"/*.elc "$lisp"/
mv "$tmp/stamp" "$stamp"
