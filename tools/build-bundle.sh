#!/bin/sh
# Build a relocatable Linux x86-64 release from the current source tree.
set -eu
export LC_ALL=C TZ=UTC0
umask 022
ulimit -v 8388608

ngit_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
ngit_fail() { printf 'build-bundle: %s\n' "$1" >&2; exit 1; }
[ "$#" -le 1 ] || ngit_fail 'usage: tools/build-bundle.sh [OUTDIR]'
ngit_out=${1:-"$ngit_root/target/bundle"}
ngit_runtime=$(command -v "${NGIT_NELISP:-nelisp}") || ngit_fail 'set NGIT_NELISP'
ngit_runtime=$(readlink -f -- "$ngit_runtime")
ngit_nelisp_root=$(CDPATH= cd -- "${NGIT_NELISP_ROOT:-$ngit_root/../nelisp}" && pwd -P)
ngit_compiler=$(CDPATH= cd -- "${NGIT_NELISP_COMPILER_ROOT:-$ngit_nelisp_root}" && pwd -P)
ngit_emacs=${EMACS:-emacs}
[ -r "$ngit_compiler/lisp/nelisp-aot-compiler.el" ] || ngit_fail 'set NGIT_NELISP_COMPILER_ROOT'
ngit_version=$(sed -n 's/^(defconst ngit-version-string "\([0-9.]*\)"$/\1/p' "$ngit_root/lisp/ngit-version.el")
[ -n "$ngit_version" ] || ngit_fail 'missing ngit version'
ngit_name=ngit-$ngit_version-linux-x86_64
ngit_revision=$(git -C "$ngit_root" rev-parse HEAD)
ngit_runtime_revision=$(python3 - "$ngit_runtime" "$ngit_nelisp_root" <<'PY'
import hashlib
import json
import re
import subprocess
import sys
from pathlib import Path

binary, root = map(Path, sys.argv[1:])
metadata = Path(str(binary) + ".version.json")
if metadata.is_file():
    data = json.loads(metadata.read_text())
    if hashlib.sha256(binary.read_bytes()).hexdigest() != data["binary_sha256"]:
        sys.exit("build-bundle: NeLisp binary differs from version metadata")
    revision = data["source_revision"]
else:
    revision = subprocess.check_output(
        ["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
if not re.fullmatch(r"[0-9a-f]{40}", revision):
    sys.exit("build-bundle: invalid NeLisp source revision")
print(revision)
PY
)

mkdir -p -- "$ngit_out"
ngit_out=$(CDPATH= cd -- "$ngit_out" && pwd -P)
ngit_work=$(mktemp -d "$ngit_out/.ngit-bundle.XXXXXXXX")
trap 'rm -rf -- "$ngit_work"' EXIT
trap 'exit 1' HUP INT TERM
ngit_stage=$ngit_work/$ngit_name
ngit_ffi=$ngit_stage/packages/nl-ffi/src
mkdir -p -- "$ngit_stage/bin" "$ngit_stage/lisp" "$ngit_stage/runtime" "$ngit_stage/tools" "$ngit_ffi"
cp -- "$ngit_root/bin/ngit" "$ngit_stage/bin/"
cp -- "$ngit_root/lisp/"*.el "$ngit_stage/lisp/"
cp -- "$ngit_nelisp_root/packages/nl-ffi/src/"*.el "$ngit_ffi/"
cp -- "$ngit_root/tools/startup-image.sh" "$ngit_root/tools/startup-image.el" "$ngit_stage/tools/"
cp -- "$ngit_root/tools/startup-manifest.el" "$ngit_stage/tools/"
cp -- "$ngit_root/tools/bundle-README" "$ngit_stage/README"
if [ -f "$ngit_nelisp_root/LICENSE" ]; then
    cp -- "$ngit_nelisp_root/LICENSE" "$ngit_stage/LICENSE.NeLisp"
else
    git -C "$ngit_compiler" show "$ngit_runtime_revision:LICENSE" >"$ngit_stage/LICENSE.NeLisp"
fi
python3 "$ngit_root/tools/bundle-elf.py" "$ngit_runtime" "$ngit_stage/runtime/nelisp"

# The Lisp compiler writes plain byte code, without build-directory headers.
set --
for ngit_file in "$ngit_stage/lisp/"*.el; do
    case ${ngit_file##*/} in
        ngit-main.el|ngit-profile.el|ngit-transport-kernel-source.el|ngit-codec-*-source.el|ngit-client-source.el) ;;
        *) set -- "$@" "$ngit_file" ;;
    esac
done
"$ngit_emacs" --batch -Q -L "$ngit_stage/lisp" -l "$ngit_root/tools/compile.el" "$ngit_stage/lisp" "$@"
"$ngit_emacs" --batch -Q -l "$ngit_root/tools/compile.el" --bundle-ffi "$ngit_ffi" "$ngit_ffi"
for ngit_dir in "$ngit_stage/lisp" "$ngit_ffi"; do
    (cd "$ngit_dir" && sha256sum -- *.el | sed 's/  / /') >"$ngit_dir/.bundle-elc"
done
"$ngit_emacs" --batch -Q --eval '(setq max-lisp-eval-depth 20000 load-prefer-newer t)' \
    -L "$ngit_stage/lisp" -L "$ngit_compiler/lisp" -L "$ngit_compiler/src" \
    -l "$ngit_root/tools/compile-native-codecs.el" "$ngit_stage/runtime/nelisp" --bundle
NGIT_NELISP_COMPILER_ROOT=$ngit_compiler EMACS=$ngit_emacs sh "$ngit_root/tools/build-ngit-client.sh" "$ngit_stage/bin/ngit-client"
[ -x "$ngit_stage/bin/ngit-client" ] || ngit_fail 'ngit client build failed'

find "$ngit_stage" -type d -exec chmod 755 {} +
find "$ngit_stage" -type f -exec chmod 644 {} +
chmod 755 "$ngit_stage/bin/ngit" "$ngit_stage/bin/ngit-client" "$ngit_stage/runtime/nelisp"

# Read every file as bytes, including the runtime heap and native kernels.
python3 "$ngit_root/tools/check-bundle-paths.py" "$ngit_stage" \
    "$ngit_root" "$ngit_nelisp_root" "$ngit_compiler" "$ngit_work" "$ngit_runtime" "${TMPDIR:-}"
(
    cd "$ngit_stage"
    printf '# ngit source revision %s\n# NeLisp source revision %s\n' "$ngit_revision" "$ngit_runtime_revision"
    printf '# Original NeLisp executable SHA-256 %s\n' "$(sha256sum -- "$ngit_runtime" | cut -d' ' -f1)"
    find . -type f ! -path './MANIFEST' -print0 | sort -z | xargs -0 sha256sum --
) >"$ngit_stage/MANIFEST"
env -i PATH=/usr/bin:/bin "$ngit_stage/bin/ngit" --version >"$ngit_work/version" 2>"$ngit_work/runtime.err"
[ ! -s "$ngit_work/runtime.err" ] || { cat "$ngit_work/runtime.err" >&2; exit 1; }
[ "$(cat "$ngit_work/version")" = "git version $ngit_version" ] || ngit_fail 'bad runtime version probe'
tar --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner --format=gnu \
    -cf "$ngit_work/$ngit_name.tar" -C "$ngit_work" "$ngit_name"
gzip -n -6 <"$ngit_work/$ngit_name.tar" >"$ngit_work/$ngit_name.tar.gz"
(cd "$ngit_work" && sha256sum "$ngit_name.tar.gz") >"$ngit_work/$ngit_name.tar.gz.sha256"
mv -f -- "$ngit_work/$ngit_name.tar.gz" "$ngit_work/$ngit_name.tar.gz.sha256" "$ngit_out/"
printf 'Bundle: %s bytes unpacked, %s bytes compressed\n' \
    "$(find "$ngit_stage" -type f -printf '%s\n' | awk '{n+=$1} END {printf "%.0f", n}')" \
    "$(stat -c %s -- "$ngit_out/$ngit_name.tar.gz")"
printf '%s\n' "$ngit_out/$ngit_name.tar.gz"
