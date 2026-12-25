# Sourced by bin/ngit. Linux stat supplies identity and nanosecond change time.
ngit_image_key() {
  LC_ALL=C TZ=UTC0 QUOTING_STYLE=shell-escape-always
  export LC_ALL TZ QUOTING_STYLE
  cd "$ngit_here" || return
  printf '%s\n' "$ngit_here $ngit_ffi"
  ngit_format='%d %i %s %y %z %N\n'
  set -- "$ngit_runtime_file" "$ngit_here/tools/startup-image.el" "$ngit_here/tools/startup-image.sh" "$ngit_here/bin/ngit"
  for ngit_file in "$ngit_runtime_file".cold "$ngit_runtime_file".cold.digest "$ngit_runtime_file".native-startup.el; do
    if [ -e "$ngit_file" ] || [ -L "$ngit_file" ]; then set -- "$@" "$ngit_file"; fi
  done
  stat -L --printf="$ngit_format" -- "$@" || return
  find lisp "$ngit_ffi" -maxdepth 2 \( -name '*.el' -o -name '*.elc' -o -name '.elc-stamp' -o -name '.bundle-elc' \) \
    -exec stat -L --printf="$ngit_format" -- {} +
}

ngit_cache_directory() {
  [ -d "$1" ] || (umask 077; mkdir -p -- "$1") || return
  [ ! -L "$1" ] && [ -w "$1" ]
}

ngit_open_cache() {
  ngit_cache_directory "$1" || return
  { command exec 7<"$1"; } 2>/dev/null || return
  if ! ngit_cache_owner "/proc/$$/fd/7"; then
    exec 7<&-
    return 1
  fi
}

ngit_cache_owner() {
  ngit_ownership=$(stat -Lc '%u %a' -- "/proc/$$" "$1") || return
  ngit_uid=${ngit_ownership%% *}
  [ "${ngit_ownership##*
}" = "$ngit_uid 700" ]
}

ngit_manifest_probe() {
  if [ -e "$1" ] || [ -L "$1" ]; then
    printf 'F%s\0' "$1"
  else
    printf 'A%s\0' "$1"
  fi
}

ngit_manifest_inputs() {
  printf 'T%s\0R%s\0I%s\0' "$ngit_here" "$ngit_runtime_file" "$ngit_image"
  printf 'F%s\0' "$ngit_here/tools/startup-image.el" "$ngit_here/tools/startup-image.sh" "$ngit_here/bin/ngit"
  ngit_manifest_probe "$ngit_here/runtime/nelisp"
  ngit_manifest_probe "$ngit_here/packages/nl-ffi/src/nl-ffi.el"
  for ngit_file in "$ngit_runtime_file".cold "$ngit_runtime_file".cold.digest "$ngit_runtime_file".native-startup.el; do
    ngit_manifest_probe "$ngit_file"
  done
  # Depth-two directories are visited but their entries are not searched.
  find "$ngit_here/lisp" "$ngit_ffi" -maxdepth 2 \
    \( -name '*.el' -o -name '*.elc' -o -name '.elc-stamp' -o -name '.bundle-elc' \) -printf 'F%p\0' , \
    -type d -printf '%d%p\0'
}

ngit_publish_manifest() (
  umask 077
  [ ! -L "$ngit_here/lisp" ] && [ ! -L "$ngit_ffi" ] || exit 1
  ngit_inputs=$ngit_cache/manifest-inputs
  ngit_output=$ngit_cache/pending.manifest
  trap 'rm -f -- "$ngit_inputs" "$ngit_output"' EXIT
  rm -f -- "$ngit_inputs" "$ngit_output" || exit 1
  ngit_manifest_inputs >"$ngit_inputs" || exit 1
  ngit_manifest_runtime=-
  ngit_manifest_root=-
  [ -z "${NGIT_NELISP+x}" ] || ngit_manifest_runtime=+$NGIT_NELISP
  [ -z "${NGIT_NELISP_ROOT+x}" ] || ngit_manifest_root=+$NGIT_NELISP_ROOT
  env -i PATH=/usr/bin:/bin \
    NGIT_MANIFEST_INPUTS="$ngit_inputs" NGIT_MANIFEST_OUTPUT="$ngit_output" \
    NGIT_MANIFEST_RUNTIME="$ngit_manifest_runtime" NGIT_MANIFEST_ROOT="$ngit_manifest_root" \
    NGIT_MANIFEST_LOOKUP="$ngit_runtime_candidate" NGIT_MANIFEST_BINARY="$ngit_runtime_file" \
    "$ngit_runtime_file" --cold-load-from "$ngit_image" --load "$ngit_here/tools/startup-manifest.el" || exit 1
  [ "$(ngit_image_key)" = "$ngit_key" ] || exit 1
  ngit_id=$(TZ=UTC0 LC_ALL=C stat -Lc '%d %i %s %y %z' -- "$ngit_image") || exit 1
  [ "$(cat -- "$ngit_image.key")" = "$ngit_id
$ngit_key" ] || exit 1
  mv -fT -- "$ngit_output" "$ngit_image.manifest"
)

ngit_run_builder() {
  timeout --foreground 60 env -i PATH=/usr/bin:/bin NGIT_IMAGE_OUT=/proc/self/fd/7/pending \
    NGIT_IMAGE_LISP="$ngit_here/lisp" NGIT_NELISP_ROOT="$ngit_nelisp_root" "$@" \
    "$ngit_runtime_file" --load "$ngit_here/tools/startup-image.el"
}

ngit_build_image() (
  umask 077
  # flock releases the lock even when the builder is killed.
  flock -n 8 || exit 2
  # A wrapper can choose a different executable in the builder's environment.
  [ "$(head -c 4 -- "$ngit_runtime_file")" = "$(printf '\177ELF')" ] || exit 1
  # Another launcher may have published while this one checked the cache.
  if [ -f "$ngit_image" ] && [ -f "$ngit_image.key" ]; then
    ngit_id=$(TZ=UTC0 LC_ALL=C stat -Lc '%d %i %s %y %z' -- "$ngit_image") || exit 1
    if [ "$(cat -- "$ngit_image.key")" = "$ngit_id
$ngit_key" ]; then
      ngit_publish_manifest || :
      exit 0
    fi
  fi
  ngit_pending=$ngit_cache/pending
  ngit_warm=$(readlink -f -- "$ngit_cache") && ngit_warm=$ngit_warm/pending.d || exit 1
  trap 'rm -f -- "$ngit_pending" "$ngit_pending.key"; rm -rf -- "$ngit_warm"' EXIT
  rm -f -- "$ngit_pending" "$ngit_pending.key" || exit 1
  rm -rf -- "$ngit_warm" && mkdir -- "$ngit_warm" || exit 1
  cd / || exit 1
  # The warm-up only saves time, so an image without it is the second choice.
  ngit_run_builder NGIT_IMAGE_WARM="$ngit_warm" || {
    rm -f -- "$ngit_pending"
    ngit_run_builder
  } || exit 1
  [ -s "$ngit_pending" ] && [ "$(ngit_image_key)" = "$ngit_key" ] || exit 1
  env -i PATH=/usr/bin:/bin "$ngit_runtime_file" --cold-load-from "$ngit_pending" \
    --eval '(kill-emacs (if (fboundp (quote ngit-main--from-image)) 0 1))' || exit 1
  mv -fT -- "$ngit_pending" "$ngit_image" || exit 1
  ngit_id=$(TZ=UTC0 LC_ALL=C stat -Lc '%d %i %s %y %z' -- "$ngit_image") || exit 1
  printf '%s\n%s\n' "$ngit_id" "$ngit_key" >"$ngit_pending.key" &&
    mv -fT -- "$ngit_pending.key" "$ngit_image.key" &&
    rm -f -- "$ngit_image.failed" || exit 1
  ngit_publish_manifest || :
)

ngit_load_image() {
  ngit_ids=$(TZ=UTC0 LC_ALL=C stat -Lc '%d %i %s %y %z %u %a' -- "/proc/$$/fd/8" "/proc/$$/fd/9") || return
  ngit_newline='
'
  ngit_binary_id=${ngit_ids%%"$ngit_newline"*}
  ngit_binary_id=${ngit_binary_id% *}
  ngit_binary_id=${ngit_binary_id% *}
  case ${ngit_key#*"$ngit_newline"} in "$ngit_binary_id "*) ;; *) return 1 ;; esac
  ngit_id=${ngit_ids#*"$ngit_newline"}
  case $ngit_id in *" $ngit_uid 600") ;; *) return 1 ;; esac
  ngit_id=${ngit_id%" $ngit_uid 600"}
  [ "$(cat -- "$ngit_image.key")" = "$ngit_id
$ngit_key" ] || return 1
  if [ "$ngit_manifest_refresh" = 1 ]; then
    (umask 077; flock -n 8 && ngit_publish_manifest) 8>"$ngit_cache/lock" \
      </dev/null >>"${NGIT_IMAGE_LOG:-/dev/null}" 2>&1
  fi
  exec /proc/self/fd/8 --cold-load-from /proc/self/fd/9 \
    --eval '(ngit-main--from-image)' -- --@ "$@"
}

ngit_start_image() {
  # Preserve descriptors supplied by the caller.
  [ -d "/proc/$$/fd" ] && [ ! -L "/proc/$$/fd/7" ] &&
    [ ! -e "/proc/$$/fd/8" ] &&
    [ ! -e "/proc/$$/fd/9" ] || return 1
  ngit_runtime_candidate=$(command -v "$ngit_runtime") || return
  ngit_runtime_file=$(readlink -f -- "$ngit_runtime_candidate" 2>/dev/null) || return
  [ -f "$ngit_runtime_file" ] || return 1
  ngit_nelisp_root=${NGIT_NELISP_ROOT:-$ngit_here/../nelisp}
  if [ -z "${NGIT_NELISP_ROOT:-}" ] && [ -f "$ngit_here/packages/nl-ffi/src/nl-ffi.el" ]; then
    ngit_nelisp_root=$ngit_here
  fi
  case $ngit_nelisp_root in /*) ;; *) ngit_nelisp_root=$PWD/$ngit_nelisp_root ;; esac
  ngit_ffi=$ngit_nelisp_root/packages/nl-ffi/src
  [ -f "$ngit_ffi/nl-ffi.el" ] || return 1
  ngit_cache=$ngit_here/target/startup-image
  if [ -f "$ngit_here/runtime/nelisp" ] || ! ngit_open_cache "$ngit_cache" 2>/dev/null; then
    ngit_cache=${XDG_CACHE_HOME:-${HOME:+$HOME/.cache}}
    case $ngit_cache in "") return 1 ;; /*) ;; *) ngit_cache=$PWD/$ngit_cache ;; esac
    ngit_cache=$ngit_cache/ngit
    ngit_cache_directory "$ngit_cache" 2>/dev/null && ngit_cache_owner "$ngit_cache" 2>/dev/null || return
    ngit_tree=$(stat -Lc '%d-%i' -- "$ngit_here") || return
    ngit_cache=$ngit_cache/$ngit_tree
    ngit_open_cache "$ngit_cache" 2>/dev/null || return
  fi
  ngit_start_in_cache "$@"
  exec 7<&-
}

ngit_try_image() {
  if { command exec 8<"$ngit_runtime_file" 9<"$ngit_image"; } 2>/dev/null; then
    ngit_load_image "$@"
  fi
  exec 8<&- 9<&-
}

ngit_start_in_cache() {
  # Operate within the directory we checked, even if its name changes.
  ngit_cache=/proc/$$/fd/7
  ngit_image=$ngit_cache/ngit.cold
  ngit_key=$(ngit_image_key 2>/dev/null) || return
  if [ -f "$ngit_image" ] && [ -f "$ngit_image.key" ]; then
    ngit_try_image "$@"
  fi
  # After a failed build, start from the Lisp files for an hour, not build
  # again for every command.  NGIT_IMAGE_LOG names a file for the messages.
  if [ -n "$(find "$ngit_image.failed" -mmin -60 2>/dev/null)" ] &&
     [ "$(cat -- "$ngit_image.failed" 2>/dev/null)" = "$ngit_key" ]; then
    return 1
  fi
  (umask 077; ngit_build_image 8>"$ngit_cache/lock") </dev/null >"${NGIT_IMAGE_LOG:-/dev/null}" 2>&1
  case $? in
    0) ngit_manifest_refresh=; ngit_try_image "$@" ;;
    2) ;;
    *) (umask 077; printf '%s\n' "$ngit_key" >"$ngit_image.failed") 2>/dev/null ;;
  esac
}
