#!/bin/sh
. /tmp/ngit/env.sh
export TMPDIR=/tmp
if [ "$#" -ne 2 ]; then
  echo "usage: credential-cache-roundtrip.sh GIT NGIT" >&2
  exit 2
fi
git_bin=$(realpath "$1") || exit 1
ngit_bin=$(realpath "$2") || exit 1
cd "$(mktemp -d)" || exit 1
mkdir -m 700 git ngit
cat > request <<'EOF'
protocol=https
host=cache.invalid
username=fixture-user
password=made-up-cache-password

EOF
chmod 600 request
printf 'protocol=https\nhost=cache.invalid\n\n' > lookup
chmod 600 lookup

run_action () {
  program=$1
  name=$2
  action=$3
  input=$4
  socket="$PWD/$name/socket"
  "$program" credential-cache --timeout 3 --socket "$socket" "$action" \
    < "$input" > "$name.$action.out" 2> "$name.$action.err"
  printf '%s\n' "$?" > "$name.$action.status"
}

for specification in "$git_bin:git" "$ngit_bin:ngit"; do
  program=${specification%:*}
  name=${specification##*:}
  run_action "$program" "$name" store request
  if [ "$name" = ngit ] && [ "$(stat -c '%a' "$socket.ngit-cache")" != 600 ]; then
    echo "credential cache file mode is not 0600" >&2
    exit 1
  fi
  run_action "$program" "$name" get lookup
  run_action "$program" "$name" erase lookup
  run_action "$program" "$name" get lookup
  run_action "$program" "$name" exit lookup
done

for action in store get erase exit; do
  for suffix in out err status; do
    cmp "git.$action.$suffix" "ngit.$action.$suffix" || exit 1
  done
done
printf 'credential-cache roundtrip matched git\n'
