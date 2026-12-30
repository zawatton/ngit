#!/bin/sh
umask 077
export NGIT_NO_IMAGE=1
if [ "$#" -ne 1 ]; then
  echo "usage: credential-cache-roundtrip.sh NGIT" >&2
  exit 2
fi
git_bin=$(command -v git) || exit 1
ngit_bin=$(realpath "$1") || exit 1
cd "$(mktemp -d)" || exit 1
fixture_dir=$PWD
trap 'rm -rf -- "$fixture_dir"' EXIT
mkdir -m 700 home
export HOME="$PWD/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
mkdir -m 700 git ngit
mkdir -m 700 git-expire ngit-expire
cat > request <<'EOF'
protocol=https
host=cache.invalid
username=fixture-user
password=made-up-cache-password
password_expiry_utc=4102444800
authtype=Bearer
credential=fixture-token
oauth_refresh_token=made-up-refresh-token
ephemeral=1
continue=1
state[]=state-one
wwwauth[]=Bearer
capability[]=authtype

EOF
chmod 600 request
printf 'protocol=https\nhost=cache.invalid\n\n' > lookup
chmod 600 lookup

run_action () {
  program=$1
  name=$2
  label=$3
  action=$3
  input=$4
  timeout=${5:-3}
  socket="$PWD/$name/socket"
  if [ "$action" = expire-store ] || [ "$action" = expire-get ] || [ "$action" = expire-exit ]; then
    socket="$PWD/$name-expire/socket"
    action=${action#expire-}
  fi
  "$program" credential-cache --timeout="$timeout" --socket="$socket" "$action" \
    < "$input" > "$name.$label.out" 2> "$name.$label.err"
  printf '%s\n' "$?" > "$name.$label.status"
}

for specification in "$git_bin:git" "$ngit_bin:ngit"; do
  program=${specification%:*}
  name=${specification##*:}
  run_action "$program" "$name" store request
  if [ ! -S "$socket" ] || [ "$(stat -c '%a' "$name")" != 700 ]; then
    echo "credential cache socket or directory is missing or exposed" >&2
    exit 1
  fi
  run_action "$program" "$name" get lookup
  run_action "$program" "$name" erase lookup
  run_action "$program" "$name" get lookup
  run_action "$program" "$name" exit lookup
  run_action "$program" "$name" expire-store request 1
  sleep 2
  run_action "$program" "$name" expire-get lookup 1
  run_action "$program" "$name" expire-exit lookup 1
done

for action in store get erase exit expire-store expire-get expire-exit; do
  for suffix in out err status; do
    cmp "git.$action.$suffix" "ngit.$action.$suffix" || exit 1
  done
done
printf 'credential-cache roundtrip matched git\n'
