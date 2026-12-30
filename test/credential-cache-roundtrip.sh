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
daemon_pid=
cleanup () {
  if [ -n "$daemon_pid" ]; then
    kill "$daemon_pid" 2>/dev/null || :
    wait "$daemon_pid" 2>/dev/null || :
  fi
  rm -rf -- "$fixture_dir"
}
trap cleanup EXIT
trap 'exit 1' HUP INT TERM
mkdir -m 700 home
export HOME="$PWD/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
cat > request <<'EOF'
protocol=https
host=cache.invalid
username=fixture-user
password=made-up-cache-password
password_expiry_utc=4102444800
authtype=Bearer
credential=fixture-token
oauth_refresh_token=made-up-refresh-token
continue=1
state[]=state-one
wwwauth[]=Bearer
capability[]=authtype

EOF
chmod 600 request
printf 'protocol=https\nhost=cache.invalid\nusername=fixture-user\npassword=made-up-cache-password\n\n' > plain-request
printf 'protocol=https\nhost=cache.invalid\n\n' > lookup
chmod 600 lookup

start_daemon () {
  daemon_program=$1
  daemon_socket=$2
  "$daemon_program" credential-cache--daemon "$daemon_socket" > ready 2>daemon.err &
  daemon_pid=$!
  attempts=0
  while [ ! -S "$daemon_socket" ] || [ ! -s ready ]; do
    attempts=$((attempts + 1))
    if [ "$attempts" -ge 100 ] || ! kill -0 "$daemon_pid" 2>/dev/null; then
      cat daemon.err >&2
      return 1
    fi
    sleep 0.05
  done
  [ "$(cat ready)" = ok ]
}

wait_daemon () {
  attempts=0
  while kill -0 "$daemon_pid" 2>/dev/null; do
    attempts=$((attempts + 1))
    [ "$attempts" -lt 100 ] || return 1
    sleep 0.05
  done
  wait "$daemon_pid" || return 1
  daemon_pid=
}

run_action () (
  program=$1
  name=$2
  label=$3
  action=$3
  input=$4
  timeout=${5:-3}
  socket="$PWD/$name/ソケット"
  case $action in
    cross-get|plain-get) action=get;;
    plain-store) action=store;;
  esac
  if [ "$action" = expire-store ] || [ "$action" = expire-get ] || [ "$action" = expire-exit ]; then
    socket="$PWD/$name-expire/ソケット"
    action=${action#expire-}
  fi
  "$program" credential-cache --timeout="$timeout" --socket="$socket" "$action" \
    < "$input" > "$name.$label.out" 2> "$name.$label.err"
  printf '%s\n' "$?" > "$name.$label.status"
)

for specification in "$git_bin:git" "$ngit_bin:ngit"; do
  program=${specification%:*}
  name=${specification##*:}
  if [ "$name" = git ]; then peer=$ngit_bin; else peer=$git_bin; fi
  start_daemon "$program" "$PWD/$name/ソケット" || exit 1
  run_action "$peer" "$name" store request
  if [ ! -S "$PWD/$name/ソケット" ] || [ "$(stat -c '%a' "$name")" != 700 ]; then
    echo "credential cache socket or directory is missing or exposed" >&2
    exit 1
  fi
  run_action "$program" "$name" get lookup
  run_action "$peer" "$name" cross-get lookup
  run_action "$peer" "$name" erase lookup
  run_action "$program" "$name" get lookup
  run_action "$peer" "$name" plain-store plain-request
  run_action "$peer" "$name" plain-get lookup
  run_action "$peer" "$name" exit lookup
  wait_daemon || exit 1
  start_daemon "$program" "$PWD/$name-expire/ソケット" || exit 1
  run_action "$peer" "$name" expire-store request 1
  sleep 2
  run_action "$program" "$name" expire-get lookup 1
  run_action "$peer" "$name" expire-exit lookup 1
  wait_daemon || exit 1
done

for action in store get cross-get plain-store plain-get erase exit expire-store expire-get expire-exit; do
  for suffix in out err status; do
    cmp "git.$action.$suffix" "ngit.$action.$suffix" || exit 1
  done
done
printf 'credential-cache roundtrip matched git\n'
