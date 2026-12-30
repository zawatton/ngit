#!/bin/sh
. /tmp/ngit/env.sh
export TMPDIR=/tmp
export NGIT_NO_IMAGE=1
if [ "$#" -ne 2 ]; then
  echo "usage: credential-cache-roundtrip.sh GIT NGIT" >&2
  exit 2
fi
git_bin=$(realpath "$1") || exit 1
ngit_bin=$(realpath "$2") || exit 1
cd "$(mktemp -d)" || exit 1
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

cat > 'ask pass' <<'EOF'
#!/bin/sh
case "$1" in
  Username*) printf '%s\n' 'fixture-user' ;;
  Password*) printf '%s\n' 'made-up-askpass-password' ;;
  *) exit 1 ;;
esac
EOF
chmod 700 'ask pass'
printf 'protocol=https\nhost=askpass.invalid\n\n' > askpass-request
chmod 600 askpass-request
for specification in "$git_bin:git" "$ngit_bin:ngit"; do
  program=${specification%:*}
  name=${specification##*:}
  GIT_ASKPASS="$PWD/ask pass" GIT_TERMINAL_PROMPT=0 "$program" credential fill \
    < askpass-request > "$name.askpass.out" 2> "$name.askpass.err"
  printf '%s\n' "$?" > "$name.askpass.status"
done
for suffix in out err status; do
  cmp "git.askpass.$suffix" "ngit.askpass.$suffix" || exit 1
done
for specification in "$git_bin:git" "$ngit_bin:ngit"; do
  program=${specification%:*}
  name=${specification##*:}
  GIT_TERMINAL_PROMPT=0 "$program" -c "core.askPass=$PWD/ask pass" credential fill \
    < askpass-request > "$name.core-askpass.out" 2> "$name.core-askpass.err"
  printf '%s\n' "$?" > "$name.core-askpass.status"
  GIT_TERMINAL_PROMPT=0 DISPLAY=:7 SSH_ASKPASS="$PWD/ask pass" "$program" credential fill \
    < askpass-request > "$name.ssh-askpass.out" 2> "$name.ssh-askpass.err"
  printf '%s\n' "$?" > "$name.ssh-askpass.status"
  GIT_ASKPASS="$PWD/ask pass" GIT_TERMINAL_PROMPT=0 "$program" \
    -c credential.interactive=false credential fill \
    < askpass-request > "$name.interactive.out" 2> "$name.interactive.err"
  printf '%s\n' "$?" > "$name.interactive.status"
done
for source in core-askpass ssh-askpass interactive; do
  for suffix in out err status; do
    cmp "git.$source.$suffix" "ngit.$source.$suffix" || exit 1
  done
done
printf 'fixture-user\nmade-up-terminal-password\n' > tty-input
chmod 600 tty-input
for specification in "$git_bin:git" "$ngit_bin:ngit"; do
  program=${specification%:*}
  name=${specification##*:}
  (sleep 0.5; printf 'fixture-user\n'; sleep 0.5; printf 'made-up-terminal-password\n') |
    script -q -e -c "$program credential fill < askpass-request > $name.tty.out 2> $name.tty.err" \
      "$name.tty.transcript" > "$name.tty-driver"
  printf '%s\n' "$?" > "$name.tty.status"
done
for suffix in out err status; do
  cmp "git.tty.$suffix" "ngit.tty.$suffix" || exit 1
done
cmp git.tty-driver ngit.tty-driver || exit 1
if grep -F 'made-up-terminal-password' ngit.tty-driver >/dev/null; then
  echo "password was echoed by terminal prompt" >&2
  exit 1
fi
printf 'credential-cache roundtrip matched git\n'
