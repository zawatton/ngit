#!/bin/sh
# Compare --color-moved output with Git byte for byte across moved modes,
# whitespace modes, output commands, and color configuration.
# Usage: TMPDIR=/outside/repository sh test/color-moved.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT INT TERM
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" || exit 1
ngit="$root/bin/ngit"
pass=0 fail=0
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "color-moved: temporary directory resolved inside a repository; set TMPDIR elsewhere"
  exit 1
fi

check() {
  label=$1; shift
  git "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    diff -u "$out/go" "$out/no" | head -20 | cat -v || :
    diff -u "$out/ge" "$out/ne" | head -20 | cat -v || :
  fi
}

git init -q -b main "$out/repo" && cd "$out/repo" || exit 1

# The fixtures include multi-file moved code, a short block below 20
# alphanumeric characters, and adjacent independently moved blocks.
cat > moved-a <<'EOF'
anchor a
long moved block alpha one
long moved block alpha two
long moved block alpha three
long moved block alpha four
tiny moved
repeat start
repeat payload from first location
repeat start
repeat payload from second location
-- literal moved payload
++ literal moved payload
	visual indent payload one
	visual indent payload two
	
	
adjacent first block line one
adjacent first block line two
adjacent second block line one
adjacent second block line two
end a
EOF
cat > moved-b <<'EOF'
anchor b
keep b
end b
EOF
cat > moved-c <<'EOF'
anchor c
keep c
end c
EOF
cat > threshold-19-old <<'EOF'
1234567890
123456789
EOF
cat > threshold-20-old <<'EOF'
1234567890
1234567890
EOF
cat > rewind-old <<'EOF'
seed
suffix
valid suffix payload line three
valid suffix payload line four
EOF
printf 'trailing payload long line one\ntrailing payload long line two\n' > trailing-old
printf 'internal gap alpha omega payload line one\ninternal gap alpha omega payload line two\n' > internal-old
printf '\tuniform indent payload line one\n\t\n\tuniform indent payload line two\n' > indent-uniform-old
printf '  inconsistent indent payload line one\n  inconsistent indent payload line two\n' > indent-variable-old
git add . && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1

cat > moved-a <<'EOF'
anchor a
keep a
end a
EOF
cat > moved-b <<'EOF'
anchor b
long moved block alpha one
long moved block alpha two
long moved block alpha three
long moved block alpha four
tiny moved
repeat start
repeat payload from second location
repeat start
repeat payload from first location
-- literal moved payload
++ literal moved payload
    visual indent payload one
    visual indent payload two
    
end b
EOF
cat > moved-c <<'EOF'
anchor c
adjacent first block line one
adjacent first block line two
adjacent second block line one
adjacent second block line two
new anchor between adjacent blocks
valid suffix block line one
valid suffix block line two
repeat start
repeat payload from first location
repeat start
repeat payload from second location
end c
EOF
rm threshold-19-old threshold-20-old rewind-old trailing-old internal-old indent-uniform-old indent-variable-old
cat > threshold-new <<'EOF'
1234567890
123456789
threshold separator
1234567890
1234567890
EOF
cat > rewind-new <<'EOF'
seed
suffix
different continuation
suffix
valid suffix payload line three
valid suffix payload line four
EOF
printf 'trailing payload long line one \ntrailing payload long line two  \n' > trailing-new
printf 'internalgap alpha omega payload line one\ninternalgap alpha omega payload line two\n' > internal-new
printf '    uniform indent payload line one\n    \n    uniform indent payload line two\n' > indent-uniform-new
printf '    inconsistent indent payload line one\n        inconsistent indent payload line two\n' > indent-variable-new
git add . && git commit -qm 'move blocks between files' || exit 1
head=$(git rev-parse HEAD) || exit 1

# Five rendering modes x six whitespace modes x five command/fixture views
# provide 150 --color=always byte-for-byte output comparisons.
modes='default plain zebra blocks dimmed-zebra'
ws_modes='default no ignore-space-at-eol ignore-space-change ignore-all-space allow-indentation-change'
for mode in $modes; do
  for ws in $ws_modes; do
    if [ "$mode" = default ]; then moved=--color-moved
    else moved="--color-moved=$mode"; fi
    if [ "$ws" = default ]; then moved_ws=
    else moved_ws="--color-moved-ws=$ws"; fi
    check "diff $mode $ws" diff --no-renames --color=always "$moved" $moved_ws "$base" "$head"
    check "diff pathspec $mode $ws" diff --no-renames --color=always "$moved" $moved_ws "$base" "$head" -- moved-b
    check "log -p $mode $ws" log --no-renames --color=always -p -1 "$moved" $moved_ws "$head"
    check "show -p $mode $ws" show --no-renames --color=always -p "$moved" $moved_ws "$head"
    check "word-diff $mode $ws" diff --no-renames --color=always --word-diff "$moved" $moved_ws "$base" "$head"
  done
done

# Config parsing and precedence: moved settings can come from diff config,
# including booleans and the moved/old/new and dimmed color slots.
for value in plain zebra blocks dimmed-zebra true false; do
  check "config diff.colorMoved=$value" -c color.diff=always -c "diff.colorMoved=$value" diff --no-renames --color=always "$base" "$head"
done
for slot in oldMoved oldMovedAlternative oldMovedDimmed oldMovedAlternativeDimmed newMoved newMovedAlternative newMovedDimmed newMovedAlternativeDimmed; do
  for color in "bold yellow" "dim cyan" "magenta"; do
    check "config color.diff.$slot=$color" -c color.diff=always -c "color.diff.$slot=$color" diff --no-renames --color-moved=dimmed-zebra "$base" "$head"
  done
done
check 'config oldMoved normal' -c color.diff=always -c color.diff.oldMoved=normal diff --no-renames --color-moved=plain "$base" "$head"
check 'config newMoved red bold' -c color.diff=always -c 'color.diff.newMoved=red bold' diff --no-renames --color-moved=plain "$base" "$head"
for ws in no ignore-space-at-eol ignore-space-change ignore-all-space allow-indentation-change; do
  check "config diff.colorMovedWS=$ws" -c color.diff=always -c "diff.colorMovedWS=$ws" diff --no-renames --color-moved=zebra "$base" "$head"
done
check 'separated color-moved-ws argument' diff --no-renames --color=always --color-moved=zebra --color-moved-ws ignore-space-change "$base" "$head"
check 'word-diff none' diff --no-renames --color=always --word-diff=none --color-moved=zebra "$base" "$head"
check 'word-diff porcelain' diff --no-renames --color=always --word-diff=porcelain --color-moved=zebra "$base" "$head"
check 'config color.ui always' -c color.ui=always diff --no-renames --color-moved=blocks "$base" "$head"
check 'config color.diff always' -c color.diff=always diff --no-renames --color-moved=blocks "$base" "$head"
check 'config color.ui true' -c color.ui=true diff --no-renames --color-moved=blocks "$base" "$head"
check 'config color.ui false' -c color.ui=false diff --no-renames --color-moved=blocks "$base" "$head"
check 'config color.diff true' -c color.diff=true diff --no-renames --color-moved=blocks "$base" "$head"
check 'config color.diff false' -c color.diff=false diff --no-renames --color-moved=blocks "$base" "$head"

# format-patch applies moved coloring to its patch body when the option is
# present, and preserves ordinary mail headers and signatures.
check 'format-patch color-moved' format-patch --stdout --color=always --color-moved=zebra "$base..$head"
check 'format-patch color-moved ws' format-patch --stdout --color=always --color-moved=dimmed-zebra --color-moved-ws=ignore-space-change "$base..$head"

# Literal SGR bytes are blob content and must survive moved-line recoloring.
printf 'literal ANSI moved payload before \033[31m and after marker\n' > ansi-old
printf '1234567890123456789 \n' > short-old
git add ansi-old short-old && git commit -qm 'add literal ANSI payload' || exit 1
ansi_source=$(git rev-parse HEAD) || exit 1
printf 'literal ANSI moved payload before \033[31m and after marker\n' > ansi-new
printf '1234567890123456789  \n' > short-new
rm ansi-old
rm short-old
git add -A && git commit -qm 'move literal ANSI payload' || exit 1
ansi_head=$(git rev-parse HEAD) || exit 1
check 'literal ANSI moved plain' diff --no-renames --color=always --color-moved=plain "$ansi_source" "$ansi_head"
check 'literal ANSI moved zebra' diff --no-renames --color=always --color-moved=zebra "$ansi_source" "$ansi_head"
check 'short ANSI whitespace score' diff --no-renames --color=always --color-moved=blocks --color-moved-ws=ignore-space-at-eol "$ansi_source" "$ansi_head" -- short-old short-new

echo "color-moved: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
