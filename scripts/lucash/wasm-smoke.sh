#!/usr/bin/env bash
#
# Builds lucash and lsc for WASI (wasm32-wasip2), and runs a few scripts with
# wasmtime. The browser playground runs these modules, and WASI has no process
# id and no temporary folder of the platform, so a call to either one panics.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

cargo build --locked --release --target wasm32-wasip2 -p lucash-shell --bin lucash -p lsc --bin lsc

modules=$PWD/target/wasm32-wasip2/release
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/home" "$work/tmp"
failures=0
input=""

run() {
  local program=$1
  shift
  wasmtime run --dir "$work::/work" --env HOME=/work/home --env TMPDIR=/work/tmp \
    "$modules/$program.wasm" "$@" <<<"$input"
}

expect() {
  local name=$1 wanted=$2 text=$3
  shift 3
  local output actual=0
  output=$(run "$@" 2>&1) || actual=$?
  if [[ $actual == "$wanted" && $output == *"$text"* ]]; then
    echo "ok: $name"
    return
  fi
  echo "FAILED: $name: status $actual (expected $wanted), output:" >&2
  echo "$output" >&2
  failures=$((failures + 1))
}

cat >"$work/plain.sh" <<'EOF'
name=bash
echo "hello from $name $((1 + 1))"
EOF

cat >"$work/files.sh" <<'EOF'
cd /work/tmp || exit 1
mkdir -p made/inner
touch made/inner/file
[[ -d made/inner && -f made/inner/file ]] && echo "made"
folder=$(mktemp -d "$TMPDIR/demo.XXXXXX")
[[ -d $folder ]] && echo "temporary folder"
rm -rf made "$folder"
[[ ! -e made && ! -e $folder ]] && echo "removed"
(sleep 0.3; echo "background done") &
echo "main goes on"
wait
pkill -P "$$" 2>/dev/null || echo "no process to stop"
EOF

cat >"$work/typed.lsh" <<'EOF'
function greet(name: string, times: number) {
  for ((i = 0; i < times; i++)); do echo "hello, $name"; done
}
greet world 2
greet world many
EOF

cat >"$work/strict.lsh" <<'EOF'
# typed: strict
const replicas: number = 3
echo "replicas: $replicas"
EOF

cat >"$work/ensures.lsh" <<'EOF'
function double(x: number): number
  ensures result >= 0
{
  echo $((x * 2))
}
y=$(double 21)
echo "y=$y"
double -1
EOF

# A pre-vendored extension needs no git, process or network in the guest.
extension="$work/lucash_modules/github.com/acme/fast-math@1.0.0"
mkdir -p "$extension"
cat >"$extension/lucash.toml" <<'EOF'
[package]
main = "mod.wasm"
[extension]
abi = "lucash-v1"
backend = "wasm"
permissions = {}
EOF
printf '%s\n' 'export function add(a: number, b: number): number' >"$extension/mod.d.lsh"
printf '\000\141\163\155\001\000\000\000\001\007\001\140\002\176\176\001\176\003\002\001\000\007\007\001\003\141\144\144\000\000\012\011\001\007\000\040\000\040\001\174\013' >"$extension/mod.wasm"
: >"$work/lucash.toml"
cat >"$work/lucash.lock" <<'EOF'
version = 1

[[package]]
specifier = "gh:acme/fast-math@^1"
version = "1.0.0"
tag = "v1.0.0"
commit = "0000000000000000000000000000000000000000"
hash = "sha256:b24fababb6c9b6baa29b24591b10f527ffe208eed718b5bf783f0e3783fd6998"
extension = 'lucash-v1'
EOF
cat >"$work/extension.lsh" <<'EOF'
# typed: strong
import { add } from "gh:acme/fast-math@^1"
const answer: number = $(add 2 3)
echo "$answer"
EOF

expect "plain bash" 0 "hello from bash 2" lucash --norc /work/plain.sh
expect "typed call and type error" 2 "argument 2 of \`greet\` must be a number" lucash --norc /work/typed.lsh
expect "strict file" 0 "replicas: 3" lucash --norc /work/strict.lsh
expect "strict file from the gate cache" 0 "replicas: 3" lucash --norc /work/strict.lsh
expect "ensures result" 2 "\`double\` breaks \`ensures result >= 0\`" lucash --norc /work/ensures.lsh
expect "lsc type error" 1 'typed.lsh:5:13: error:' lsc /work/typed.lsh
expect "lsc strict file" 0 "" lsc /work/strict.lsh
expect "file builtins" 0 $'temporary folder\nremoved\nmain goes on\nbackground done\nno process to stop' lucash --norc /work/files.sh

expect "vendored Wasm extension inside WASI" 0 "5" lucash --norc --offline /work/extension.lsh
expect "lsc vendored Wasm extension" 0 "" lsc /work/extension.lsh

input=$'echo "vt read $((6 * 7))"'
expect "vt line editor" 0 "vt read 42" lucash --norc -i --input-backend vt
input=""

if ((failures > 0)); then
  echo "error: $failures WASI smoke cases failed" >&2
  exit 1
fi
echo "wasm: each WASI smoke case passed"
