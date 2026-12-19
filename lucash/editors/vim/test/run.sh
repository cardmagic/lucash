#!/usr/bin/env bash
# Runs the vim tests. Vim loads the plugin as a package, after filetype
# detection, the same way that a vim start without a vimrc does.
set -euo pipefail

test_folder=$(cd "$(dirname "$0")" && pwd)
plugin_folder=$(dirname "$test_folder")
pack_folder=$(mktemp -d)
trap 'rm -rf "$pack_folder"' EXIT

mkdir -p "$pack_folder/pack/lucash/start"
ln -s "$plugin_folder" "$pack_folder/pack/lucash/start/lucash"

vim -N -u NONE -i NONE -es \
  --cmd "set packpath^=$pack_folder" \
  -c 'filetype plugin indent on' \
  -c 'syntax on' \
  -c 'packloadall' \
  -S "$test_folder/test.vim" </dev/null
