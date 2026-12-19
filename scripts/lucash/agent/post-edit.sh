#!/usr/bin/env bash
#
# Claude Code PostToolUse hook: lints the crate of an edited Rust file.
# Exit status 2 sends the errors back to the agent.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

file=$(jq -r '.tool_input.file_path // empty')

if [[ "${file}" != *.rs || ! -f "${file}" ]]; then
  exit 0
fi

crate_dir=$(dirname "${file}")
while [[ "${crate_dir}" != "/" && ! -f "${crate_dir}/Cargo.toml" ]]; do
  crate_dir=$(dirname "${crate_dir}")
done

package=$(awk -F'"' '/^name = /{print $2; exit}' "${crate_dir}/Cargo.toml" 2>/dev/null || true)
if [[ -z "${package}" ]]; then
  exit 0
fi

if ! output=$(env -u RUSTUP_TOOLCHAIN cargo clippy -p "${package}" --all-targets --quiet 2>&1); then
  echo "clippy found problems in ${package}. Fix them:" >&2
  tail -n 80 <<<"${output}" >&2
  exit 2
fi

if [[ "${file}" != "${PWD}/lucash/"* ]]; then
  exit 0
fi

if ! output=$(scripts/lucash/check-file-length.sh 2>&1 && scripts/lucash/check-comments.sh 2>&1); then
  echo "${output}" >&2
  exit 2
fi
