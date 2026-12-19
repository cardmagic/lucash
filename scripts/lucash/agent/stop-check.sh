#!/usr/bin/env bash
#
# Claude Code Stop hook: runs `just check` when code changed.
# Exit status 2 keeps the agent at work until the gate passes.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

if [[ "$(jq -r '.stop_hook_active // false')" == "true" ]]; then
  exit 0
fi

changed=$(git status --porcelain -- '*.rs' '*Cargo.toml' '*Cargo.lock' lucash scripts/lucash justfile)
if [[ -z "${changed}" ]]; then
  exit 0
fi

if ! output=$(just check 2>&1); then
  echo "just check failed. Fix these errors before you stop:" >&2
  tail -n 80 <<<"${output}" >&2
  exit 2
fi
