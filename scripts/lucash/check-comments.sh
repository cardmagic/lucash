#!/usr/bin/env bash
#
# Fails when lucash Rust code has a `//` comment that is not a doc comment.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

matches=$(grep -rnE '(^|[^:"/])//([^/!]|$)' --include='*.rs' lucash || true)

if [[ -n "${matches}" ]]; then
  echo "${matches}" >&2
  echo "error: lucash code allows only doc comments (/// and //!). Put the reason for a decision in the commit message." >&2
  exit 1
fi

echo "comments: lucash Rust code has only doc comments"
