#!/usr/bin/env bash
#
# Fails when a lucash crate's lint table differs from lucash/lints.toml.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

readonly canonical=lucash/lints.toml

failures=0
for manifest in lucash/*/Cargo.toml; do
  table=$(sed -n '/^\[lints\.rust\]/,$p' "${manifest}")
  if ! diff -u "${canonical}" <(printf '%s\n' "${table}") >&2; then
    echo "error: the lint table in ${manifest} differs from ${canonical}. Copy ${canonical} to the end of the manifest." >&2
    failures=$((failures + 1))
  fi
done

if ((failures > 0)); then
  exit 1
fi

echo "lint tables: each lucash crate uses ${canonical}"
