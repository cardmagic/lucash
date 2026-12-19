#!/usr/bin/env bash
#
# Fails when a Rust file in the lucash crates has more than 300 lines.

set -euo pipefail

readonly limit=300

cd "$(git rev-parse --show-toplevel)"

failures=0
while IFS= read -r file; do
  lines=$(wc -l <"$file" | tr -d ' ')
  if ((lines > limit)); then
    echo "error: ${file} has ${lines} lines. The limit is ${limit}. Split the module." >&2
    failures=$((failures + 1))
  fi
done < <(find lucash -name '*.rs' -not -path '*/target/*' | sort)

if ((failures > 0)); then
  exit 1
fi

echo "file length: each lucash Rust file has ${limit} lines or fewer"
