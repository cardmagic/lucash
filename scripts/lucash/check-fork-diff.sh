#!/usr/bin/env bash
#
# Limits the lines that lucash glue adds to brush files. The base is the pin of
# lucash/compat/queue.ini with each compat patch applied, so the compat patches
# do not count here. compat-queue.sh check limits the patches with their own budget.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

# shellcheck source=scripts/lucash/compat-lib.sh
source scripts/lucash/compat-lib.sh

readonly per_file_limit=50
readonly total_limit=1500
readonly new_file_limit=300

base=$(queue_tree)

failures=0
total=0

check_file() {
  local added=$1
  local file=$2
  total=$((total + added))
  if ((added > per_file_limit)); then
    echo "error: ${file} has ${added} added lines. The limit per brush file is ${per_file_limit}. Move the logic into a lucash/ crate." >&2
    failures=$((failures + 1))
  fi
  if git cat-file -e "${base}:${file}" 2>/dev/null; then
    return
  fi
  if ((added > new_file_limit)); then
    echo "error: the new brush file ${file} has ${added} lines. The limit is ${new_file_limit}." >&2
    failures=$((failures + 1))
  fi
}

while IFS=$'\t' read -r added _deleted file; do
  if [[ "${added}" == "-" ]]; then
    continue
  fi
  check_file "${added}" "${file}"
done < <(git diff --numstat "${base}" -- "${brush_pathspec[@]}")

while IFS= read -r file; do
  check_file "$(wc -l <"${file}" | tr -d ' ')" "${file}"
done < <(git ls-files --others --exclude-standard -- "${brush_pathspec[@]}")

if ((total > total_limit)); then
  echo "error: lucash glue adds ${total} lines to brush files. The limit is ${total_limit}." >&2
  failures=$((failures + 1))
fi

if ((failures > 0)); then
  exit 1
fi

echo "fork diff: lucash glue adds ${total} lines to brush files (limit ${total_limit}). Compat patches do not count here."
