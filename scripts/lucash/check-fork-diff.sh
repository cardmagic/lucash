#!/usr/bin/env bash
#
# Limits the lines that lucash adds to brush files, measured from the merge
# base with upstream/main.

set -euo pipefail

readonly per_file_limit=50
readonly total_limit=1500
readonly new_file_limit=300
readonly lucash_paths=(
  lucash
  scripts/lucash
  docs/lucash
  justfile
  CLAUDE.md
  README.md
  .github/workflows/lucash.yml
  .github/workflows/upstream-sync.yml
  .github/workflows/lucash-release.yml
  Cargo.lock
)

cd "$(git rev-parse --show-toplevel)"

if ! git rev-parse --verify --quiet upstream/main >/dev/null; then
  echo "error: the ref upstream/main is missing. Run: git remote add upstream https://github.com/reubeno/brush.git && git fetch upstream main" >&2
  exit 1
fi

base=$(git merge-base upstream/main HEAD)

excludes=()
for path in "${lucash_paths[@]}"; do
  excludes+=(":(exclude)${path}")
done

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
done < <(git diff --numstat "${base}" -- . "${excludes[@]}")

while IFS= read -r file; do
  check_file "$(wc -l <"${file}" | tr -d ' ')" "${file}"
done < <(git ls-files --others --exclude-standard -- . "${excludes[@]}")

if ((total > total_limit)); then
  echo "error: lucash adds ${total} lines to brush files. The limit is ${total_limit}." >&2
  failures=$((failures + 1))
fi

if ((failures > 0)); then
  exit 1
fi

echo "fork diff: lucash adds ${total} lines to brush files (limit ${total_limit})"
