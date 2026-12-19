#!/usr/bin/env bash
#
#   compat.sh score   Prints the bash compatibility score from the case files.
#   compat.sh check   Fails when lucash adds a net known_failure or skip
#                     marker, or removes a case, relative to upstream/main.

set -euo pipefail

readonly cases_dir=brush-shell/tests/cases/compat
readonly goal_percent=95
readonly known_failure_pattern=' *known_failure: *true| *known_failure_platforms:'
readonly skip_pattern=' *skip: *true'
readonly case_pattern='  - name:'

cd "$(git rev-parse --show-toplevel)"

count_lines() {
  local pattern=$1
  { grep -rhE "^(${pattern})" --include='*.yaml' "${cases_dir}" || true; } | wc -l | tr -d ' '
}

score() {
  local cases known_failures skips passing
  cases=$(count_lines "${case_pattern}")
  known_failures=$(count_lines "${known_failure_pattern}")
  skips=$(count_lines "${skip_pattern}")
  passing=$((cases - known_failures - skips))
  awk -v passing="${passing}" -v cases="${cases}" -v known="${known_failures}" \
    -v skips="${skips}" -v goal="${goal_percent}" 'BEGIN {
      printf "compat: %d of %d bash cases pass (%.1f%%). Known failures: %d. Skips: %d. Goal: %d%%.\n",
        passing, cases, 100 * passing / cases, known, skips, goal
    }'
}

net_added() {
  local diff=$1
  local pattern=$2
  local added removed
  added=$({ grep -E "^\+(${pattern})" <<<"${diff}" || true; } | wc -l | tr -d ' ')
  removed=$({ grep -E "^-(${pattern})" <<<"${diff}" || true; } | wc -l | tr -d ' ')
  echo $((added - removed))
}

check() {
  if ! git rev-parse --verify --quiet upstream/main >/dev/null; then
    echo "error: the ref upstream/main is missing. Run: git fetch upstream main" >&2
    exit 1
  fi

  local base diff failures=0
  base=$(git merge-base upstream/main HEAD)
  diff=$(git diff -U0 "${base}" -- "${cases_dir}" | grep -vE '^(\+\+\+|---) ' || true)

  local markers skips removed_cases
  markers=$(net_added "${diff}" "${known_failure_pattern}")
  skips=$(net_added "${diff}" "${skip_pattern}")
  removed_cases=$((0 - $(net_added "${diff}" "${case_pattern}")))

  if ((markers > 0)); then
    echo "error: lucash adds ${markers} known_failure markers. Fix the behavior instead." >&2
    failures=$((failures + 1))
  fi
  if ((skips > 0)); then
    echo "error: lucash adds ${skips} skip markers. Fix the behavior instead." >&2
    failures=$((failures + 1))
  fi
  if ((removed_cases > 0)); then
    echo "error: lucash removes ${removed_cases} compat cases. Keep each upstream case." >&2
    failures=$((failures + 1))
  fi

  score
  if ((failures > 0)); then
    exit 1
  fi
}

case "${1:-}" in
  score) score ;;
  check) check ;;
  *)
    echo "usage: $0 score|check" >&2
    exit 2
    ;;
esac
