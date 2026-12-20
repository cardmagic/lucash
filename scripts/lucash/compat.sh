#!/usr/bin/env bash
#
#   compat.sh check   Fails when lucash adds a net known_failure or skip
#                     marker, or removes a case, relative to the pin of
#                     lucash/compat/queue.ini.
#
# compat-measure.sh gives the bash compatibility score from real behavior.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

# shellcheck source=scripts/lucash/compat-lib.sh
source scripts/lucash/compat-lib.sh

readonly known_failure_pattern=' *known_failure: *true| *known_failure_platforms:'
readonly skip_pattern=' *skip: *true'
readonly case_pattern='  - name:'

net_added() {
  local diff=$1
  local pattern=$2
  local added removed
  added=$({ grep -E "^\+(${pattern})" <<<"${diff}" || true; } | wc -l | tr -d ' ')
  removed=$({ grep -E "^-(${pattern})" <<<"${diff}" || true; } | wc -l | tr -d ' ')
  echo $((added - removed))
}

check() {
  local base diff failures=0
  base=$(pin_commit)
  diff=$(git diff -U0 "${base}" -- "${compat_cases_dir}" | grep -vE '^(\+\+\+|---) ' || true)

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

  if ((failures > 0)); then
    exit 1
  fi
  echo "compat markers: relative to the pin $(short "${base}"), lucash removes $((0 - markers)) known_failure markers, adds no skip marker, and keeps each case."
}

case "${1:-}" in
  check) check ;;
  *)
    echo "usage: $0 check" >&2
    exit 2
    ;;
esac
