#!/usr/bin/env bash
#
# Tests for the parts of scripts/lucash/compat-measure.sh that need no build:
# the score of an outcomes file, the regressions between two outcomes files,
# and the check of the oracle version.

set -euo pipefail

repo_root=$(cd "$(dirname "$0")/../../.." && pwd)
readonly repo_root

# shellcheck source=scripts/lucash/test/assert.sh
source "${repo_root}/scripts/lucash/test/assert.sh"

work=""

setup() {
  work=$(mktemp -d)
  cd "${repo_root}"
}

teardown() {
  cd /
  rm -rf "${work}"
}

measure() {
  scripts/lucash/compat-measure.sh "$@"
}

write_outcomes() {
  local file=$1
  shift
  printf '%s\n' "$@" >"${file}"
}

fake_bash() {
  local version=$1
  cat >"${work}/bash" <<EOF
#!/bin/sh
echo "GNU bash, version ${version}(1)-release (aarch64-apple-darwin)"
EOF
  chmod +x "${work}/bash"
}

test_score_counts_passes_of_all_cases() {
  write_outcomes "${work}/a.tsv" $'pass\tSet\tone' $'fail\tSet\ttwo' $'skip\tSet\tthree' $'pass\tOther\tfour' $'total\t4'
  run measure score "${work}/a.tsv"
  assert_status 0
  assert_eq "2 4" "${output}" "a skip counts as a case that does not pass"
}

test_score_refuses_a_file_without_a_total_line() {
  write_outcomes "${work}/a.tsv" $'pass\tSet\tone'
  run measure score "${work}/a.tsv"
  assert_status 1
  assert_contains "${output}" "total"
}

test_regressions_lists_cases_that_pass_only_in_the_first_file() {
  write_outcomes "${work}/a.tsv" $'pass\tSet\tone' $'pass\tSet\ttwo' $'fail\tSet\tthree' $'pass\tSet\tfour' $'total\t4'
  write_outcomes "${work}/b.tsv" $'pass\tSet\tone' $'fail\tSet\ttwo' $'pass\tSet\tthree' $'skip\tSet\tfour' $'total\t4'
  run measure regressions "${work}/a.tsv" "${work}/b.tsv"
  assert_status 0
  assert_eq $'Set\tfour\nSet\ttwo' "${output}" "two and four regress"
}

test_regressions_is_empty_for_the_same_outcomes() {
  write_outcomes "${work}/a.tsv" $'pass\tSet\tone' $'fail\tSet\ttwo' $'total\t2'
  run measure regressions "${work}/a.tsv" "${work}/a.tsv"
  assert_status 0
  assert_eq "" "${output}" "no case regresses"
}

test_missing_lists_named_cases_that_neither_pass_nor_skip() {
  write_outcomes "${work}/a.tsv" $'pass\tSet\tone' $'skip\tSet\ttwo' $'fail\tSet\tthree' $'total\t3'
  run measure missing "${work}/a.tsv" <<<$'Set::one\nSet::two\nSet::three\nSet::four'
  assert_status 0
  assert_eq $'Set\tfour\nSet\tthree' "${output}" "a case that this platform skips is not missing"
}

test_oracle_refuses_a_bash_that_is_not_the_pinned_version() {
  fake_bash 4.4.23
  BASH_PATH="${work}/bash" run measure oracle
  assert_status 1
  assert_contains "${output}" "5.3"
}

test_oracle_accepts_a_patch_release_of_the_pinned_version() {
  fake_bash 5.3.20
  BASH_PATH="${work}/bash" run measure oracle
  assert_status 0
  assert_eq "${work}/bash" "${output}" "the oracle is the given bash"
}

test_with_limit_stops_a_command_and_its_children_after_the_limit() {
  local start=${SECONDS}
  run measure with-limit 1 bash -c 'sleep 31337 & wait'
  assert_status 1
  assert_contains "${output}" "1 seconds"
  if ((SECONDS - start > 10)); then
    fail "the command ran for $((SECONDS - start)) seconds"
  fi
  if pgrep -f "sleep 31337" >/dev/null; then
    fail "a child process of the command still runs"
    pkill -f "sleep 31337" || true
  fi
}

test_with_limit_gives_the_status_of_a_command_that_ends_in_time() {
  run measure with-limit 5 bash -c 'echo done; exit 4'
  assert_status 4
  assert_eq "done" "${output}" "the output of the command"
}

test_signals_refuses_to_measure_with_sigint_ignored() {
  run bash -c 'trap "" INT; exec scripts/lucash/compat-measure.sh signals'
  assert_status 1
  assert_contains "${output}" "SIGINT"
}

test_signals_accepts_the_default_setup() {
  run measure signals
  assert_status 0
}

test_with_limit_keeps_the_signal_setup_of_the_command() {
  local probe='trap "echo caught" INT QUIT; kill -INT $$; kill -QUIT $$; echo after'
  local direct
  direct=$(bash -c "${probe}" 2>&1)
  run measure with-limit 5 bash -c "${probe}"
  assert_status 0
  assert_eq "${direct}" "${output}" "the command can trap INT and QUIT as it can without the limit"
}

test_the_harness_prints_the_real_outcome_of_each_case() {
  local oracle harness
  oracle=$(command -v bash)
  harness=$(measure harness)
  mkdir -p "${work}/cases"
  cat >"${work}/cases/sample.yaml" <<'EOF'
name: "Sample"
cases:
  - name: "same output"
    stdin: |
      echo same

  - name: "other output with a marker"
    known_failure: true
    stdin: |
      echo "${FAKE:-none}"

  - name: "same output with a marker"
    known_failure: true
    stdin: |
      echo same

  - name: "skipped"
    skip: true
    stdin: |
      echo same
EOF
  printf '#!/bin/sh\nFAKE=1 exec %s --norc --noprofile\n' "${oracle}" >"${work}/shell"
  chmod +x "${work}/shell"
  run "${harness}" --bash-path "${oracle}" --format outcomes --test-cases-path "${work}/cases" \
    --brush-path "${work}/shell"
  assert_eq $'pass\tSample\tsame output\nfail\tSample\tother output with a marker\npass\tSample\tsame output with a marker\nskip\tSample\tskipped\ntotal\t4' \
    "$(grep -v '^ *$' <<<"${output}" | grep -E '^(pass|fail|skip|total)')" "the outcome comes from the comparison"
}

fake_oracle() {
  local real
  real=$(command -v bash)
  {
    echo '#!/bin/sh'
    echo "if [ \"\$1\" = --version ]; then echo 'GNU bash, version 5.3.0(1)-release'; exit 0; fi"
    echo "exec ${real} \"\$@\""
  } >"${work}/oracle"
  chmod +x "${work}/oracle"
  printf '#!/bin/sh\nFAKE=1 exec %s --norc --noprofile\n' "${real}" >"${work}/shell"
  chmod +x "${work}/shell"
}

test_show_failures_prints_the_difference_of_each_named_case() {
  fake_oracle
  mkdir -p "${work}/cases"
  cat >"${work}/cases/sample.yaml" <<'EOF'
name: "Sample"
cases:
  - name: "same output"
    stdin: |
      echo same

  - name: "other output"
    stdin: |
      echo "${FAKE:-none}"
EOF
  BASH_PATH="${work}/oracle" run measure show-failures "${work}/cases" "${work}/shell" "Sample::other output"
  assert_status 0
  assert_contains "${output}" "other output"
  assert_contains "${output}" "- none"
  assert_not_contains "${output}" "same output"
  assert_not_contains "${output}" "ran no case"
}

test_show_failures_shows_a_harness_that_runs_no_case() {
  fake_oracle
  BASH_PATH="${work}/oracle" run measure show-failures "${work}/missing" "${work}/shell" "Sample::nothing"
  assert_status 0
  assert_contains "${output}" "the harness ran no case to its end"
}

test_run_complete_runs_again_after_a_run_that_stops_early() {
  cat >"${work}/runner" <<'EOF'
#!/bin/sh
if [ -e "$1" ]; then printf 'pass\tS\tC\ntotal\t1\n'; else : >"$1"; fi
EOF
  chmod +x "${work}/runner"
  run measure run-complete "${work}/out.tsv" "${work}/runner" "${work}/seen"
  assert_status 0
  assert_contains "$(cat "${work}/out.tsv")" "total"
  assert_contains "${output}" "round 1 of 2"
}

test_run_complete_takes_a_complete_run_that_fails() {
  cat >"${work}/runner" <<'EOF'
#!/bin/sh
printf 'fail\tS\tC\ntotal\t1\n'
exit 1
EOF
  chmod +x "${work}/runner"
  run measure run-complete "${work}/out.tsv" "${work}/runner"
  assert_status 0
  assert_contains "$(cat "${work}/out.tsv")" "total"
  assert_not_contains "${output}" "round 1 of 2"
}

test_run_complete_stops_after_two_runs_that_stop_early() {
  cat >"${work}/runner" <<'EOF'
#!/bin/sh
printf 'pass\tS\tC\n'
EOF
  chmod +x "${work}/runner"
  run measure run-complete "${work}/out.tsv" "${work}/runner"
  assert_status 1
  assert_contains "${output}" "stopped twice"
}

test_area_table_counts_failures_by_set() {
  write_outcomes "${work}/a.tsv" $'fail\tNameref\tone' $'fail\tNameref\ttwo' $'fail\tdeclare\tthree' $'pass\tdeclare\tfour' $'skip\tOther\tfive' $'total\t5'
  run measure areas "${work}/a.tsv"
  assert_status 0
  assert_eq $'| Nameref | 2 | 2 |\n| Other | 1 | 1 |\n| declare | 1 | 2 |' "${output}" "the sets with the most failures come first"
}

run_tests
