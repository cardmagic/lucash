#!/usr/bin/env bash
#
# Small assertions for the tests of the lucash scripts. Source this file, define
# functions named test_*, then call run_tests.

failures=0
current_test=""
output=""
status=0

fail() {
  echo "FAIL: ${current_test}: $*" >&2
  failures=$((failures + 1))
}

assert_eq() {
  local expected=$1
  local actual=$2
  local message=${3:-values differ}
  if [[ "${expected}" == "${actual}" ]]; then
    return 0
  fi
  fail "${message}"$'\n'"  expected: ${expected}"$'\n'"  actual:   ${actual}"
}

assert_contains() {
  local haystack=$1
  local needle=$2
  if [[ "${haystack}" == *"${needle}"* ]]; then
    return 0
  fi
  fail "the text does not contain '${needle}':"$'\n'"${haystack}"
}

assert_not_contains() {
  local haystack=$1
  local needle=$2
  if [[ "${haystack}" != *"${needle}"* ]]; then
    return 0
  fi
  fail "the text contains '${needle}':"$'\n'"${haystack}"
}

run() {
  status=0
  output=$("$@" 2>&1) || status=$?
}

assert_status() {
  local expected=$1
  if ((status == expected)); then
    return 0
  fi
  fail "the status is ${status}, not ${expected}. Output:"$'\n'"${output}"
}

run_one_test() {
  current_test=$1
  setup
  "${current_test}"
  teardown
  exit "${failures}"
}

run_tests() {
  local name failed_tests=0 count=0
  for name in $(declare -F | awk '{print $3}' | grep '^test_'); do
    count=$((count + 1))
    (run_one_test "${name}") || failed_tests=$((failed_tests + 1))
  done
  if ((failed_tests > 0)); then
    echo "${failed_tests} of ${count} tests failed" >&2
    exit 1
  fi
  echo "${count} tests passed"
}
