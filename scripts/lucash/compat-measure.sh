#!/usr/bin/env bash
#
# Measures bash compatibility from the real behavior of four shells, each with
# the same pinned bash as the oracle:
#   pristine brush at the pin, patched brush, lucash, and lucash --posix-bash.
# It runs two corpora: the frozen baseline (the compat cases at the baseline
# commit of lucash/compat/queue.ini) and the current suite of the tree. A case
# counts only when it passes. A known_failure marker does not change a result.
#
#   compat-measure.sh                    Measures, writes target/compat/score.md,
#                                        and fails when a gate fails.
#   compat-measure.sh score FILE         Prints the passes and the cases of FILE.
#   compat-measure.sh regressions A B    Prints the cases that pass in A only.
#   compat-measure.sh areas FILE         Prints the cases that do not pass, by set.
#   compat-measure.sh missing FILE       Reads Set::Case names, and prints each that
#                                        neither passes nor skips in FILE.
#   compat-measure.sh oracle             Prints the path of the pinned bash.
#   compat-measure.sh harness            Builds the compat harness and prints its path.
#   compat-measure.sh signals            Fails when SIGINT or SIGQUIT is ignored here.
#   compat-measure.sh show-failures CORPUS SHELL NAME...
#                                        Runs the named Set::Case cases of CORPUS with
#                                        SHELL, and prints the difference of each.
#   compat-measure.sh run-complete OUTPUT COMMAND...
#                                        Runs COMMAND with its output in OUTPUT, and
#                                        once more when the output has no total line.
#   compat-measure.sh with-limit SECONDS COMMAND...
#                                        Runs COMMAND, and stops it and its child
#                                        processes after SECONDS.
#
# The gates: patched brush passes each case that pristine brush passes, and
# both lucash modes pass each case that patched brush passes. A case that
# regresses runs two more times before it fails a gate. The cases of each
# compat patch pass on patched brush and on both lucash modes.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

# shellcheck source=scripts/lucash/compat-lib.sh
source scripts/lucash/compat-lib.sh

readonly goal_percent=95
readonly shells=(pristine brush lucash lucash-posix)
readonly gates=("pristine brush" "brush lucash" "brush lucash-posix")
readonly measure_dir=${compat_work}/measure
readonly run_limit_seconds=${COMPAT_RUN_LIMIT:-600}

gate_failures=0

command_score() {
  local file=$1
  local total
  total=$(awk -F'\t' '$1 == "total" { print $2 }' "${file}")
  [[ -n "${total}" ]] || die "${file} has no total line, so the harness stopped before the end"
  echo "$(awk -F'\t' '$1 == "pass"' "${file}" | wc -l | tr -d ' ') ${total}"
}

command_regressions() {
  local first=$1
  local second=$2
  LC_ALL=C comm -23 \
    <(awk -F'\t' '$1 == "pass" { print $2 "\t" $3 }' "${first}" | LC_ALL=C sort -u) \
    <(awk -F'\t' '$1 == "pass" { print $2 "\t" $3 }' "${second}" | LC_ALL=C sort -u)
}

command_areas() {
  awk -F'\t' '
    $1 == "total" { next }
    { cases[$2]++ }
    $1 != "pass" { failing[$2]++ }
    END { for (set in failing) printf "%d\t%s\t%d\n", failing[set], set, cases[set] }
  ' "$1" | LC_ALL=C sort -t $'\t' -k1,1nr -k2,2 | awk -F'\t' '{ printf "| %s | %d | %d |\n", $2, $1, $3 }'
}

stop_tree() {
  local process=$1
  local child
  for child in $(pgrep -P "${process}" || true); do
    stop_tree "${child}"
  done
  kill -KILL "${process}" 2>/dev/null || true
}

watch_process() {
  local limit=$1
  local pid_file=$2
  local stopped_file=$3
  local waited=0
  while ((waited < limit)); do
    sleep 1
    waited=$((waited + 1))
  done
  if [[ ! -s "${pid_file}" ]]; then
    return
  fi
  touch "${stopped_file}"
  stop_tree "$(cat "${pid_file}")"
}

with_limit() {
  local limit=$1
  shift
  local pid_file="${scratch}/limit.pid"
  local stopped_file="${scratch}/limit.stopped"
  rm -f "${pid_file}" "${stopped_file}"
  watch_process "${limit}" "${pid_file}" "${stopped_file}" &
  local watchdog=$!
  local status=0
  (
    echo "${BASHPID}" >"${pid_file}"
    exec "$@"
  ) || status=$?
  kill "${watchdog}" 2>/dev/null || true
  wait "${watchdog}" 2>/dev/null || true
  if [[ -f "${stopped_file}" ]]; then
    echo "error: the command ran for more than ${limit} seconds, so it stopped: $*" >&2
    return 1
  fi
  return "${status}"
}

command_signals() {
  local name
  for name in INT QUIT; do
    if [[ "$(perl -e "print \$SIG{${name}} // ''")" == "IGNORE" ]]; then
      die "SIG${name} is ignored in this process, so the cases with ${name} traps would run in a wrong setup. Run the measurement from a shell in the foreground, not from a command started with &."
    fi
  done
}

percent() {
  awk -v part="$1" -v whole="$2" 'BEGIN { printf "%.1f%%", 100 * part / whole }'
}

shell_label() {
  case "$1" in
    pristine) echo "pristine brush $(short "$(pin_commit)")" ;;
    brush) echo "patched brush" ;;
    lucash) echo "lucash" ;;
    lucash-posix) echo "lucash --posix-bash" ;;
  esac
}

set_shell_arguments() {
  case "$1" in
    pristine) shell_arguments=(--brush-path "${pristine_shell}") ;;
    brush) shell_arguments=(--brush-path "$(compat_target_dir)/debug/brush") ;;
    lucash) shell_arguments=(--brush-path "$(compat_target_dir)/debug/lucash") ;;
    lucash-posix) shell_arguments=(--brush-path "$(compat_target_dir)/debug/lucash" --brush-args=--posix-bash) ;;
  esac
}

extract_baseline() {
  local commit
  commit=$(git rev-parse "$(queue_get baseline.commit)^{commit}")
  local folder="${PWD}/${compat_work}/corpus/${commit}"
  if [[ ! -d "${folder}/${compat_cases_dir}" ]]; then
    mkdir -p "${folder}"
    git archive "${commit}" "${compat_cases_dir}" brush-shell/tests/utils | tar -x -C "${folder}"
  fi
  echo "${folder}/${compat_cases_dir}"
}

run_harness() {
  local corpus=$1
  local shell=$2
  shift 2
  set_shell_arguments "${shell}"
  with_limit "${run_limit_seconds}" "${harness}" --bash-path "${oracle}" --format outcomes \
    --test-cases-path "${corpus}" "${shell_arguments[@]}" "$@" 2>>"${measure_dir}/harness.log" || true
}

# Runs "$@" with its output in the file $1. A run whose output has no total line runs once
# more, after the end of the harness log; a second such run ends the measurement.
run_complete() {
  local output=$1
  shift
  local round
  for round in 1 2; do
    "$@" >"${output}" || true
    if awk -F'\t' '$1 == "total" { found = 1 } END { exit !found }' "${output}"; then
      return
    fi
    echo "measure: the run stopped before the end, round ${round} of 2: $*" >&2
    tail -n 20 "${measure_dir}/harness.log" >&2 2>/dev/null || true
  done
  die "the run stopped twice before the end: $*"
}

measure_corpus() {
  local name=$1
  local corpus=$2
  local shell
  mkdir -p "${measure_dir}/${name}"
  for shell in "${shells[@]}"; do
    echo "measure: ${name} corpus, $(shell_label "${shell}")" >&2
    run_complete "${measure_dir}/${name}/${shell}.tsv" run_harness "${corpus}" "${shell}"
  done
}

rerun_cases() {
  local corpus=$1
  local shell=$2
  local names=$3
  local filters=()
  local set_name case_name
  if [[ ! -s "${names}" ]]; then
    return
  fi
  while IFS=$'\t' read -r set_name case_name; do
    filters+=("${set_name}::${case_name}")
  done <"${names}"
  run_complete "${scratch}/rerun.tsv" run_harness "${corpus}" "${shell}" --exact "${filters[@]}"
  awk -F'\t' '$1 == "pass" { print $2 "\t" $3 }' "${scratch}/rerun.tsv" | LC_ALL=C sort -u
}

stable_regressions() {
  local corpus=$1
  local first=$2
  local second=$3
  local candidates=$4
  local stable=${candidates}
  local round
  for round in 1 2; do
    if [[ ! -s "${stable}" ]]; then
      break
    fi
    rerun_cases "${corpus}" "${first}" "${stable}" >"${stable}.first-${round}"
    rerun_cases "${corpus}" "${second}" "${stable}" >"${stable}.second-${round}"
    LC_ALL=C comm -23 <(LC_ALL=C comm -12 "${stable}" "${stable}.first-${round}") "${stable}.second-${round}" >"${stable}.${round}"
    stable="${stable}.${round}"
  done
  cat "${stable}"
}

check_gate() {
  local name=$1
  local corpus=$2
  local first=$3
  local second=$4
  local candidates="${measure_dir}/${name}/regressions-${first}-${second}"
  command_regressions "${measure_dir}/${name}/${first}.tsv" "${measure_dir}/${name}/${second}.tsv" >"${candidates}"
  if [[ ! -s "${candidates}" ]]; then
    return
  fi
  local regressions
  regressions=$(stable_regressions "${corpus}" "${first}" "${second}" "${candidates}")
  if [[ -z "${regressions}" ]]; then
    echo "gate: $(shell_label "${second}") differs from $(shell_label "${first}") only in flaky cases" >&2
    return
  fi
  echo "error: $(shell_label "${second}") fails cases that $(shell_label "${first}") passes (${name} corpus):" >&2
  sed 's/\t/::/; s/^/  /' <<<"${regressions}" >&2
  gate_failures=$((gate_failures + 1))
}

still_failing() {
  local corpus=$1
  local shell=$2
  local remaining=$3
  local round
  for round in 1 2; do
    if [[ ! -s "${remaining}" ]]; then
      break
    fi
    rerun_cases "${corpus}" "${shell}" "${remaining}" >"${remaining}.pass-${round}"
    LC_ALL=C comm -23 "${remaining}" "${remaining}.pass-${round}" >"${remaining}.${round}"
    remaining="${remaining}.${round}"
  done
  cat "${remaining}"
}

report_failing() {
  local failing=$1
  local message=$2
  if [[ -z "${failing}" ]]; then
    return
  fi
  sed 's/\t/::/; s/^/  /' <<<"${failing}" >&2
  echo "error: ${message}" >&2
  gate_failures=$((gate_failures + 1))
}

command_show_failures() {
  local corpus=$1
  local shell=$2
  shift 2
  local log="${scratch}/show-failures.log"
  local status=0
  with_limit "${run_limit_seconds}" "$(compat_harness)" --bash-path "$(compat_oracle)" \
    --test-cases-path "${corpus}" --brush-path "${shell}" --exact "$@" >"${log}" 2>&1 || status=$?
  grep -E '^ *\* Test case|DIFFERS|mismatch|^ +[-+] ' "${log}" || true
  if grep -qE '^[1-9][0-9]* test case\(s\) ran:' "${log}"; then
    return
  fi
  echo "show-failures: the harness ran no case to its end (status ${status}):"
  tail -n 20 "${log}"
}

check_patch_cases() {
  local shell failing
  if [[ -z "$(find "${queue_dir}" -name cases.yaml -print -quit)" ]]; then
    return
  fi
  for shell in brush lucash lucash-posix; do
    failing="${measure_dir}/patch-cases-${shell}"
    run_complete "${failing}.tsv" run_harness "${PWD}/${queue_dir}" "${shell}"
    awk -F'\t' '$1 == "fail" { print $2 "\t" $3 }' "${failing}.tsv" | LC_ALL=C sort -u >"${failing}"
    local remaining
    remaining=$(still_failing "${PWD}/${queue_dir}" "${shell}" "${failing}")
    if [[ "${shell}" == brush && -n "${remaining}" ]]; then
      local names=() set_name case_name
      while IFS=$'\t' read -r set_name case_name; do
        names+=("${set_name}::${case_name}")
      done <<<"${remaining}"
      command_show_failures "${PWD}/${queue_dir}" "$(compat_target_dir)/debug/brush" "${names[@]}" >&2
    fi
    report_failing "${remaining}" "$(shell_label "${shell}") fails the cases above of the compat patches"
  done
}

command_missing() {
  local outcomes=$1
  awk '{ i = index($0, "::"); print substr($0, 1, i - 1) "\t" substr($0, i + 2) }' | LC_ALL=C sort -u |
    LC_ALL=C comm -23 - <(awk -F'\t' '$1 == "pass" || $1 == "skip" { print $2 "\t" $3 }' "${outcomes}" | LC_ALL=C sort -u)
}

check_affected_cases() {
  local outcomes="${measure_dir}/current/brush.tsv"
  local missing="${measure_dir}/affected-missing"
  local id
  while IFS= read -r id; do
    patch_get_all "${id}" case
  done < <(series_ids) | command_missing "${outcomes}" >"${missing}"
  report_failing "$(still_failing "${PWD}/${compat_cases_dir}" brush "${missing}")" \
    "patched brush does not pass the cases above, which compat patches name"
}

score_row() {
  local shell=$1
  local cell name passes total
  cell="| $(shell_label "${shell}") |"
  for name in baseline current; do
    read -r passes total < <(command_score "${measure_dir}/${name}/${shell}.tsv")
    cell+=" ${passes} of ${total} ($(percent "${passes}" "${total}")) |"
  done
  echo "${cell}"
}

write_score() {
  local passes total goal
  read -r passes total < <(command_score "${measure_dir}/baseline/lucash.tsv")
  goal=$(((total * goal_percent + 99) / 100))
  {
    echo "# Bash compatibility"
    echo
    echo "Oracle: $("${oracle}" --version | head -1)."
    echo "Frozen baseline: the compat cases at $(short "$(queue_get baseline.commit)"). Pin: $(short "$(pin_commit)")."
    echo
    echo "| Shell | Frozen baseline | Current suite |"
    echo "| --- | --- | --- |"
    for shell in "${shells[@]}"; do
      score_row "${shell}"
    done
    echo
    echo "Goal: ${goal_percent}% of the frozen baseline for lucash, which is ${goal} passes. lucash needs $((goal > passes ? goal - passes : 0)) more."
    echo
    echo "## Cases that lucash does not pass, by set (frozen baseline)"
    echo
    echo "| Set | Not passing | Cases |"
    echo "| --- | --- | --- |"
    command_areas "${measure_dir}/baseline/lucash.tsv"
  } >"${compat_work}/score.md"
}

command_measure() {
  command_signals
  oracle=$(compat_oracle)
  harness=$(compat_harness)
  compat_tree_shell >/dev/null
  pristine_shell=$(compat_pristine "$(pin_commit)")
  rm -rf "${measure_dir}"
  mkdir -p "${measure_dir}"
  local baseline current="${PWD}/${compat_cases_dir}" pair
  baseline=$(extract_baseline)
  measure_corpus baseline "${baseline}"
  measure_corpus current "${current}"
  for pair in "${gates[@]}"; do
    read -r -a pair_shells <<<"${pair}"
    check_gate baseline "${baseline}" "${pair_shells[@]}"
    check_gate current "${current}" "${pair_shells[@]}"
  done
  check_patch_cases
  check_affected_cases
  write_score
  sed -n '3,12p' "${compat_work}/score.md"
  echo "The full report is ${compat_work}/score.md."
  if ((gate_failures > 0)); then
    exit 1
  fi
}

oracle=""
harness=""
pristine_shell=""
shell_arguments=()

case "${1:-}" in
  "") command_measure ;;
  score) command_score "$2" ;;
  regressions) command_regressions "$2" "$3" ;;
  areas) command_areas "$2" ;;
  missing) command_missing "$2" ;;
  oracle) compat_oracle ;;
  harness) compat_harness ;;
  signals) command_signals ;;
  show-failures) command_show_failures "${@:2}" ;;
  with-limit)
    shift
    with_limit "$@"
    ;;
  run-complete)
    shift
    run_complete "$@"
    ;;
  *)
    sed -n '3,28p' "$0" >&2
    exit 2
    ;;
esac
