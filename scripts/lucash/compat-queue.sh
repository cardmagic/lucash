#!/usr/bin/env bash
#
# The compat patch queue: small fixes of bash behavior on top of upstream brush.
# lucash/compat/README.md tells how it works.
#
#   compat-queue.sh tree              Prints the tree of the pin with each patch.
#   compat-queue.sh check             Checks the queue against the working tree.
#   compat-queue.sh new ID            Makes the folder of a new patch.
#   compat-queue.sh record ID [REV]   Writes the brush changes since REV as patch ID.
#                                     For the last patch of the series, it amends it.
#   compat-queue.sh test [--shell PATH] [ID...]
#                                     Runs the cases of each patch on a shell.
#   compat-queue.sh refresh           Applies the series to the pin again with a
#                                     3-way apply, and writes each patch.diff again.
#   compat-queue.sh absorb ID         Adds the brush changes since HEAD to patch ID,
#                                     which need not be the last, then refreshes.
#   compat-queue.sh sync [--report FILE] REF
#   compat-queue.sh sync --continue | --abort
#                                     Moves the pin to REF, retires each patch
#                                     that REF makes redundant, and replays the rest.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

# shellcheck source=scripts/lucash/compat-lib.sh
source scripts/lucash/compat-lib.sh

readonly patch_line_limit=300
readonly queue_line_limit=11000
readonly id_pattern='^[a-z0-9][a-z0-9-]*$'

errors=0
queue_added_lines=0

report_error() {
  echo "error: $*" >&2
  errors=$((errors + 1))
}

plural() {
  local count=$1
  local word=$2
  if ((count == 1)); then
    echo "1 ${word}"
    return
  fi
  echo "${count} ${word}es"
}

added_lines() {
  git apply --numstat "$1" | awk -v cases="${compat_cases_dir}/" '
    $1 != "-" && index($3, cases) != 1 { sum += $1 }
    END { print sum + 0 }'
}

check_pin() {
  local pin base ref
  pin=$(pin_commit)
  if ! git cat-file -e "${pin}^{commit}" 2>/dev/null; then
    report_error "the pin ${pin} in ${queue_file} is not a commit of this repository"
    return
  fi
  if ! git merge-base --is-ancestor "${pin}" HEAD; then
    report_error "the pin ${pin} is not in the history of HEAD"
  fi
  if ! git cat-file -e "$(queue_get baseline.commit)^{commit}" 2>/dev/null; then
    report_error "the baseline commit in ${queue_file} is not a commit of this repository"
  fi
  ref=$(upstream_ref)
  if ! git rev-parse --verify --quiet "${ref}" >/dev/null; then
    echo "warning: the ref ${ref} is missing, so the pin is not compared with it" >&2
    return
  fi
  base=$(git merge-base HEAD "${ref}")
  if [[ "${base}" != "${pin}" ]]; then
    report_error "the pin $(short "${pin}") is not the merge base of HEAD and ${ref} ($(short "${base}")). Merge upstream only with compat-queue.sh sync, and merge a sync pull request with a merge commit."
  fi
}

check_series() {
  local id seen=" " folder
  while IFS= read -r id; do
    if [[ ! "${id}" =~ ${id_pattern} ]]; then
      report_error "the series has the name '${id}'. Use lowercase letters, digits, and hyphens."
    fi
    if [[ "${seen}" == *" ${id} "* ]]; then
      report_error "the series has ${id} two times"
    fi
    seen+="${id} "
  done < <(series_ids)
  if [[ ! -d "${patches_dir}" ]]; then
    return
  fi
  for folder in "${patches_dir}"/*/; do
    [[ -d "${folder}" ]] || continue
    id=$(basename "${folder}")
    if [[ "${seen}" != *" ${id} "* ]]; then
      report_error "the folder ${patches_dir}/${id} is not in the series ${series_file}"
    fi
  done
}

check_patch_files() {
  local id=$1
  local file
  for file in patch.diff patch.ini cases.yaml; do
    if [[ ! -f "${patches_dir}/${id}/${file}" ]]; then
      report_error "the patch ${id} has no ${file}"
    fi
  done
}

check_patch_metadata() {
  local id=$1
  local before=$2
  local key dependency
  for key in behavior reason; do
    if [[ -z "$(patch_get "${id}" "${key}")" ]]; then
      report_error "the patch ${id} has no ${key} in its patch.ini"
    fi
  done
  if [[ "$(patch_get "${id}" base)" != "$(pin_commit)" ]]; then
    report_error "the base of the patch ${id} is not the pin. Record the patch again, or run sync."
  fi
  while IFS= read -r dependency; do
    if [[ -n "${dependency}" && "${before}" != *" ${dependency} "* ]]; then
      report_error "the patch ${id} depends on ${dependency}, which is not earlier in the series"
    fi
  done < <(patch_get_all "${id}" depends)
}

check_cases_file() {
  local file=$1
  local label=$2
  if [[ ! -f "${file}" ]]; then
    return
  fi
  if ! grep -qE '^  - name:' "${file}"; then
    report_error "${label} has no case in ${file}"
  fi
  if grep -nE '^ *(known_failure|known_failure_platforms|skip):' "${file}" >&2; then
    report_error "${label} has a known_failure or skip marker in ${file}. A regression case must pass."
  fi
}

check_patch_paths() {
  local id=$1
  local path lucash_path
  while IFS= read -r path; do
    for lucash_path in "${lucash_paths[@]}"; do
      if [[ "${path}" == "${lucash_path}" || "${path}" == "${lucash_path}"/* ]]; then
        report_error "the patch ${id} changes ${path}, which is a lucash path. A compat patch changes only brush files."
      fi
    done
  done < <(sed -n 's|^diff --git a/\([^ ]*\) b/.*|\1|p' "${patches_dir}/${id}/patch.diff")
}

check_patches() {
  local id before=" " lines total=0
  queue_added_lines=0
  while IFS= read -r id; do
    check_patch_files "${id}"
    if [[ ! -f "${patches_dir}/${id}/patch.diff" ]]; then
      continue
    fi
    check_patch_metadata "${id}" "${before}"
    check_cases_file "${patches_dir}/${id}/cases.yaml" "the patch ${id}"
    check_patch_paths "${id}"
    lines=$(added_lines "${patches_dir}/${id}/patch.diff")
    if ((lines > patch_line_limit)); then
      report_error "the patch ${id} adds ${lines} lines. The limit for each patch is ${patch_line_limit}. Split the behavior into smaller patches."
    fi
    total=$((total + lines))
    before+="${id} "
  done < <(series_ids)
  if ((total > queue_line_limit)); then
    report_error "the compat patches add ${total} lines. The limit for the queue is ${queue_line_limit}."
  fi
  queue_added_lines=${total}
}

check_retired() {
  local folder
  if [[ ! -d "${retired_dir}" ]]; then
    return
  fi
  for folder in "${retired_dir}"/*/; do
    [[ -d "${folder}" ]] || continue
    if [[ -z "$(git config -f "${folder}patch.ini" --get patch.retiredBy || true)" ]]; then
      report_error "the retired patch ${folder} has no retiredBy in its patch.ini"
    fi
    [[ -f "${folder}cases.yaml" ]] ||
      report_error "the retired patch $(basename "${folder}") has no cases.yaml. Its cases stay as regression cases."
    check_cases_file "${folder}cases.yaml" "the retired patch $(basename "${folder}")"
  done
}

check_layers() {
  local queue=$1
  local working merged
  working=$(working_tree)
  if ! merged=$(git merge-tree --write-tree --name-only --merge-base="$(pin_commit)" "${working}" "${queue}"); then
    report_error "lucash glue changes lines of a compat patch in these files: $(echo "${merged}" | sed -n '2,/^$/p' | tr '\n' ' ')"
    return
  fi
  if [[ "${merged}" != "${working}" ]]; then
    report_error "the tree does not hold all of the compat patches. These files differ: $(git diff --name-only "${working}" "${merged}" | tr '\n' ' ')"
  fi
}

command_check() {
  local queue count
  check_pin
  check_series
  check_patches
  check_retired
  count=$(series_ids | wc -l | tr -d ' ')
  if ! queue=$(queue_tree); then
    errors=$((errors + 1))
  else
    check_layers "${queue}"
  fi
  if ((errors > 0)); then
    exit 1
  fi
  echo "compat queue: $(plural "${count}" patch) on the pin $(short "$(pin_commit)"), with ${queue_added_lines} added lines (limit ${queue_line_limit}). The tree holds each patch."
}

command_tree() {
  queue_tree
}

command_new() {
  local id=${1:-}
  [[ "${id}" =~ ${id_pattern} ]] || die "give a patch name of lowercase letters, digits, and hyphens"
  local folder="${patches_dir}/${id}"
  [[ ! -e "${folder}" ]] || die "the folder ${folder} exists"
  mkdir -p "${folder}"
  git config -f "${folder}/patch.ini" patch.behavior ""
  git config -f "${folder}/patch.ini" patch.reason ""
  printf 'name: "Compat patch %s"\ncases: []\n' "${id}" >"${folder}/cases.yaml"
  echo "made ${folder}. Write the cases that bash passes and brush fails in cases.yaml, then the behavior and the reason in patch.ini."
}

record_affected_cases() {
  local id=$1
  local before=$2
  local after=$3
  local file case_name
  while IFS= read -r file; do
    while IFS= read -r case_name; do
      if ! grep -qxF "${case_name}" < <(patch_get_all "${id}" case); then
        git config -f "${patches_dir}/${id}/patch.ini" --add patch.case "${case_name}"
      fi
    done < <(comm -23 <(git show "${before}:${file}" | marked_cases | sort) \
      <(git show "${after}:${file}" 2>/dev/null | marked_cases | sort))
  done < <(git diff --name-only "${before}" "${after}" -- "${compat_cases_dir}")
}

verify_new_cases() {
  local id=$1
  local folder="${patches_dir}/${id}"
  local tree
  tree=$(compat_tree_shell) || die "the build of the shell of this tree failed"
  if ! compat_run_cases "${folder}" "${tree}" >"${scratch}/tree-run.log" 2>&1; then
    cat "${scratch}/tree-run.log" >&2
    die "the cases of ${id} fail on the shell of this tree. Fix the behavior first."
  fi
  local pristine
  pristine=$(compat_pristine "$(pin_commit)")
  compat_check_runner
  if compat_run_cases "${folder}" "${pristine}" >/dev/null 2>&1; then
    die "the cases of ${id} pass on pristine brush at the pin. A compat patch needs a case that pristine brush fails."
  fi
}

command_record() {
  local id=${1:-}
  local revision=${2:-HEAD}
  [[ "${id}" =~ ${id_pattern} ]] || die "give a patch name of lowercase letters, digits, and hyphens"
  local before_count=""
  if grep -qxF "${id}" < <(series_ids); then
    [[ "$(series_ids | tail -1)" == "${id}" ]] || die "the series has ${id}, and it is not the last patch. Record the change as a new patch."
    before_count=$(($(series_ids | wc -l) - 1))
  fi
  local folder="${patches_dir}/${id}"
  [[ -d "${folder}" ]] || command_new "${id}" >/dev/null
  local working queue before after
  working=$(working_tree)
  git diff --full-index --binary "${revision}" "${working}" -- "${brush_pathspec[@]}" >"${scratch}/change.diff"
  [[ -s "${scratch}/change.diff" ]] || die "no brush file changed since ${revision}"
  queue=$(queue_tree_at "${revision}")
  local index="${scratch}/record-index"
  GIT_INDEX_FILE=${index} git read-tree "${queue}"
  if ! GIT_INDEX_FILE=${index} git apply --cached --whitespace=nowarn "${scratch}/change.diff" 2>"${scratch}/apply.err"; then
    die "the change does not apply to the pin and the patches, because it changes lucash glue or lines near the glue: $(cat "${scratch}/apply.err")"
  fi
  after=$(GIT_INDEX_FILE=${index} git write-tree)
  before=$(queue_tree "${before_count}")
  git diff --full-index --binary "${before}" "${after}" >"${folder}/patch.diff"
  git config -f "${folder}/patch.ini" patch.base "$(pin_commit)"
  record_affected_cases "${id}" "${before}" "${after}"
  verify_new_cases "${id}"
  if [[ -z "${before_count}" ]]; then
    echo "${id}" >>"${series_file}"
  fi
  echo "recorded ${id}: $(added_lines "${folder}/patch.diff") added lines. Commit ${folder} and ${series_file} with the brush change."
}

command_refresh() {
  local index="${scratch}/refresh-index"
  local id before after count=0
  rm -f "${index}"
  GIT_INDEX_FILE=${index} git read-tree "$(pin_commit)"
  before=$(GIT_INDEX_FILE=${index} git write-tree)
  while IFS= read -r id; do
    if ! GIT_INDEX_FILE=${index} git apply --cached --3way --whitespace=nowarn \
      "${patches_dir}/${id}/patch.diff" >"${scratch}/apply.err" 2>&1; then
      die "the patch ${id} conflicts with the patches before it: $(cat "${scratch}/apply.err"). Apply it by hand, then record it again."
    fi
    after=$(GIT_INDEX_FILE=${index} git write-tree)
    git diff --full-index --binary "${before}" "${after}" >"${patches_dir}/${id}/patch.diff"
    git config -f "${patches_dir}/${id}/patch.ini" patch.base "$(pin_commit)"
    before=${after}
    count=$((count + 1))
  done < <(series_ids)
  echo "refreshed $(plural "${count}" patch): each patch.diff applies to the pin and the patches before it."
}

command_absorb() {
  local id=${1:-}
  grep -qxF "${id}" < <(series_ids) || die "the series has no patch ${id}"
  local patch="${patches_dir}/${id}/patch.diff"
  local working
  working=$(working_tree)
  git diff --full-index --binary HEAD "${working}" -- "${brush_pathspec[@]}" >"${scratch}/absorb.diff"
  [[ -s "${scratch}/absorb.diff" ]] || die "no brush file changed since HEAD"
  rm -rf "${scratch}/absorb.backup"
  cp -R "${patches_dir}" "${scratch}/absorb.backup"
  cat "${scratch}/absorb.diff" >>"${patch}"
  if ! (command_refresh >/dev/null); then
    rm -rf "${patches_dir}"
    cp -R "${scratch}/absorb.backup" "${patches_dir}"
    die "the change conflicts with a patch after ${id}. Absorb it into a later patch, or record it as a new patch."
  fi
  echo "absorbed the brush changes since HEAD into ${id}, and refreshed the series."
}

case_folder() {
  local id=$1
  if [[ -d "${patches_dir}/${id}" ]]; then
    echo "${patches_dir}/${id}"
    return
  fi
  if [[ -d "${retired_dir}/${id}" ]]; then
    echo "${retired_dir}/${id}"
    return
  fi
  die "no patch has the name ${id}"
}

all_case_ids() {
  series_ids
  if [[ -d "${retired_dir}" ]]; then
    find "${retired_dir}" -mindepth 1 -maxdepth 1 -type d -exec basename {} \; | sort
  fi
}

command_test() {
  local shell=""
  if [[ "${1:-}" == "--shell" ]]; then
    shell=$(absolute "$2")
    shift 2
  fi
  [[ -n "${shell}" ]] || shell=$(compat_tree_shell)
  local ids=("$@") id failed=0
  if ((${#ids[@]} == 0)); then
    while IFS= read -r id; do ids+=("${id}"); done < <(all_case_ids)
  fi
  for id in "${ids[@]}"; do
    if compat_run_cases "$(case_folder "${id}")" "${shell}"; then
      echo "pass: ${id}"
      continue
    fi
    echo "fail: ${id}"
    failed=$((failed + 1))
  done
  if ((failed > 0)); then
    exit 1
  fi
}

# shellcheck source=scripts/lucash/compat-sync.sh
source scripts/lucash/compat-sync.sh

main() {
  local command=${1:-}
  shift || true
  case "${command}" in
    tree) command_tree ;;
    check) command_check ;;
    new) command_new "$@" ;;
    record) command_record "$@" ;;
    test) command_test "$@" ;;
    refresh) command_refresh ;;
    absorb) command_absorb "$@" ;;
    sync) command_sync "$@" ;;
    *)
      sed -n '6,21p' "$0" >&2
      exit 2
      ;;
  esac
}

main "$@"
