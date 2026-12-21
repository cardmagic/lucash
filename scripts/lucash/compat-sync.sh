#!/usr/bin/env bash
#
# The sync command of compat-queue.sh. compat-queue.sh sources this file.
#
# A sync moves the pin to a new upstream commit:
#   1. It builds pristine upstream in a temporary worktree.
#   2. It runs the cases of each patch on pristine upstream. A patch whose
#      cases pass is retired, whatever code upstream uses.
#   3. It applies each kept patch to upstream in a replay worktree. On a
#      conflict, it stops until a person or an agent adapts that patch.
#   4. It merges the lucash glue with a 3-way merge, with the old pin and
#      patches as the base. Thus the tree comes again from the new upstream.
#   5. It commits a merge with upstream as the second parent, and writes a report.
# Exit status 3 means that the sync stopped for a conflict.

# shellcheck disable=SC2154

readonly sync_state=${compat_work}/sync
readonly replay_dir=${sync_state}/replay
readonly conflict_status=3

state_set() {
  printf '%s\n' "$2" >"${sync_state}/$1"
}

state_get() {
  cat "${sync_state}/$1" 2>/dev/null || true
}

state_lines() {
  grep -v '^$' "${sync_state}/$1" 2>/dev/null || true
}

state_add() {
  printf '%s\n' "$2" >>"${sync_state}/$1"
}

command_sync() {
  case "${1:-}" in
    --continue) sync_continue ;;
    --abort) sync_abort ;;
    *) sync_start "$@" ;;
  esac
}

sync_preconditions() {
  local new=$1
  local ref=$2
  local pin branch
  pin=$(pin_commit)
  git merge-base --is-ancestor "${pin}" "${new}" || die "${ref} does not contain the pin $(short "${pin}")"
  branch="upstream-sync/$(short "${new}")"
  if git rev-parse --verify --quiet "refs/heads/${branch}" >/dev/null; then
    die "the branch ${branch} exists"
  fi
  if ! (command_check >/dev/null); then
    die "the queue does not match the tree. Fix the errors of compat-queue.sh check first."
  fi
  compat_check_runner
}

sync_start() {
  local report="${compat_work}/sync-report.md"
  if [[ "${1:-}" == "--report" ]]; then
    report=$2
    shift 2
  fi
  local ref=${1:-$(upstream_ref)}
  [[ ! -d "${sync_state}" ]] || die "a sync is in progress. Run: compat-queue.sh sync --continue, or: compat-queue.sh sync --abort"
  [[ -z "$(git status --porcelain)" ]] || die "the working tree has changes. Commit or stash them first."
  local new pin
  new=$(git rev-parse --verify --quiet "${ref}^{commit}") || die "${ref} is not a commit"
  pin=$(pin_commit)
  if git merge-base --is-ancestor "${new}" "${pin}"; then
    echo "the pin $(short "${pin}") already contains ${ref} ($(short "${new}")). Nothing to do."
    return
  fi
  sync_preconditions "${new}" "${ref}"
  mkdir -p "${sync_state}"
  state_set new "${new}"
  state_set old "${pin}"
  state_set head "$(git rev-parse HEAD)"
  state_set start_branch "$(git symbolic-ref --quiet --short HEAD || git rev-parse HEAD)"
  state_set branch "upstream-sync/$(short "${new}")"
  state_set report "$(absolute "${report}")"
  state_set old_tree "$(queue_tree)"
  sort_patches_by_behavior "${new}"
  git worktree add -q --detach "${replay_dir}" "${new}"
  state_set trees "$(git rev-parse "${new}^{tree}")"
  state_set position 0
  state_set phase replay
  replay_patches
}

sort_patches_by_behavior() {
  local new=$1
  local pristine id
  : >"${sync_state}/retired"
  : >"${sync_state}/retained"
  : >"${sync_state}/adapted"
  pristine=$(compat_pristine "${new}")
  while IFS= read -r id; do
    if compat_run_cases "${patches_dir}/${id}" "${pristine}" >"${sync_state}/retire-${id}.log" 2>&1; then
      state_add retired "${id}"
      echo "retire: ${id}. Pristine upstream $(short "${new}") passes its cases."
      continue
    fi
    state_add retained "${id}"
    echo "keep: ${id}"
  done < <(series_ids)
}

current_patch() {
  sed -n "$(($(state_get position) + 1))p" "${sync_state}/retained"
}

replay_patches() {
  local id top=${PWD}
  while id=$(current_patch) && [[ -n "${id}" ]]; do
    if ! (cd "${replay_dir}" && git apply --3way --whitespace=nowarn \
      "${top}/${patches_dir}/${id}/patch.diff") >"${sync_state}/apply.log" 2>&1; then
      stop_on_patch_conflict "${id}"
    fi
    accept_patch
  done
  merge_glue
}

accept_patch() {
  local tree
  tree=$(cd "${replay_dir}" && git add -A && git write-tree)
  state_add trees "${tree}"
  state_set position $(($(state_get position) + 1))
}

stop_on_patch_conflict() {
  local id=$1
  state_set phase adapt
  state_add adapted "${id}"
  cat "${sync_state}/apply.log" >&2
  echo "the patch ${id} conflicts with upstream $(short "$(state_get new)")."
  echo "Adapt only ${id} in ${replay_dir}: keep its behavior on the new upstream code."
  echo "Then run: scripts/lucash/compat-queue.sh sync --continue"
  exit "${conflict_status}"
}

files_with_markers() {
  local folder=$1
  local files=$2
  local file
  while IFS= read -r file; do
    if [[ -n "${file}" && -f "${folder}/${file}" ]] && grep -qE '^(<<<<<<<|>>>>>>>)( |$)' "${folder}/${file}"; then
      echo "${file}"
    fi
  done <<<"${files}"
}

stop_on_markers() {
  local marked=$1
  if [[ -z "${marked}" ]]; then
    return
  fi
  echo "conflict markers remain in: $(echo "${marked}" | tr '\n' ' ')" >&2
  exit "${conflict_status}"
}

continue_adapted_patch() {
  local id changed shell last_tree
  id=$(current_patch)
  last_tree=$(tail -1 "${sync_state}/trees")
  changed=$(cd "${replay_dir}" && git add -A && git diff --cached --name-only "${last_tree}")
  stop_on_markers "$(files_with_markers "${replay_dir}" "${changed}")"
  shell=$(compat_build "$(absolute "${replay_dir}")" "${PWD}/${compat_work}/replay-build")
  if ! compat_run_cases "${patches_dir}/${id}" "${shell}" >"${sync_state}/adapt.log" 2>&1; then
    cat "${sync_state}/adapt.log" >&2
    echo "the cases of ${id} fail on the adapted tree in ${replay_dir}. Fix the patch, then run sync --continue again." >&2
    exit "${conflict_status}"
  fi
  state_set phase replay
  accept_patch
}

sync_continue() {
  [[ -d "${sync_state}" ]] || die "no sync is in progress"
  case "$(state_get phase)" in
    adapt)
      continue_adapted_patch
      replay_patches
      ;;
    glue)
      git add -A
      stop_on_markers "$(files_with_markers . "$(state_get glue_conflicts)")"
      finish_sync
      ;;
    *) die "the sync state is not complete. Run: compat-queue.sh sync --abort" ;;
  esac
}

merge_glue() {
  local head new_tree merged status=0
  head=$(state_get head)
  new_tree=$(tail -1 "${sync_state}/trees")
  merged=$(git merge-tree --write-tree --name-only --merge-base="$(state_get old_tree)" \
    "$(git rev-parse "${head}^{tree}")" "${new_tree}") || status=$?
  ((status <= 1)) || die "git merge-tree failed: ${merged}"
  git switch -q -c "$(state_get branch)" "${head}"
  git merge -q --no-commit --no-ff -s ours "$(state_get new)" >/dev/null 2>&1
  git read-tree -u --reset "$(head -1 <<<"${merged}")"
  if ((status == 0)); then
    finish_sync
    return
  fi
  sed -n '2,/^$/p' <<<"${merged}" | sed '/^$/d' | sort -u >"${sync_state}/glue_conflicts"
  state_set phase glue
  echo "the lucash glue conflicts with upstream $(short "$(state_get new)") in: $(tr '\n' ' ' <"${sync_state}/glue_conflicts")"
  echo "Fix these files on the branch $(state_get branch): take the upstream text, then add the glue again."
  echo "Then run: scripts/lucash/compat-queue.sh sync --continue"
  exit "${conflict_status}"
}

retire_patch() {
  local id=$1
  local new=$2
  if [[ -d "${patches_dir}/${id}" ]]; then
    [[ ! -e "${retired_dir}/${id}" ]] || die "the folder ${retired_dir}/${id} exists"
    mkdir -p "${retired_dir}"
    mv "${patches_dir}/${id}" "${retired_dir}/${id}"
    rm -f "${retired_dir}/${id}/patch.diff"
  fi
  git config -f "${retired_dir}/${id}/patch.ini" patch.retiredBy "${new}"
}

drop_retired_dependencies() {
  local id=$1
  local retired
  while IFS= read -r retired; do
    git config -f "${patches_dir}/${id}/patch.ini" --unset-all patch.depends "^${retired}\$" || true
  done < <(state_lines retired)
}

update_queue_files() {
  local new id position=1
  new=$(state_get new)
  git config -f "${queue_file}" upstream.commit "${new}"
  while IFS= read -r id; do
    retire_patch "${id}" "${new}"
  done < <(state_lines retired)
  : >"${series_file}"
  while IFS= read -r id; do
    git diff --full-index --binary "$(sed -n "${position}p" "${sync_state}/trees")" \
      "$(sed -n "$((position + 1))p" "${sync_state}/trees")" >"${patches_dir}/${id}/patch.diff"
    git config -f "${patches_dir}/${id}/patch.ini" patch.base "${new}"
    drop_retired_dependencies "${id}"
    echo "${id}" >>"${series_file}"
    position=$((position + 1))
  done < <(state_lines retained)
}

list_patches() {
  local list=$1
  local id
  if [[ -z "$(state_lines "${list}")" ]]; then
    echo "- none"
    return
  fi
  while IFS= read -r id; do
    echo "- \`${id}\`: $(git config -f "$(case_folder "${id}")/patch.ini" --get patch.behavior || true)"
  done < <(state_lines "${list}")
}

list_files() {
  local file
  if [[ ! -s "$1" ]]; then
    echo "- none"
    return
  fi
  while IFS= read -r file; do
    echo "- \`${file}\`"
  done <"$1"
}

write_report() {
  local old new count
  old=$(state_get old)
  new=$(state_get new)
  count=$(git rev-list --count "${old}..${new}")
  {
    echo "# Upstream sync: brush $(short "${old}") to $(short "${new}")"
    echo
    echo "Upstream brush moves from \`$(short "${old}")\` to \`$(short "${new}")\`. Upstream commits in the merge: ${count}."
    echo "The tree comes again from the new upstream, the kept patches, and the lucash glue."
    echo
    echo "## Retired patches: pristine upstream passes their cases"
    echo
    list_patches retired
    echo
    echo "## Kept patches: replayed on the new upstream"
    echo
    list_patches retained
    echo
    echo "## Adapted patches: the replay had a conflict"
    echo
    list_patches adapted
    echo
    echo "## Glue conflicts"
    echo
    list_files "${sync_state}/glue_conflicts"
  } >"$(state_get report)"
}

finish_sync() {
  local new report
  new=$(state_get new)
  report=$(state_get report)
  update_queue_files
  git add -A
  mkdir -p "$(dirname "${report}")"
  write_report
  {
    echo "chore: merge upstream brush $(short "${new}")"
    echo
    sed -n '3,$p' "${report}"
  } >"${sync_state}/message"
  git commit -q -F "${sync_state}/message"
  git worktree remove --force "${replay_dir}"
  rm -rf "${sync_state}"
  echo "merged upstream $(short "${new}") on the branch $(git symbolic-ref --short HEAD). The report is ${report}."
}

sync_abort() {
  [[ -d "${sync_state}" ]] || die "no sync is in progress"
  local branch start
  branch=$(state_get branch)
  start=$(state_get start_branch)
  git worktree remove --force "${replay_dir}" 2>/dev/null || true
  if [[ "$(git symbolic-ref --quiet --short HEAD || true)" == "${branch}" ]]; then
    git reset -q --hard
    git switch -q "${start}" 2>/dev/null || git switch -q --detach "${start}"
    git branch -q -D "${branch}"
  fi
  rm -rf "${sync_state}"
  git worktree prune
  echo "the sync stopped. HEAD is $(short HEAD)."
}
