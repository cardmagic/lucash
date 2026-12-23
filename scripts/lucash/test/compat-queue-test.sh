#!/usr/bin/env bash
#
# Tests for scripts/lucash/compat-queue.sh. Each test makes a small upstream
# repository and a lucash clone with glue, then runs the script in the clone.
# A fake build copies brush-core/src/lib.rs, and a fake case runner looks for
# each "# expect:" line of the cases in that copy.

set -euo pipefail

repo_root=$(cd "$(dirname "$0")/../../.." && pwd)
readonly repo_root

# shellcheck source=scripts/lucash/test/assert.sh
source "${repo_root}/scripts/lucash/test/assert.sh"

work=""
pin=""

replace_line() {
  local file=$1
  local old=$2
  local new=$3
  awk -v old="${old}" -v new="${new}" '$0 == old { print new; next } { print }' "${file}" >"${file}.tmp"
  mv "${file}.tmp" "${file}"
}

make_fake_tools() {
  mkdir -p "${work}/bin"
  cat >"${work}/bin/build" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
mkdir -p "$2"
cp "$1/brush-core/src/lib.rs" "$2/shell"
echo "$2/shell"
EOF
  cat >"${work}/bin/run-cases" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
while IFS= read -r expected; do
  grep -qxF "${expected}" "$2" || exit 1
done < <(sed -n 's/^ *# expect: //p' "$1"/*.yaml)
EOF
  chmod +x "${work}/bin/build" "${work}/bin/run-cases"
  export COMPAT_BUILD="${work}/bin/build"
  export COMPAT_RUN_CASES="${work}/bin/run-cases"
}

make_upstream() {
  git init -q -b main "${work}/upstream"
  cd "${work}/upstream"
  mkdir -p brush-core/src brush-shell/tests/cases/compat
  seq -f 'line %g' 1 30 >brush-core/src/lib.rs
  cat >brush-shell/tests/cases/compat/sample.yaml <<'EOF'
name: "Sample"
cases:
  - name: "First case"
    stdin: |
      echo one

  - name: "Second case"
    known_failure: true # TODO(sample): a reason
    stdin: |
      echo two
EOF
  echo /target >.gitignore
  git add -A
  git commit -qm "upstream one"
  pin=$(git rev-parse HEAD)
}

make_lucash() {
  git clone -q "${work}/upstream" "${work}/lucash"
  cd "${work}/lucash"
  git remote rename origin upstream
  mkdir -p scripts lucash/compat
  cp -R "${repo_root}/scripts/lucash" scripts/lucash
  replace_line brush-core/src/lib.rs "line 2" "line 2 glue"
  git config -f lucash/compat/queue.ini upstream.commit "${pin}"
  git config -f lucash/compat/queue.ini baseline.commit "${pin}"
  git config -f lucash/compat/queue.ini oracle.bash 5.3
  : >lucash/compat/series
  git add -A
  git commit -qm "lucash glue"
}

setup() {
  work=$(mktemp -d)
  export GIT_CONFIG_GLOBAL=/dev/null
  export GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  make_fake_tools
  make_upstream
  make_lucash
}

teardown() {
  cd /
  rm -rf "${work}"
}

write_cases() {
  local id=$1
  local line=$2
  cat >"lucash/compat/patches/${id}/cases.yaml" <<EOF
name: "${id}"
cases:
  - name: "line ${line} is fixed"
    # expect: line ${line} fixed
    stdin: |
      echo ${line}
EOF
}

add_patch() {
  local id=$1
  local line=$2
  local folder="lucash/compat/patches/${id}"
  replace_line brush-core/src/lib.rs "line ${line}" "line ${line} fixed"
  mkdir -p "${folder}"
  git diff --full-index HEAD -- brush-core >"${folder}/patch.diff"
  git config -f "${folder}/patch.ini" patch.behavior "line ${line} is fixed"
  git config -f "${folder}/patch.ini" patch.reason "a test needs line ${line}"
  git config -f "${folder}/patch.ini" patch.base "${pin}"
  write_cases "${id}" "${line}"
  echo "${id}" >>lucash/compat/series
  git add -A
  git commit -qm "patch ${id}"
}

commit_upstream() {
  local message=$1
  (cd "${work}/upstream" && git commit -qam "${message}" && git rev-parse HEAD)
}

queue() {
  scripts/lucash/compat-queue.sh "$@"
}

line_of() {
  sed -n "${1}p" brush-core/src/lib.rs
}

test_tree_applies_the_patches_to_the_pin() {
  add_patch beta 10
  run queue tree
  assert_status 0
  local text
  text=$(git show "${output}:brush-core/src/lib.rs")
  assert_contains "${text}" "line 10 fixed"
  assert_not_contains "${text}" "glue"
}

test_check_passes_for_a_queue_that_matches_the_tree() {
  add_patch beta 10
  run queue check
  assert_status 0
  assert_contains "${output}" "1 patch"
}

test_check_passes_with_empty_patch_and_retired_folders() {
  mkdir -p lucash/compat/patches lucash/compat/retired
  run queue check
  assert_status 0
}

test_check_fails_when_the_tree_lacks_a_patch() {
  add_patch beta 10
  replace_line brush-core/src/lib.rs "line 10 fixed" "line 10"
  run queue check
  assert_status 1
  assert_contains "${output}" "brush-core/src/lib.rs"
}

test_check_fails_when_glue_changes_a_patched_line() {
  add_patch beta 10
  replace_line brush-core/src/lib.rs "line 10 fixed" "line 10 fixed glue"
  run queue check
  assert_status 1
  assert_contains "${output}" "brush-core/src/lib.rs"
}

test_check_fails_when_a_patch_does_not_apply() {
  add_patch beta 10
  replace_line lucash/compat/patches/beta/patch.diff " line 9" " line 9 changed"
  run queue check
  assert_status 1
  assert_contains "${output}" "beta"
}

test_check_fails_when_the_cases_have_a_marker() {
  add_patch beta 10
  echo "    known_failure: true" >>lucash/compat/patches/beta/cases.yaml
  run queue check
  assert_status 1
  assert_contains "${output}" "known_failure"
}

test_check_fails_for_a_patch_folder_outside_the_series() {
  add_patch beta 10
  : >lucash/compat/series
  run queue check
  assert_status 1
  assert_contains "${output}" "series"
}

test_check_fails_for_a_missing_reason() {
  add_patch beta 10
  git config -f lucash/compat/patches/beta/patch.ini --unset patch.reason
  run queue check
  assert_status 1
  assert_contains "${output}" "reason"
}

test_check_fails_for_a_dependency_that_is_not_earlier_in_the_series() {
  add_patch beta 10
  git config -f lucash/compat/patches/beta/patch.ini patch.depends alpha
  run queue check
  assert_status 1
  assert_contains "${output}" "alpha"
}

test_check_fails_when_a_patch_is_over_its_budget() {
  mkdir -p lucash/compat/patches/big
  seq 1 301 >brush-core/src/big.rs
  git add -N brush-core/src/big.rs
  git diff --full-index HEAD -- brush-core >lucash/compat/patches/big/patch.diff
  git config -f lucash/compat/patches/big/patch.ini patch.behavior "a big change"
  git config -f lucash/compat/patches/big/patch.ini patch.reason "a test"
  git config -f lucash/compat/patches/big/patch.ini patch.base "${pin}"
  write_cases big 1
  echo big >>lucash/compat/series
  run queue check
  assert_status 1
  assert_contains "${output}" "300"
}

test_check_fails_when_the_pin_is_not_the_merge_base() {
  (cd "${work}/upstream" && echo more >>README.md && git add README.md && git commit -qm two)
  git fetch -q upstream
  git merge -q --no-edit upstream/main
  run queue check
  assert_status 1
  assert_contains "${output}" "pin"
}

test_fork_diff_counts_the_glue_and_not_the_patches() {
  add_patch alpha 20
  add_patch beta 10
  run scripts/lucash/check-fork-diff.sh
  assert_status 0
  assert_contains "${output}" "adds 1 lines"
}

test_fork_diff_counts_a_glue_line_that_is_not_in_a_patch() {
  add_patch beta 10
  replace_line brush-core/src/lib.rs "line 25" "line 25 glue"
  run scripts/lucash/check-fork-diff.sh
  assert_status 0
  assert_contains "${output}" "adds 2 lines"
}

test_record_writes_a_patch_from_the_working_tree() {
  run queue new beta
  assert_status 0
  replace_line brush-core/src/lib.rs "line 10" "line 10 fixed"
  replace_line brush-shell/tests/cases/compat/sample.yaml "    known_failure: true # TODO(sample): a reason" ""
  write_cases beta 10
  git config -f lucash/compat/patches/beta/patch.ini patch.behavior "line 10 is fixed"
  git config -f lucash/compat/patches/beta/patch.ini patch.reason "a test"
  run queue record beta
  assert_status 0
  assert_eq "beta" "$(cat lucash/compat/series)" "the series holds the new patch"
  assert_eq "${pin}" "$(git config -f lucash/compat/patches/beta/patch.ini patch.base)" "the base is the pin"
  assert_eq "Sample::Second case" "$(git config -f lucash/compat/patches/beta/patch.ini --get-all patch.case)" "the case comes from the removed marker"
  assert_not_contains "$(cat lucash/compat/patches/beta/patch.diff)" "lucash/compat"
  run queue check
  assert_status 0
}

test_record_stops_when_pristine_brush_does_not_build() {
  run queue new beta
  replace_line brush-core/src/lib.rs "line 10" "line 10 fixed"
  write_cases beta 10
  git config -f lucash/compat/patches/beta/patch.ini patch.behavior "line 10 is fixed"
  git config -f lucash/compat/patches/beta/patch.ini patch.reason "a test"
  cat >"${work}/bin/build-not-pristine" <<'EOF'
#!/usr/bin/env bash
if [[ $1 == */worktrees/* ]]; then exit 1; fi
exec "$(dirname "$0")/build" "$@"
EOF
  chmod +x "${work}/bin/build-not-pristine"
  local build=${COMPAT_BUILD}
  export COMPAT_BUILD="${work}/bin/build-not-pristine"
  run queue record beta
  export COMPAT_BUILD=${build}
  assert_status 1
  assert_contains "${output}" "the build of pristine brush"
  assert_not_contains "$(git worktree list)" "worktrees/"
}

test_record_stops_when_the_tree_does_not_build() {
  run queue new beta
  replace_line brush-core/src/lib.rs "line 10" "line 10 fixed"
  write_cases beta 10
  git config -f lucash/compat/patches/beta/patch.ini patch.behavior "line 10 is fixed"
  git config -f lucash/compat/patches/beta/patch.ini patch.reason "a test"
  cat >"${work}/bin/build-not-tree" <<'EOF'
#!/usr/bin/env bash
if [[ $2 == */tree ]]; then exit 1; fi
exec "$(dirname "$0")/build" "$@"
EOF
  chmod +x "${work}/bin/build-not-tree"
  local build=${COMPAT_BUILD}
  export COMPAT_BUILD="${work}/bin/build-not-tree"
  run queue record beta
  export COMPAT_BUILD=${build}
  assert_status 1
  assert_contains "${output}" "the build of the shell of this tree failed"
}

test_check_fails_for_a_retired_patch_with_no_cases() {
  add_patch alpha 20
  mkdir -p lucash/compat/retired/gone
  git config -f lucash/compat/retired/gone/patch.ini patch.retiredBy "$(git rev-parse HEAD)"
  run queue check
  assert_status 1
  assert_contains "${output}" "the retired patch gone has no cases.yaml"
}

test_target_dir_is_cargo_target_dir_or_the_target_of_the_tree() {
  local dir
  dir=$(cd "${repo_root}" && unset CARGO_TARGET_DIR && source scripts/lucash/compat-lib.sh && compat_target_dir)
  assert_eq "${repo_root}/target" "${dir}" "the target of the tree"
  dir=$(cd "${repo_root}" && export CARGO_TARGET_DIR=/elsewhere && source scripts/lucash/compat-lib.sh && compat_target_dir)
  assert_eq "/elsewhere" "${dir}" "CARGO_TARGET_DIR"
}

test_record_amends_the_last_patch_of_the_series() {
  add_patch alpha 20
  add_patch beta 10
  replace_line brush-core/src/lib.rs "line 11" "line 11 fixed"
  run queue record beta
  assert_status 0
  assert_eq $'alpha\nbeta' "$(cat lucash/compat/series)" "the series does not change"
  assert_contains "$(cat lucash/compat/patches/beta/patch.diff)" "+line 11 fixed"
  assert_contains "$(cat lucash/compat/patches/beta/patch.diff)" "+line 10 fixed"
  assert_not_contains "$(cat lucash/compat/patches/beta/patch.diff)" "line 20 fixed"
  run queue check
  assert_status 0
}

test_record_amends_a_patch_that_is_not_committed_yet() {
  queue new beta >/dev/null
  replace_line brush-core/src/lib.rs "line 10" "line 10 fixed"
  write_cases beta 10
  git config -f lucash/compat/patches/beta/patch.ini patch.behavior "line 10 is fixed"
  git config -f lucash/compat/patches/beta/patch.ini patch.reason "a test"
  queue record beta >/dev/null
  replace_line brush-core/src/lib.rs "line 11" "line 11 fixed"
  run queue record beta
  assert_status 0
  assert_not_contains "${output}" "line count"
  assert_contains "$(cat lucash/compat/patches/beta/patch.diff)" "+line 10 fixed"
  assert_contains "$(cat lucash/compat/patches/beta/patch.diff)" "+line 11 fixed"
  assert_eq "beta" "$(cat lucash/compat/series)" "the series holds beta one time"
  run queue check
  assert_status 0
}

test_record_refuses_to_amend_a_patch_that_is_not_the_last() {
  add_patch alpha 20
  add_patch beta 10
  replace_line brush-core/src/lib.rs "line 21" "line 21 fixed"
  run queue record alpha
  assert_status 1
  assert_contains "${output}" "last"
}

test_record_refuses_a_change_on_a_glue_line() {
  queue new beta >/dev/null
  replace_line brush-core/src/lib.rs "line 2 glue" "line 2 glue fixed"
  run queue record beta
  assert_status 1
  assert_contains "${output}" "glue"
}

test_absorb_adds_a_change_to_a_patch_that_is_not_the_last() {
  add_patch alpha 20
  add_patch beta 10
  replace_line brush-core/src/lib.rs "line 22" "line 22 fixed too"
  run queue absorb alpha
  assert_status 0
  assert_contains "$(cat lucash/compat/patches/alpha/patch.diff)" "+line 22 fixed too"
  assert_not_contains "$(cat lucash/compat/patches/beta/patch.diff)" "line 22"
  run queue check
  assert_status 0
}

test_absorb_puts_back_each_patch_after_a_conflict() {
  add_patch alpha 20
  add_patch beta 24
  add_patch gamma 40
  sed -i.bak -e 's/^-line 40$/-line 40 nowhere/' -e 's/^index .*/index 0000000..0000000 100644/' \
    lucash/compat/patches/gamma/patch.diff
  rm lucash/compat/patches/gamma/patch.diff.bak
  git commit -qam "break gamma"
  replace_line brush-core/src/lib.rs "line 22" "line 22 more"
  run queue absorb alpha
  assert_status 1
  if ! git diff --quiet HEAD -- lucash/compat; then
    fail "a failed absorb left changed patch files: $(git diff --stat HEAD -- lucash/compat)"
  fi
}

test_absorb_refuses_a_change_of_a_lucash_path() {
  add_patch alpha 20
  echo "more" >>README.md
  run queue absorb alpha
  assert_status 1
  assert_contains "${output}" "no brush file changed"
}

test_refresh_rewrites_patches_that_were_recorded_apart() {
  git switch -q -c one
  add_patch alpha 20
  git switch -q -c two main
  add_patch beta 22
  git switch -q one
  git merge -q --no-edit two >/dev/null 2>&1 || true
  printf 'alpha\nbeta\n' >lucash/compat/series
  git add lucash/compat/series
  git commit -q --no-edit
  run queue check
  assert_status 1
  assert_contains "${output}" "beta"
  run queue refresh
  assert_status 0
  run queue check
  assert_status 0
}

test_refresh_stops_on_a_patch_that_conflicts_with_an_earlier_one() {
  git switch -q -c one
  add_patch alpha 20
  git switch -q -c two main
  replace_line brush-core/src/lib.rs "line 20" "line 20 other"
  mkdir -p lucash/compat/patches/beta
  git diff --full-index HEAD -- brush-core >lucash/compat/patches/beta/patch.diff
  git config -f lucash/compat/patches/beta/patch.ini patch.behavior "line 20 is other"
  git config -f lucash/compat/patches/beta/patch.ini patch.reason "a test"
  git config -f lucash/compat/patches/beta/patch.ini patch.base "${pin}"
  write_cases beta 20
  cp -R lucash/compat/patches/beta "${work}/beta"
  git checkout -q -- brush-core
  git switch -q one
  cp -R "${work}/beta" lucash/compat/patches/beta
  printf 'alpha\nbeta\n' >lucash/compat/series
  run queue refresh
  assert_status 1
  assert_contains "${output}" "the patch beta conflicts"
}

test_test_runs_the_cases_of_a_patch_on_the_tree() {
  add_patch beta 10
  run queue test beta
  assert_status 0
  replace_line brush-core/src/lib.rs "line 10 fixed" "line 10"
  run queue test beta
  assert_status 1
}

test_sync_does_nothing_when_upstream_has_no_new_commits() {
  local head
  head=$(git rev-parse HEAD)
  run queue sync upstream/main
  assert_status 0
  assert_contains "${output}" "already"
  assert_eq "${head}" "$(git rev-parse HEAD)" "HEAD does not move"
}

test_sync_retires_a_patch_by_behavior_and_keeps_the_others() {
  add_patch alpha 20
  add_patch beta 10
  local old_head new
  old_head=$(git rev-parse HEAD)
  (cd "${work}/upstream" && { seq -f 'line %g' 1 25; echo "line 20 fixed"; seq -f 'line %g' 26 27; echo "line 28 upstream"; seq -f 'line %g' 29 30; } >brush-core/src/lib.rs)
  new=$(commit_upstream "upstream fixes line 20 in another way")
  git fetch -q upstream
  run queue sync upstream/main
  assert_status 0
  assert_eq "${old_head}" "$(git rev-parse HEAD^1)" "the first parent is the old head"
  assert_eq "${new}" "$(git rev-parse HEAD^2)" "the second parent is upstream"
  assert_eq "line 2 glue" "$(line_of 2)" "the glue stays"
  assert_eq "line 10 fixed" "$(line_of 10)" "the kept patch stays"
  assert_eq "line 20" "$(line_of 20)" "the retired patch goes"
  assert_contains "$(cat brush-core/src/lib.rs)" "line 28 upstream"
  assert_eq "${new}" "$(git config -f lucash/compat/queue.ini upstream.commit)" "the pin moves"
  assert_eq "beta" "$(cat lucash/compat/series)" "the series keeps beta"
  assert_eq "${new}" "$(git config -f lucash/compat/retired/alpha/patch.ini patch.retiredBy)" "alpha is retired"
  assert_eq "${new}" "$(git config -f lucash/compat/patches/beta/patch.ini patch.base)" "beta has the new base"
  assert_eq "" "$(git status --porcelain)" "the tree is clean"
  assert_contains "$(cat target/compat/sync-report.md)" "alpha"
  run queue check
  assert_status 0
}

conflict_on_beta() {
  add_patch beta 10
  (cd "${work}/upstream" && replace_line brush-core/src/lib.rs "line 10" "line 10 upstream")
  commit_upstream "upstream changes line 10" >/dev/null
  git fetch -q upstream
}

replay_folder() {
  echo "${work}/lucash/target/compat/sync/replay"
}

test_sync_stops_on_a_conflicting_patch_and_continues_after_the_fix() {
  conflict_on_beta
  run queue sync upstream/main
  assert_status 3
  assert_contains "${output}" "beta"
  (cd "$(replay_folder)" && git show upstream/main:brush-core/src/lib.rs >brush-core/src/lib.rs)
  (cd "$(replay_folder)" && replace_line brush-core/src/lib.rs "line 10 upstream" "line 10 fixed")
  run queue sync --continue
  assert_status 0
  assert_eq "line 10 fixed" "$(line_of 10)" "the adapted patch is in the tree"
  assert_contains "$(cat target/compat/sync-report.md)" "beta"
  run queue check
  assert_status 0
}

test_sync_continue_refuses_while_conflict_markers_remain() {
  conflict_on_beta
  queue sync upstream/main >/dev/null 2>&1 || true
  run queue sync --continue
  assert_status 3
  assert_contains "${output}" "conflict"
}

test_sync_continue_refuses_an_adapted_patch_that_fails_its_cases() {
  conflict_on_beta
  queue sync upstream/main >/dev/null 2>&1 || true
  (cd "$(replay_folder)" && git show upstream/main:brush-core/src/lib.rs >brush-core/src/lib.rs)
  run queue sync --continue
  assert_status 3
  assert_contains "${output}" "beta"
}

test_sync_checks_the_oracle_before_it_writes_its_state() {
  (cd "${work}/upstream" && echo "line 31" >>brush-core/src/lib.rs)
  commit_upstream "upstream adds a line" >/dev/null
  git fetch -q upstream
  cat >"${work}/bin/old-bash" <<'EOF'
#!/bin/sh
echo "GNU bash, version 1.0.0(1)-release"
EOF
  chmod +x "${work}/bin/old-bash"
  local runner=${COMPAT_RUN_CASES}
  unset COMPAT_RUN_CASES
  BASH_PATH="${work}/bin/old-bash" run queue sync upstream/main
  export COMPAT_RUN_CASES=${runner}
  assert_status 1
  assert_contains "${output}" "pins bash"
  assert_eq "no" "$([[ -e target/compat/sync ]] && echo yes || echo no)" "no sync state is written"
}

test_sync_abort_returns_to_the_start() {
  conflict_on_beta
  local head
  head=$(git rev-parse HEAD)
  queue sync upstream/main >/dev/null 2>&1 || true
  run queue sync --abort
  assert_status 0
  assert_eq "${head}" "$(git rev-parse HEAD)" "HEAD does not move"
  assert_eq "main" "$(git symbolic-ref --short HEAD)" "the branch does not change"
  assert_not_contains "$(git worktree list)" "replay"
  assert_eq "" "$(git status --porcelain)" "the tree is clean"
}

test_sync_stops_on_a_glue_conflict_and_continues_after_the_fix() {
  (cd "${work}/upstream" && replace_line brush-core/src/lib.rs "line 2" "line 2 upstream")
  commit_upstream "upstream changes line 2" >/dev/null
  git fetch -q upstream
  run queue sync upstream/main
  assert_status 3
  assert_contains "${output}" "brush-core/src/lib.rs"
  assert_contains "$(cat brush-core/src/lib.rs)" "<<<<<<<"
  { echo "line 1"; echo "line 2 upstream glue"; seq -f 'line %g' 3 30; } >brush-core/src/lib.rs
  run queue sync --continue
  assert_status 0
  assert_eq "line 2 upstream glue" "$(line_of 2)" "the resolution is in the tree"
  assert_eq "$(git rev-parse upstream/main)" "$(git rev-parse HEAD^2)" "the merge has upstream as its second parent"
  run queue check
  assert_status 0
}

run_tests
