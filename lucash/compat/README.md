# The compat patch queue

Lucash ships fixes of bash behavior before upstream brush has them. Each fix is
a small patch on top of upstream brush. When upstream gets the same behavior,
the upstream sync finds it and retires the patch, also when upstream uses
different code.

## Three layers

The brush files of the tree have three layers, in this order:

1. **Upstream brush.** `queue.ini` pins one upstream commit (`upstream.commit`).
2. **Compat patches.** Each patch fixes one bash behavior. Each patch has a
   folder in `patches/`, and `series` gives the order of the patches.
3. **Lucash glue.** The typing, the runtime, and the hooks of lucash.

`scripts/lucash/compat-queue.sh check` makes sure that the brush files are the
pin, plus each patch in series order, plus the glue. The glue must not change a
line of a patch. Each layer has its own budget:

| Layer | Budget | Checked by |
| --- | --- | --- |
| Lucash glue | 50 added lines for each brush file, 1,500 in all | `scripts/lucash/check-fork-diff.sh` |
| Compat patches | 300 added lines for each patch, 12,000 in all, not with compat case files | `scripts/lucash/compat-queue.sh check` |

A change to a budget needs a review. Do not change a budget to make a check pass.

## A patch folder

| File | Contents |
| --- | --- |
| `patch.diff` | The change to brush files. It applies to the pin and the patches before it. It changes no lucash path. |
| `patch.ini` | The metadata, in the syntax of `git config`. See the next table. |
| `cases.yaml` | The permanent regression cases, in the format of the compat cases. Bash passes them, and pristine brush at the pin fails them. They have no `known_failure` or `skip` marker. |

| Key of `patch.ini` | Required | Value |
| --- | --- | --- |
| `patch.behavior` | yes | The bash behavior that the patch gives, in one sentence. |
| `patch.reason` | yes | Why lucash needs the behavior before upstream has it. |
| `patch.base` | yes | The upstream commit that `patch.diff` applies to. It is always the pin. `record` and `sync` set it. |
| `patch.case` | no, one or more | An upstream compat case that the patch makes pass, as `Set::Case`. `record` adds each case whose `known_failure` marker the patch removes. |
| `patch.depends` | no, one or more | A patch that must come earlier in the series. |
| `patch.upstreamPr` | no | The upstream pull request for the same behavior. |

Read a value with `git config -f patch.ini --get patch.reason`. Write a value
with `git config -f patch.ini patch.reason "text"`.

## Add a patch

1. Run `scripts/lucash/compat-queue.sh new ID`. Use lowercase letters, digits,
   and hyphens for the ID, such as `nameref-array-element`.
2. Write the cases in `cases.yaml` first. Copy each upstream case that the patch
   fixes, without its marker, and add cases for the edges of the behavior.
3. Run `scripts/lucash/compat-queue.sh test ID`. The cases must fail.
4. Fix the behavior in the brush crates. Do not change an expected result.
   Remove the `known_failure` marker of each upstream case that passes now.
5. Write `patch.behavior` and `patch.reason` in `patch.ini`.
6. Run `scripts/lucash/compat-queue.sh record ID`. The command:
   - writes `patch.diff` from the brush changes since `HEAD`,
   - sets `patch.base`, and adds a `patch.case` for each removed marker,
   - makes sure that the cases pass on this tree and that pristine brush fails
     at least one of them,
   - adds the ID to the end of `series`.
7. Commit the brush change and the patch folder together, then run `just check`.

To change the last patch of the series, change the brush files, then run
`record` with its ID again. `record` cannot change a patch that is not the last
one. A patch must not need the glue: `record` stops when the change does not
apply to the pin and the patches.

To fix a patch that is not the last:

1. Add a case for the fix to the `cases.yaml` of the patch. A case for a bug that
   the patch itself had may pass on pristine brush: it guards the patch, and the
   patch keeps the cases that pristine brush fails.
2. Change the brush files.
3. Run `scripts/lucash/compat-queue.sh absorb ID`. It adds the brush changes
   since `HEAD` to the `patch.diff` of the patch, and refreshes the series.
   When a later patch changes the same lines, `absorb` stops and keeps the
   patch as it was.
4. Run `just compat-patch ID`, and commit.

## Combine patches from two branches

Two branches can each add patches to the same pin. After a merge of the two
branches, put the patches of both in `series`. A patch can then fail to apply,
because its context comes from the other branch. Run
`scripts/lucash/compat-queue.sh refresh`. It applies each patch again to the
pin and the patches before it with a 3-way apply, and writes each `patch.diff`
again. When two patches change the same lines, `refresh` stops and names the
patch. Apply that patch by hand, then record it again.

## The upstream sync

`just upstream-sync` and the weekly `upstream-sync` workflow run
`scripts/lucash/compat-queue.sh sync upstream/main`:

1. It builds pristine upstream in a temporary worktree.
2. It runs the cases of each patch on pristine upstream. When the cases of a
   patch pass, upstream has the behavior, and the sync retires the patch.
3. It applies each kept patch to the new upstream in a replay worktree, with a
   3-way merge. When a patch conflicts, the sync stops with status 3. Adapt only
   that patch in `target/compat/sync/replay`, then run
   `compat-queue.sh sync --continue`. The sync runs the cases of the adapted
   patch again before it goes on.
4. It merges the lucash glue with a 3-way merge. The base is the old pin with
   the old patches. Thus a retired patch goes away, and the tree comes again
   from the new upstream. The sync does not revert a patch on `main`.
5. It commits a merge on the branch `upstream-sync/SHORT`, with upstream as the
   second parent, and writes `target/compat/sync-report.md`. The report lists
   the retired, kept, and adapted patches and the glue conflicts.

`compat-queue.sh sync --abort` stops a sync and returns to the start.

Merge a sync pull request with a merge commit. A squash merge drops the
upstream parent, and then `check` fails, because the pin is not the merge base
of `HEAD` and `upstream/main`.

A retired patch moves to `retired/`. Its `cases.yaml` stays and runs in each
measurement, so a later upstream change cannot break the behavior silently.

## The measurement

`just compat-score` runs `scripts/lucash/compat-measure.sh`. It measures real
behavior, not the markers of the case files. It runs four shells against the
same bash, which `oracle.bash` in `queue.ini` pins:

- pristine brush at the pin,
- patched brush,
- `lucash`,
- `lucash --posix-bash`.

The measurement needs the pinned bash. `just` takes the bash of Homebrew when
Homebrew is installed, and otherwise the first `bash` on `PATH`. If that bash is
not the pinned version, the measurement stops. Then set `BASH_PATH` to a bash of
the pinned version, for example `BASH_PATH=/opt/bash-5.3/bin/bash just ci`.
`just ci` runs the measurement, so it needs that bash too.

It runs two corpora: the frozen baseline (the compat cases at
`baseline.commit`) and the current suite of the tree. The score is the cases
that pass, divided by all cases. A skipped case does not pass. A change of a
case file cannot make the frozen score better.

The measurement fails when:

- patched brush fails a case that pristine brush passes,
- `lucash` or `lucash --posix-bash` fails a case that patched brush passes,
- a shell fails a case of a compat patch,
- patched brush fails a case that a `patch.case` names.

A case that regresses runs two more times before it fails the gate, because
some cases are slow or timing-dependent. A run that takes more than 10 minutes
stops, and runs one more time.
