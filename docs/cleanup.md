# Retention cleanup dry run

`inner-loop-cleanup` reports retained task artifacts without deleting anything.
It is an operator-only diagnostic. The command rejects `--apply`; deletion is
not implemented.

## Usage

```sh
cabal run inner-loop-cleanup -- \
  --workspace-root /var/lib/inner-loop-helper \
  --ttl-days 30
```

`--workspace-root` defaults to `INNER_LOOP_HELPER_WORKSPACE_ROOT` when the flag is
omitted. `--ttl-days` defaults to 30 and must be between 1 and 36500.

The report contains:

```text
cleanup dry run: mode=dry-run deletion_authorized=false root=/var/lib/inner-loop-helper
ttl_days=30 cutoff=... age_source=resume_state_mtime
CANDIDATE task=task-... generation=1 state_mtime=...
SKIP task=task-... reason=not_old_enough
summary: candidates=1 skipped=1 errors=no
```

## Safety boundary

A candidate is not permission to delete. Task discovery includes workspace,
state, and session entries, so an orphan with a missing workspace is reported.
The command reports a task as a candidate only when the helper state shows a stopped generation, no pending stop,
claim, fence, or launch marker, a valid launch record and session directory, and
an old enough observed state-file timestamp.

The observed age uses the resume-state file modification time. That timestamp is
not a durable stop record and is not used by any deletion path.

The command reads only helper metadata. It does not read workspace contents,
session contents, prompts, or logs. A symlink, special file, invalid JSON, future
timestamp, inconsistent state, or inspection error is excluded and reported.

Exit status is `0` for a completed report, `1` for inspection errors, and `2` for
usage errors.
