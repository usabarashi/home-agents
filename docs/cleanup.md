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
ttl_days=30 cutoff=... age_source=resume_stopped_at
CANDIDATE task=task-... generation=1 stopped_at=...
SKIP task=task-... reason=not_old_enough
summary: candidates=1 skipped=1 errors=no
```

## Safety boundary

A candidate is not permission to delete. Task discovery includes workspace,
state, and session entries, so an orphan with a missing workspace is reported.
The command reports a task as a candidate only when the helper state shows a stopped generation, no pending stop,
claim, fence, or launch marker, a valid launch record and session directory, and
an old enough durable stop timestamp.

The age uses `resumeStoppedAt`, recorded atomically when the stop is verified.
It is not used by any deletion path.

Legacy resume-state files without `resumeStoppedAt` are excluded as
`missing_evidence` and count as inspection errors. The command never falls back
to the state file modification time.

Before reporting a candidate, the command takes a shared read lock on the
existing task lock file and revalidates the state. It never creates a lock file;
missing, unsafe, unreadable, or contended locks are reported as exclusions. The command reads only
helper metadata. It does not read workspace contents,
session contents, prompts, or logs. A symlink, special file, invalid JSON, future
timestamp, inconsistent state, or inspection error is excluded and reported.

## Deletion preflight

`preflightDeletionAt` is an internal, non-destructive helper for a future
deletion path. It runs the same locked revalidation as the dry-run scan, then
returns either a typed plan with the task's workspace and session paths or the
same exclusion reason the report would show. It does not delete files, write a
retention record, or expose a CLI command. A successful plan is not an
authorization: the lock is released before the caller acts, so a future delete
must revalidate under the exclusive task lock, persist `Deleting` there, and
delete FD-relative from a pinned root rather than trusting the returned paths as
capabilities. An internal FD-relative recursive deletion primitive exists for
that future caller; it refuses symlinked targets, escapes, and device
boundaries. It preserves raw directory-entry bytes,
so non-UTF-8 names are not re-encoded. Device-ID checks alone do not detect
same-device bind mounts; on Linux the primitive also compares mount IDs from
`/proc/self/fdinfo` and reports `mount_boundary` when they differ. An unreadable or malformed mount ID fails
closed, and Linux never treats a missing mount ID as equal. FD-relative
operations do not eliminate a concurrent rename of the final entry, so the
delete caller must hold the task lock and exclude concurrent changes.

The caller must ensure deletion is durable before recording `Deleted`. The
primitive does not fsync removed directories or their parents; the durability
mechanism remains a caller design decision. Recursion depth and the
per-directory name buffer are workspace-scale limits, not enforced bounds.

## Internal deletion executor

`deleteRetainedTaskAt` is not exposed by a command. It takes the operator label
from its caller, acquires the exclusive task lock, repeats the same revalidation
as the preflight, writes `Deleting`, removes the workspace and session with the
FD-relative primitive, fsyncs their parent directories, and then writes
`Deleted`. A partial deletion writes `Failed` with the fixed `delete_failed`
code and returns it as `DeletionFailed`, distinct from `DeletionCompleted`.
`retentionFinishedAt` is the caller-supplied `now` used for eligibility, not a
separately observed completion time. A future operator CLI should capture a
distinct finish time if the audit record needs one. A `Failed` record is not retried automatically.

The executor does not define operator authorization, confirmation, fresh-start
policy for a retained task ID, or `Failed` recovery. Those remain caller and
policy decisions before a CLI can expose it. The primitive rejects same-device bind mounts on Linux by comparing mount IDs.
The executor still stays internal until authorization, confirmation,
fresh-start, and `Failed` recovery are defined.

The report also recognizes a durable retention record at
`<workspace-root>/state/retention/<task-id>.json`. A valid record excludes the
task from candidates as `deletion_in_progress`, `deletion_recorded`, or
`deletion_failed`; a malformed record is an inspection error. A record blocks
resume even when its phase is not terminal. An internal atomic writer exists for tests and future use; no command
writes records and deleting artifacts is not enabled in this slice (ADR-0024).

Exit status is `0` for a completed report, `1` for inspection errors, and `2` for
usage errors.
