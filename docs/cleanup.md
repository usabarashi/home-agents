# Retention cleanup

`home-agents-cleanup` reports retained task artifacts and can delete or recover
one explicitly confirmed task. Reporting is read-only. Deletion and recovery
are separate subcommands and require an explicit task, generation,
confirmation, and `--apply`.

> Production deletion and recovery remain prohibited until the local audit path
> is verified in the deployment. Both write an audit start record before
> destructive work, refuse to continue if it cannot be persisted, and warn if
> the result record fails after the destructive action has already completed.

## Dry-run report

```sh
cabal run home-agents-cleanup -- \
  --workspace-root /var/lib/home-agents-helper \
  --ttl-days 30
```

`--workspace-root` defaults to `HOME_AGENTS_HELPER_WORKSPACE_ROOT` when the flag is
omitted. `--ttl-days` defaults to 30 and must be between 1 and 36500.

The report contains:

```text
cleanup dry run: mode=dry-run deletion_authorized=false root=/var/lib/home-agents-helper
ttl_days=30 cutoff=... age_source=resume_stopped_at
CANDIDATE task=task-... generation=1 stopped_at=...
SKIP task=task-... reason=not_old_enough
summary: candidates=1 skipped=1 errors=no
```

## Deletion command

```sh
export HOME_AGENTS_ATTACHMENT_ROOT=/var/lib/home-agents/logs/attachments
home-agents-cleanup delete \
  --workspace-root /var/lib/home-agents-helper \
  --task task-... \
  --generation 1
```

Without `--apply` this runs the single-task preflight and prints either the
ready plan or the exclusion reason. It never deletes in this mode.

```sh
home-agents-cleanup delete \
  --workspace-root /var/lib/home-agents-helper \
  --task task-... \
  --generation 1 \
  --operator alice \
  --apply \
  --confirm task-...
```

`--confirm` must equal `--task`. `--operator` is audit metadata, not
authentication; the executor also records its effective UID. Authorization is the operating system's permission to modify
the helper root, so only trusted administrators should have that access. The
generation is checked again under the exclusive task lock; a changed generation
refuses the deletion.

An existing retention record, including `Failed`, is refused by the delete
subcommand. Recovery is a separate command and never removes the record.
Automatic TTL deletion, bulk deletion, forced deletion, and manual record
clearing are not implemented.

## Record inspection

```sh
home-agents-cleanup retention \
  --workspace-root /var/lib/home-agents-helper \
  --task task-...
```

This reads one retention record and prints its phase, generation, stopped and
recorded timestamps, operator label, effective UID, error code, and any
original-failure snapshot. It is read-only, does not require the workspace to remain, and neither recovers nor
deletes anything. A missing record exits `1` with `state=none`; a malformed,
unsafe, or symlinked record exits `1` with an inspection error. `--apply` is not
accepted.

Output example:

```text
retention record: task=task-... generation=1 phase=Deleted stopped_at=... started_at=... finished_at=... operator="alice" operator_uid=1000 error=- original_failure=-
```

A record recovered from a failure also prints the immutable first-failure
snapshot:

```text
original_failure_at=... original_failure_operator="bob" original_failure_uid=1000 original_failure_error=delete_failed
```

## Recovery command

```sh
export HOME_AGENTS_ATTACHMENT_ROOT=/var/lib/home-agents/logs/attachments
home-agents-cleanup recover \
  --workspace-root /var/lib/home-agents-helper \
  --task task-... \
  --generation 1
```

Without `--apply` this prints whether the record can be recovered. Recovery is
limited to a `Failed` record, or to a `Deleting` record that already carries an
original-failure snapshot after an interrupted recovery. Other phases are
refused.

```sh
home-agents-cleanup recover \
  --workspace-root /var/lib/home-agents-helper \
  --task task-... \
  --generation 1 \
  --operator alice \
  --apply \
  --confirm task-...
```

The executor takes the exclusive task lock, re-reads the record, checks the
generation, writes `Deleting`, removes the remaining workspace and session, and
writes `Deleted`. A workspace or session that is already absent is not an
error. The first failure's operator, UID, time, and error are preserved in
`retentionOriginalFailure`; later retries do not overwrite them. A failed
recovery writes `Failed` again and remains blocking.

Recovery never removes the retention record, so resume stays blocked during and
after a failed attempt. It revalidates the current launch and resume state
against the record's task, generation, and stopped timestamp; missing state,
a different generation, a pending stop, or an active claim refuses recovery.
It does not perform a full TTL re-check. It is not automatic, bulk, or forced.

## Audit inspection

```sh
home-agents-cleanup audit \
  --workspace-root /var/lib/home-agents-helper \
  --limit 20
```

This reads the local audit stream without modifying it. With `--limit`, it prints
the newest events in their original log order, then a summary. A missing stream reports
`audit events=0`; an unreadable or malformed stream exits `1`. The reader uses
the same regular-file, owner, mode, and no-follow checks as the writer and takes
a shared lock while reading.

```text
audit event=... at=... operation=delete result=started task=task-... generation=1 operator="alice" uid=1000 reason=-
audit events=2 shown=2
```

## Audit retention pruning

```sh
home-agents-cleanup audit-prune \
  --workspace-root /var/lib/home-agents-helper \
  --before 2026-09-01T00:00:00Z
```

This is a dry run: it reports how many events are older than `--before` and
leaves the log unchanged. Applying the rewrite requires an operator and the confirmation token printed by
the dry run. The token binds the cutoff, the number of pruned events, and a
digest of the pruned event lines:

```sh
home-agents-cleanup audit-prune \
  --workspace-root /var/lib/home-agents-helper \
  --before 2026-09-01T00:00:00Z \
  --apply \
  --operator alice \
  --confirm '2026-09-01T00:00:00Z:2:<digest>' \
  --reason "90-day retention"
```

The command takes the exclusive audit lock, rechecks the confirmation against the
current pruned count and digest, appends a start event, rewrites the log in
place, and appends a completed or failed event. Events at or after the
cutoff are kept without re-encoding. The original bytes are copied to
`state/audit/audit.jsonl.pruned-backup` with mode `0600` before the rewrite.
After a successful rewrite or restoration, the backup is unlinked and the
directory is synchronized. If the rewrite fails, the command attempts to
restore the original bytes. If restoration or unlinking fails, the backup
remains and subsequent audit appends, including deletion and recovery start
records, fail with `backup_exists`. If directory synchronization fails after
unlinking, the command reports an error because removal durability cannot be
guaranteed. If the backup remains, stop all writers, verify it, and restore it
over `audit.jsonl`; sync the file and verify the restored log with `audit`
while the backup still exists. Only then remove the backup, sync the directory,
and restart writers. Retry after the verification succeeds. A cutoff in the
future is rejected. A missing audit directory or log is reported as zero
events and is not created.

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

`preflightDeletionAt` runs the same locked revalidation as the dry-run scan for
one task, then returns either a typed plan with the task's workspace and session
paths or the same exclusion reason the report would show. It does not delete
files or write a retention record. A successful plan is not an authorization:
the lock is released before the caller acts, so the delete path revalidates
under the exclusive task lock, persists `Deleting` there, and deletes
FD-relative from a pinned root rather than trusting the returned paths as
capabilities.

The FD-relative recursive primitive refuses symlinked targets, escapes, and
device boundaries. It preserves raw directory-entry bytes, so non-UTF-8 names
are not re-encoded. Device-ID checks alone do not detect same-device bind mounts;
on Linux the primitive also compares mount IDs from `/proc/self/fdinfo` and
reports `mount_boundary` when they differ. An unreadable or malformed mount ID
fails closed, and Linux never treats a missing mount ID as equal. FD-relative
operations do not eliminate a concurrent rename of the final entry, so the
delete caller must hold the task lock and exclude concurrent changes.

The caller must ensure deletion is durable before recording `Deleted`. The
primitive does not fsync removed directories or their parents; the durability
mechanism remains a caller design decision. Recursion depth and the
per-directory name buffer are workspace-scale limits, not enforced bounds.

## Deletion executor

`deleteRetainedTaskAt` acquires the exclusive task lock, repeats the preflight
revalidation, checks the operator-supplied generation, verifies that the
`Deleting`, final `Deleted`, and `Failed` records fit the retention size cap,
writes `Deleting`, removes the workspace and session with the FD-relative
primitive, fsyncs their parent directories, and then writes `Deleted`. A partial
deletion writes `Failed` with the fixed `delete_failed` code and returns it as
`DeletionFailed`, distinct from `DeletionCompleted`. A `Failed` record is not
retried automatically; `recoverRetainedTaskAt` retries it only after an
explicit operator command.

Recovery reuses the same FD-relative deletion and failure path. It writes
`Deleting` with the preserved failure snapshot, and a failure writes `Failed`
with the recovery operator and finish time without replacing the snapshot.

`retentionFinishedAt` is observed after the destructive work completes, or after
the failure is detected. It is not the eligibility timestamp.

Audit events are appended to `state/audit/audit.jsonl` with mode `0600`. The
start event must be durable before deletion or recovery begins. A result event
failure is reported as a warning; the command exit status reflects whether the
destructive action itself completed or failed.

The report also recognizes a durable retention record at
`<workspace-root>/state/retention/<task-id>.json`. A valid record excludes the
task from candidates as `deletion_in_progress`, `deletion_recorded`, or
`deletion_failed`; a malformed record is an inspection error. A record blocks resume even when its phase is not terminal, and the nspawn helper rejects a fresh start for a task ID with a record. The writer is atomic, and the delete
command writes records before and after the destructive work.

Exit status is `0` for a completed report, successful deletion, recovery, or
audit prune, a found retention record, or an audit listing; `1` for inspection,
deletion, recovery, audit-read, or audit-prune errors, a missing record, and a
blocked preflight; and `2` for usage errors.

## API attachment copies

When `HOME_AGENTS_ATTACHMENT_ROOT` is set in the cleanup process environment,
retention deletion and recovery also remove the API canonical attachment
directory `<attachment-root>/<task-id>` and its `.history/<task-id>` marker.
The helper-owned attachment copies under the workspace root are removed by the
same task deletion flow. If the configured attachment root does not exist,
deletion treats it as already removed; unsafe or failed removal marks the
retention record `Failed` and remains recoverable with the existing recovery
command.

If `HOME_AGENTS_ATTACHMENT_ROOT` is unset, cleanup uses
`<HOME_AGENTS_LOG_ROOT>/attachments` when `HOME_AGENTS_LOG_ROOT` is configured.
When attachments are enabled (`HOME_AGENTS_ATTACHMENTS_ENABLED` truthy) and no
attachment root can be resolved, deletion fails with `delete_failed` instead of
recording the task as deleted.
