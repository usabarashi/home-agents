# ADR-0026: Failed retention recovery

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-13
- Source: ADR-0024 and ADR-0025 open questions
- Deciders: User (on acceptance)

## Context

A deletion can fail after the workspace, the session, or both have been
partially removed. The executor records `Failed` with `delete_failed`, and that
record blocks resume. ADR-0025 added read-only inspection so an operator can see
the failure, but recovery itself was left manual and undefined.

Manual recovery has two bad options: leave the record and the task blocked
forever, or remove the record and silently unblock a task whose workspace may
still be partially deleted. Neither preserves the original failure evidence.

## Proposal

Add a single-task `home-agents-cleanup recover` subcommand. It requires an
absolute workspace root, a task ID, a generation, and, with `--apply`, an
operator label and a `--confirm` value equal to the task ID. Without `--apply`
it only prints whether the record is recoverable.

Recovery is limited to a `Failed` record, or a `Deleting` record that already
carries an original-failure snapshot. The second case allows a retry after the
recovery process itself crashed between writing `Deleting` and completing.
Other phases are refused.

The executor takes the exclusive task lock, re-reads the record, checks the
generation, and requires the record to still be recoverable. It keeps the
original `startedAt`, writes `Deleting` with the caller's operator label and
effective UID, removes the residual workspace and session with the FD-relative
primitive, syncs the parent directories, and writes `Deleted`. A missing
workspace or session is already deleted and is not an error. Symlinks, mount
boundaries, unreadable entries, and inspection errors fail closed.

The retention record is never removed during recovery. A partial deletion, a
crash, or another failure leaves a record that still blocks resume. A failed
recovery writes `Failed` again with the recovery operator and finish time.

## Original failure snapshot

The record gains an optional `retentionOriginalFailure` object containing:

- `retentionFailureFinishedAt`: when the first failure was recorded;
- `retentionFailureOperator`: the operator of the failed deletion;
- `retentionFailureOperatorUid`: that operator's effective UID, when known;
- `retentionFailureError`: the normalized failure code.

The snapshot is synthesized from the first `Failed` record and is immutable
once set. If recovery fails again, the snapshot is copied unchanged. The parent
record carries the current phase, recovery operator, recovery UID, and finish
time. Attempt history is not accumulated in the record; a future audit sink is
responsible for full history.

## Relationship to ADR-0025

ADR-0025's delete command still refuses every existing record. Recovery is a
separate explicit command, not a retry inside deletion. It does not implement
bulk, automatic, forced, or age-based recovery, and it does not clear a record
manually.

Recovery assumes that a task ID is not reused while a retention record exists.
The record blocks resume but does not block a future fresh-start path. A
creation path that accepts an explicit task ID must reject a retained ID before
recovery can be considered safe for that path.

## Alternatives

- Remove the `Failed` record after manual cleanup. Rejected because it loses the
  failure evidence and unblocks resume without proving the retained data is
  gone.
- Retry deletion without a snapshot. Rejected because a second failure would
  overwrite the first operator, UID, time, and error.
- Keep an unbounded list of every attempt in the record. Rejected because the
  record is size-capped and the audit sink is not defined yet.
- Treat a missing workspace or session as an error. Rejected because partial
  deletion is the expected state being recovered.

## Consequences

- An operator can recover one explicitly named `Failed` deletion without
  editing JSON or removing the retention record.
- Resume remains blocked during and after a failed recovery.
- The first failure's operator, UID, time, and error survive later retries.
- A compromised operator with write access to the helper root can still forge
  or replace records; OS permissions remain the authorization boundary.
- The record grows by one optional object; a record with a snapshot is still
  checked against the retention size cap before destructive work.

## Open questions

- Where should the audit sink retain full recovery history, and for how long?
- Should an operator be able to clear a `Failed` record without deleting the
  residual data, after manual repair?
- How should an explicit task-ID creation path enforce the retention-record
  exclusion?
- Should recovery require a fresh eligibility check, or is the existing failed
  record sufficient authorization?

## References

- ADR-0024, retention deletion records and resume blocking
- ADR-0025, operator retention deletion command
- `docs/cleanup.md`

## Acceptance scope (ADR-0027)

Accepted for explicit single-task recovery. Automatic recovery and manual record clearing remain outside the accepted contract. The CLI audit start/result path is implemented; deployment verification remains. Production use remains prohibited until that audit path is verified in the deployment.
