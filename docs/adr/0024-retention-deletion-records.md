# ADR-0024: Retention deletion records and resume blocking

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-13
- Source: ADR-0023 deferred deletion requirements
- Deciders: User (on acceptance)

> This ADR prepares a deletion path. It does not enable deletion and does not
> authorize `--apply`. ADR-0025 adds the operator-facing single-task command
> on top of this foundation.
>
> Implementation status (current): ADR-0025/0026 expose the single-task delete
> and recovery commands, and the record writer/reader and resume blocking are
> implemented; automatic, bulk, and forced deletion remain disabled.

## Context

ADR-0023 defines a read-only retention report and lists the evidence needed
before deletion. Two of those requirements are independent of the delete
operation itself: a durable deletion record that survives a crash, and refusal
of resume after deletion begins. Without them, a future delete command could
race a resume or retry after an ambiguous crash.

The cleanup report currently treats every stopped, old task as a candidate.
Once a deletion record exists, reporting the same task as a candidate would
invite a second deletion.

## Proposal

Store one record per task at
`<workspace-root>/state/retention/<task-id>.json`. The record contains the task
ID, stopped generation, stopped timestamp, phase, start and finish timestamps,
operator label, and an optional fixed error code. It never contains prompts,
session content, logs, or credentials.

The phases are `Deleting`, `Deleted`, and `Failed`.

- `Deleting` is written before any destructive filesystem change and has no finish
time.
- `Deleted` is written after the operation completes.
- `Failed` records the fixed `delete_failed` code and requires manual follow-up.
  The reader rejects unknown codes.

The record lives in a dedicated `state/retention` directory. It is outside the
workspace and session directories that a future deletion would remove, and its
filenames cannot collide with launch records for valid task IDs. The internal
writer is atomic: it syncs a temporary file, renames it, then syncs the
retention, state, and root directories.

The writer opens the root path itself and does not walk each component as the
cleanup scanner does. Callers must pass a trusted helper root; after that open,
the pinned root FD and the FD-relative state open prevent a later root
replacement from redirecting the write.

The writer validates the same structural invariants as the reader, but it does
not enforce phase transitions; callers own that policy. It replaces a symlink
entry without following it, while the reader continues to reject symlinks. A
failure after the rename may leave the new record visible. Callers must re-read
under the task lock and must not assume that the old record survived.

The cleanup report excludes any task with a valid record:

- `Deleting` -> `deletion_in_progress`
- `Deleted` -> `deletion_recorded`
- `Failed` -> `deletion_failed`

A malformed, oversized, or task-mismatched record is excluded as
`invalid_state` or `inconsistent_state` and counts as an inspection error. The
report does not fall back to a candidate.

A record blocks resume independently of its phase. The helper checks the record
before status, claim, fence, or start, and returns `resume_deleted`. An invalid
or unreadable record blocks resume with `resume_state_unreadable`.

## Deliberately not enabled

This section records what the ADR-0024 slice did not enable. ADR-0025 adds the
operator-facing single-task command; automatic TTL deletion, bulk deletion,
forced deletion, and `Failed` recovery remain disabled.

This ADR does not add a writer command, `--apply`, automatic TTL deletion, or an
operator-facing deletion command. It implements an internal atomic writer, a
non-destructive preflight, an FD-relative recursive deletion primitive, and an
internal executor that composes them under the exclusive task lock. No command in
that ADR called the executor, so deletion was not enabled by it. ADR-0025 defines
authorization and confirmation and exposes the executor as a single-task
command. The preflight releases the task lock before returning, so
its plan is not a deletion authorization. The deletion primitive compares device
IDs and, on Linux, mount IDs from `/proc/self/fdinfo`; a same-device bind mount
is rejected as `mount_boundary`. An unreadable or malformed mount ID fails closed,
and Linux never treats a missing mount ID as equal. FD-relative
deletion does not prevent a concurrent rename of the final entry; the exclusive
task lock and caller-owned coordination remain required. ADR-0023's
remaining requirements still apply to that separate change.

A future deletion slice should, at minimum:

- delete only helper-managed workspace and session directories;
- retain API metadata and JSONL logs until their own retention policy exists;
- require an explicit operator confirmation;
- take the task lock, revalidate generation, stop timestamp, state identity,
  launch marker, and claims, and fail closed;
- hold that lock through the record write so a concurrent resume cannot cross the
  check;
- treat the preflight paths as strings, not capabilities: they may be replaced
  after the preflight returns. Reopen from a pinned root/state FD and delete
  FD-relative under the exclusive lock after revalidating identity; never pass
  the returned paths to a path-based recursive delete;
- record `Deleting` before any destructive filesystem change and `Failed` on a
  partial result;
- ensure deletion is durable before recording `Deleted`. The primitive does not
  fsync removed directories or their parents; the durability mechanism remains
  a caller design decision;
- account for recursion depth and per-directory entry buffering when deleting
  very large trees; both are acceptable workspace-scale limits but are not
  enforced by the primitive;
- never retry a `Failed` record without operator action;
- define whether a fresh start with a retained task ID is rejected, since this
  slice does not block it (task IDs are assumed unique);
- define when an operator may remove or replace a `Failed` record after a
  partial deletion;
- test concurrent resume, crash recovery, symlink replacement, repeated
  cleanup, and partial deletion.

## Consequences

- The retention report and resume path now fail closed when a record exists.
- A record is small and survives removal of the workspace and session data.
- No deletion becomes possible through this change; the record writer is not
  exposed by the CLI.
- An operator who creates a malformed record can block resume for that task
  until the record is corrected manually. This is intentional fail-closed
  behavior.
- A `Failed` record keeps blocking resume until an operator completes the
  recovery procedure. That procedure is not defined in this slice.
- A fresh start is not blocked by a record. Task IDs are assumed unique, so a
  retained ID is not expected to be started again; the writer slice must make
  that assumption explicit.
- The path changed from the pre-release `state/<task-id>.retention.json` layout.
  No old records exist because no writer has shipped. A fallback to the old path
  would reintroduce the launch-record collision, so none is provided.

## Open questions

- Should an operator explicitly retry a `Failed` record after a fresh eligibility
  check, or must the operator remove it manually first? Either choice requires
  explicit operator action.
- Should the audit sink remain a local record or be mirrored to Cloud Logging?
- Which identity should the operator label carry, and for how long should
  records be retained?
- What exact checks make it safe to remove or replace a `Failed` record?
- Should the operator-facing command record a distinct completion timestamp for
  `retentionFinishedAt`, rather than the caller-supplied eligibility time?
- Should a fresh start with a retained task ID be rejected explicitly?
- Should API metadata gain a deleted marker so session history can show why its
  artifacts are gone?

## References

- ADR-0023, retention cleanup dry run
- `docs/cleanup.md`

## Addendum

ADR-0025 (Accepted) exposes the operator deletion command. ADR-0026 (Accepted)
defines the explicit `Failed` recovery procedure left open here; it preserves
the first failure in the record and never removes the record during recovery.

## Acceptance scope (ADR-0027)

Accepted for retention records and resume blocking. The CLI audit start/result path is implemented; deployment verification and audit retention remain. Production use remains prohibited until that audit path is verified in the deployment.
