# ADR-0025: Operator retention deletion command

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-13
- Source: ADR-0024 deferred operator policy
- Deciders: User (on acceptance)

## Context

ADR-0024 built the deletion writer, preflight, FD-relative primitive, and
executor, but deliberately exposed none of them. The remaining blockers were
operator authorization, confirmation, fresh-start behavior, and recovery from a
`Failed` record. The executor also recorded the eligibility timestamp as its
finish time.

## Proposal

Add a single-task deletion mode to `home-agents-cleanup`. The existing dry-run
command stays read-only and still rejects a bare `--apply`.

The delete mode requires an absolute workspace root, a task ID, and the
generation shown by the preflight. Without `--apply` it only prints the
preflight result. With `--apply` it also requires an operator label and a
`--confirm` value equal to the task ID.

Authorization is the operating system's permission to modify the helper root.
The operator label is audit metadata supplied by the caller; it is not
authentication. Running the command as a user that can modify the root is the
authorization boundary, so installation must restrict that access.

The executor rechecks the expected generation under the exclusive task lock,
after the preflight lock is released. A generation change therefore refuses the
deletion instead of deleting the generation the operator saw.

Any existing retention record, including `Failed`, is refused. This slice does
not retry, replace, or remove a record. Recovery remains a manual operation
outside the command. Automatic TTL deletion, bulk deletion, and forced deletion
are not included.

The command records a finish time observed after the destructive work (or after
the failure) instead of reusing the eligibility time. Before deleting, the
executor checks that the final `Deleted` record fits the retention size cap, so
an oversized operator label cannot leave a completed deletion stuck in
`Deleting`.

Fresh-start is out of scope for this command: the HTTP API constructs task IDs
internally and the start request has no task-ID field. A future creation path
that accepts an operator-supplied ID must reject an ID with a retention record
before this policy is complete. This does not establish a general fresh-start
invariant; it only records that the current API has no such path.

## Record inspection

The command also exposes a read-only single-task record inspection. It prints
the phase, generation, timestamps, operator label, effective UID, and error code,
works after the workspace is removed, and does not recover or delete anything.
It exists so an operator can inspect a `Failed` record before manual follow-up.

## Addendum: Failed recovery

ADR-0026 (Accepted) adds a separate `recover` command for a `Failed` record.
The delete command still refuses every existing record, including `Failed`.
Recovery keeps the record in place, preserves an immutable snapshot of the first
failure, and blocks resume throughout. It is explicit, single-task, and not
part of automatic or bulk cleanup.

## Relationship to ADR-0024

ADR-0024 required the executor to stay internal until authorization,
confirmation, fresh-start, and `Failed` recovery were defined. This ADR narrows
that gate rather than satisfying every item: OS permissions are the
authorization boundary, exact task ID confirmation is the confirmation check,
the current API has no operator-supplied task ID, and `Failed` recovery is
proposed separately in ADR-0026. None of these choices authorizes bulk,
automatic, or forced deletion.

## Alternatives

- Require only `--apply`. Rejected because it does not prove that the operator
  saw the same task and generation.
- Add a separate authorization token. Deferred because no such credential
  exists and the helper root is already protected by OS permissions.
- Let the executor retry a `Failed` record. Rejected because the first partial
  deletion is ambiguous and needs operator inspection.
- Delete by TTL without naming a task. Out of scope for this slice.

## Consequences

- An operator can delete one explicitly named, old, stopped task after a
  preflight review.
- A generation change between preflight and deletion causes refusal.
  Eligibility is re-evaluated under the exclusive task lock.
- A `Failed` record continues to block resume and requires manual follow-up.
- The audit record contains a caller-supplied operator label, the executing UID,
  and a measured finish time.
- The command is only as strong as the filesystem permissions around the helper
  root.

## Open questions

- Should `Failed` recovery become a dedicated command with its own checks?
  ADR-0026 proposes such a command; the choice remains proposed.
- How should a future creation path accepting explicit task IDs enforce the
  retention-record exclusion?
- What audit sink and retention period should apply to deletion actions?

## References

- ADR-0023, retention cleanup dry run
- ADR-0024, retention deletion records and resume blocking
- `docs/cleanup.md`

## Acceptance scope (ADR-0027)

Accepted for single-task operator deletion. Automatic, bulk, and forced deletion remain prohibited. The CLI audit start/result path is implemented; deployment verification remains. Production use remains prohibited until that audit path is verified in the deployment.
