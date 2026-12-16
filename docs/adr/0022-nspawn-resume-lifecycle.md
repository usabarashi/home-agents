# ADR-0022: nspawn resume lifecycle and retention

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-11
- Source: Implementation plan; ADR-0021
- Deciders: User (on acceptance)

> This ADR proposes a lifecycle and retention design. The helper claim and
> fence admission primitives are implemented, initial nspawn launches now
> retain a per-task Pi session directory selected by session ID, resume claims
> require exactly one matching retained session, a claimed resume can start the
> next generation, and the helper exposes the stopped generation for admission.
> The API admission path and fence-first startup reconciliation are implemented,
> and helper resume is enabled after an end-to-end server startup test. A pending
> resume whose fence wins is failed; a claimed or started pending resume is
> retained for manual reconciliation, and an unconfirmed fence is retained
> without retry. An end-to-end NixOS test covers a completed task, a resume
> into a replacement container, the retained session marker, and the
> generation-specific unit `InvocationID`. Retention TTL cleanup is not
> implemented at the time of this ADR.
>
> Implementation status (current): retention inspection, explicit single-task
> deletion/recovery, and audit/audit-prune commands are implemented by
> ADR-0023 through ADR-0026. Automatic TTL deletion remains prohibited.

## Context

ADR-0021 showed that Pi can continue a session across container destruction
when the workspace and session directory are retained outside the container.
It did not define who may start the successor, how the previous writer is
proven gone, or when retained state is deleted.

The current nspawn path cannot express that handoff:

- A normal stop leaves the workspace in place, but the helper still holds the
  task's container slot and rejects a new start.
- `DestroyContainer` deletes the workspace and its launch artifacts.
- nspawn does not mount or select a Pi session directory at all, so the
  conversation is not retained.
- The API returns `501 resume_unavailable` for nspawn.
- Startup reconciliation marks live attempts `interrupted`; an empty runner
  registry does not prove that an old container or writer is gone
  (ADR-0013).

Resume is therefore a lifecycle problem, not only a storage-location problem.

## Confirmed constraints

- A task may have at most one writer to its workspace and Pi session.
- Resume creates a new attempt under the same task; it does not rewrite a
  terminal attempt.
- Workspace and session state must live outside the disposable container.
- A stop failure or unverifiable helper state must not be treated as a
  successful stop.
- Do not resume an `interrupted` task without verified cleanup.
- Retained state must be removed by an explicit, race-safe operation.
- The API and helper must not pass credentials into the container or logs.

## Proposal

### 1. Retained state

Use two per-task host paths under the helper-owned parent:

```text
<container-helper-root>/<task-id>/workspace
<container-helper-root>/<task-id>/sessions
```

The helper creates them, owns the parent, and gives the task container write
access only to the directories it mounts. The container sees them as
`/workspace` and `/sessions`.

The workspace keeps its current ownership rules. The session directory is
created with the same container user ownership, and must not be readable by
other tasks. The exact host parent and retention TTL remain configuration, not
part of this proposal.

### 2. Helper lifecycle

Add explicit resumable and cleanup states to the helper's per-task state
machine. A proposed transition set is:

| Current | Event | Next | Workspace/session |
| --- | --- | --- | --- |
| Absent | start | Running | Created, mounted |
| Running | stop requested | Stopping | Retained |
| Stopping | stop verified | Stopped | Retained |
| Stopping | stop timeout or failure | Unknown | Retained; resume refused |
| Stopped (generation N) | resume(expected N, attempt A) | Resuming | Reused |
| Resuming | new container started | Running (generation N+1) | Reused, one writer |
| Resuming | new generation exits before Started | Failed | Retained; no reissue |
| Resuming | start outcome unknown | Unknown | Retained; no retry or delete |
| Stopped | cleanup | Deleting | Deleted |
| Unknown | cleanup after verification | Deleting | Deleted only if no writer |
| Any live state | cleanup | Rejected | Must stop first |

`Stopped` means the helper has reaped the old container or unit and has no live
process. It is not enough for the API's in-memory runner map to be empty.
`Unknown` is terminal for resume until an operator or a verified cleanup path
proves that the old container and writer are gone.

A resume claim is an atomic helper transition from a specific, expected
`Stopped` generation to `Resuming`, carrying the new application attempt ID.
This fences a delayed request that arrives after a newer generation has already
run and stopped. A second concurrent or stale resume receives a conflict and
does not start a container. The API store's attempt transition remains the
metadata authority, but it must not launch until the helper has accepted the
claim.

The helper keeps a durable per-attempt record with at least `Claimed` and
`Started` phases for the expected and new generations. `Claimed` is not
proof that a container started. `Started(A, N+1)` is recorded only after the
helper observes generation-specific evidence that the new unit or process is
active; queueing a start is not sufficient. If the helper crashes after issuing
a start but before recording `Started`, recovery must not reissue the start.
It reconciles from the generation-specific evidence or retains the unknown
state. A `202` may acknowledge `Started`; it does not promise that the
generation is still running later.

If the helper observes the new generation exit before it can record `Started`,
it records a durable generation-specific exit result for `(A, N+1)` and does
not reissue the start. The API reconciles that evidence as a failed attempt,
not as `Started`. If the exit cannot be tied to `(A, N+1)`, the outcome is
`Unknown`.

The helper also supports an atomic `FenceResume(attempt)` operation. A fence
prevents a delayed or duplicated resume request for that attempt from claiming
state after the API has decided the attempt is not being launched. Fencing is
recorded durably and is checked by the claim transition. If the fence wins, it
returns `FencedUnclaimed(A)`; later claims for A lose. If a claim wins, the
fence returns A's recorded phase. The API must decide from the fence result,
not from an earlier lookup, because a request can arrive between those two
observations.

The task lock orders cleanup against resume, but does not by itself forbid
deletion. Cleanup must recheck eligibility under that lock and refuse to delete
state in `Resuming` or `Unknown`, including after a helper restart. A TTL or
cleanup policy must not discard a fence while a delayed request could still
claim the same `Stopped` generation.

A successful preflight must not release the task lock before the durable
`Stopped(N) -> Resuming(A, N+1)` claim. If the lock is released, the helper must
revalidate eligibility and claim atomically after reacquiring it.

### 3. Session selection

The initial and resumed invocations use:

```text
--session-dir /sessions --session-id <task-id>
```

`--session-id` selects the existing session in the current directory or creates
one when absent (Pi 1.8.0 CLI). Before the resumed container starts, the helper
must require exactly one regular, non-symlinked session file under the task's
retained session root whose header matches the task ID and the container
workspace path. The session header cwd is `/workspace`, not the host workspace
path. Missing, ambiguous, malformed, or mismatched sessions are a resume
conflict, not a reason to start a fresh session.

A matching header is evidence of session identity, not proof that Pi loaded the
retained conversation. The normal-resume acceptance check must read a marker
from the earlier conversation.

Session preflight assumes the session root and task directory cannot be replaced
by the task. The helper creates the shared root with mode 0700 and, when
privileged, root ownership; the container receives only the task session
directory as a bind, not its parent. Preflight rejects a pre-existing symlinked
root or task directory and opens the final session entry with nofollow, but it
is not an fd-relative traversal and does not protect against a caller that
exposes the parent directory to an untrusted writer.

Resuming by absolute session path is not proposed. It failed in the ADR-0021
environment; the cause is unexplained.

### 4. API and runner admission

The API keeps the existing terminal-state and client checks. For nspawn it must
delegate the final preflight and launch claim to the helper rather than reusing
the local runner's host-path workspace and session checks.

The API reserves a runner concurrency slot before asking the helper for
status, claim, or start. Adoption transfers that slot to the worker, which
releases it when the task finishes or is discarded, so an adopted container is
not running outside `max_concurrency`. This reservation is strict for
acknowledged starts. If the start outcome is unknown, the API releases the slot
and returns a launch-unknown conflict while retaining the durable launch marker
for reconciliation; until that reconciliation proves the attempt stopped, the
slot count no longer represents the possible running container.

An asynchronous interruption during start is treated as an unknown launch when
the container may already exist; it releases the slot but preserves the pending
attempt and launch marker, and reconciliation must use generation evidence
rather than the API request outcome. Shutdown preserves only unresolved helper
admissions; registered local queued resumes are still cancelled. For an adopted
target, dispatch retries are bounded and teardown errors are not treated as
confirmed. A claim whose reply is lost is likewise
unknown: the attempt stays pending instead of being failed while the helper may
hold a durable claim. Slot acquisition can also block an HTTP resume request
indefinitely while earlier work occupies the slot, so adapter timeouts must
account for slot waiting separately.

The proposed admission order is:

1. The API atomically verifies the expected current attempt and the absence of
   another pending resume, then appends the new attempt with the internal
   `resume_launch` marker. A stale or concurrent request fails this comparison
   without appending an attempt.
2. Under the task lock, the helper verifies the expected `Stopped` generation,
   the retained workspace, and exactly one matching session. The same lock
   excludes cleanup from deleting state between this check and the claim.
3. The helper atomically claims `Resuming` for the expected generation and the
   new attempt ID, records `Claimed`, and starts the next generation. It
   records `Started(A, N+1)` only after observing the generation-specific
   active unit or process. The claim and the start are separate; a lost reply
   at either point is a claim-status-unknown outcome.
4. The API clears the marker and reports the accepted attempt only after the
   helper reports `Started`. Reporting the claim alone is not sufficient.

A helper reply that reports only `Claimed` is a launch outcome that is still
unknown. The API leaves the appended attempt pending with its
`resume_launch` marker, does not return `202`, refuses retry and deletion,
and returns `409 resume_launch_unknown`. It does not start a container or
clear the marker. If generation-specific exit evidence later settles the
attempt as failed, the API fails it, clears `resume_launch`, and does not
reissue the start.

A markStarted write whose result is uncertain can leave the durable state at
`Started` while the launched container has been stopped. The helper reports the
failure and does not relaunch; a retry is rejected as already started. Admission
reconciliation must treat this as its own outcome and decide from
generation-specific evidence, not assume that a `Started` record implies a live
container.

A definitive rejection of one request is not necessarily an attempt-wide
rejection: a delayed duplicate could pass the same preflight later. The API may
fail the appended attempt only after a durable, attempt-wide rejection that
excludes later claims, after `FencedUnclaimed(A)`, or after generation-specific
exit evidence tied to `(A, N+1)`. The exit-evidence path clears
`resume_launch` when recording the failure. On a
claim-status-unknown outcome, the API preserves the workspace and session,
refuses retry and deletion, and reconciles against the helper record without
relaunching. A missing helper record after a negative lookup does not prove
that no delayed claim can still arrive.

Startup reconciliation of a pending `resume_launch` attempt sends
`FenceResume(attempt)` and decides from its result. If the fence wins
`FencedUnclaimed(A)`, the API may fail the attempt. If the helper reports
`Claimed` or `Started`, the API reconciles to that outcome. If the fence
cannot be confirmed, the marker and deletion block remain and no retry occurs.
A request arriving after the lookup but before the fence is covered by this
same ordering: the fence result decides, not the lookup.

A local runner has no helper fence source. Startup therefore retains a pending
local resume as unconfirmed rather than failing it automatically; the warning
requires an operator to cancel it. A retained helper resume is not cancellable
as an ordinary queued task: cancellation is rejected until verified helper
teardown exists, so the helper is never left running while the API reports the
attempt cancelled. Fenced attempts continue to block workspace destroy until
the retention cleanup path exists, and retained `Claimed` or `Started`
attempts have no automatic reconciliation exit yet.

An API crash after appending the attempt but before the helper reply follows
the same fence-first path. If `FenceResume(A)` returns
`FencedUnclaimed(A)`, later claims for A are rejected. If it returns
`Claimed` or `Started`, the API reconciles that phase without relaunching.
The API must not dispatch the attempt or issue a second resume request.

The nspawn endpoint is enabled after this ordering is exercised end to end
through the server startup path. Automatic resume after an API or host restart
remains disabled: reconciliation never reissues a resume start, and retains any
pending attempt whose fence cannot be confirmed.

### 5. Cleanup

Cleanup deletes the workspace and session only after the helper has excluded
live, resuming, and unknown-writer states. Cleanup and resume preflight share
the task lock, so workspace and session checks cannot become valid for a task
that cleanup is already deleting. The lock only orders the operations; cleanup
must recheck eligibility under it and refuse deletion in `Resuming` or
`Unknown`, including after a helper restart. A cleanup request racing with a
resume has one winner:

- if cleanup claims first, resume returns a conflict and does not start;
- if resume claims first, cleanup is rejected through `Resuming`, including an
  unknown launch outcome, until the absence of a writer is established;
- if the state is `Unknown`, neither operation deletes until the old writer is
  verified gone.

The retention default, TTL, and the operator-facing cleanup surface remain open.

## Acceptance scenarios

- **Normal stop and resume:** a completed task stops, retains its workspace and
  session, and a resume starts a new attempt with the same files and
  conversation.
- **Ambiguous stop:** a stop timeout leaves the task in `Unknown`; a resume is
  refused and no new container starts.
- **Concurrent resume:** two requests produce one accepted attempt and one
  conflict; only one container writes the workspace or session.
- **Stale resume:** a delayed request for an older stopped generation is
  rejected and does not start a container.
- **Delayed delivery after a negative lookup:** a request arriving after the
  lookup but before the fence must lose to a winning fence; if the claim wins
  first, the fence reports that phase and the API does not fail the attempt on
  the earlier lookup.
- **Preflight rejection duplicate:** one copy fails session preflight while a
  delayed duplicate could still pass; the attempt is failed only after
  `FencedUnclaimed` or a durable attempt-wide rejection.
- **Claim versus start:** a helper reply that reports only `Claimed` does not
  clear the marker or produce a successful API response; the API leaves the
  attempt pending and returns `409 resume_launch_unknown`.
- **Exit before Started:** if the helper observes the new generation exit before
  `Started`, it records generation-specific exit evidence; the API fails the
  attempt, clears `resume_launch`, and does not reissue the start.
- **Untied exit evidence:** exit evidence that cannot be tied to the claimed
  attempt and generation leaves the attempt `Unknown`, not failed.
- **API crash after append:** the pending marker is reconciled fence-first,
  without dispatching a second attempt or issuing another resume request.
- **Helper crash after claim:** recovery uses the durable claimed/started record
  and does not treat a claim as proof that a container is running.
- **Helper crash after issuing start:** recovery does not reissue the start;
  it reconciles from generation-specific evidence or keeps the marker and
  deletion block.
- **Cleanup after restart:** a restarted helper rechecks deletion eligibility
  and refuses cleanup in `Resuming` or `Unknown`.
- **Preflight-to-claim lock:** if the helper holds the lock through the
  durable claim, cleanup cannot intervene. If it releases the lock and cleanup
  deletes the workspace, revalidation after reacquisition must fail; the helper
  must neither claim nor start.
- **Cleanup versus resume:** cleanup and resume cannot both claim the task; a
  resumed task is not deleted underneath its container.
- **Helper restart:** after a helper restart, a task is resumable only when the
  recovered state has no live unit or process, the expected generation is
  known, and the workspace/session checks pass; otherwise it stays refused.
- **Missing, ambiguous, or mismatched session:** resume returns a conflict and
  does not silently create a fresh conversation.
- **Normal resume content:** the resumed attempt reads a marker from the
  earlier conversation, not merely a matching session header.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Reuse `StartContainer` after `Stopped` | Avoids a new operation but makes an implicit restart possible from a stale request; rejected unless it carries an atomic resume claim |
| Destroy then recreate the workspace | Deletes the files and session that resume is meant to preserve |
| Resume by absolute session path | Failed in the ADR-0021 environment; cause unknown |
| Use only the session and a fresh workspace | Loses working files and violates task continuity |
| Keep `501` | Safe, but leaves the nspawn resume gap unresolved |
| Automatic resume after restart | Conflicts with ADR-0013 and can duplicate tool calls |

## Consequences

- Resume requires helper protocol and state-machine changes, not only an API
  flag change.
- Retained workspaces and sessions become state to secure, audit, and delete.
- The API needs a runner-aware preflight instead of the local path checks.
- A stopped container can be resumed without copying its files, but an
  unverifiable stop remains unavailable until cleanup is verified.
- Pending resumes require a helper-side fence before the API can fail them,
  because a negative lookup does not exclude a delayed request.
- The helper protocol has claim and fence admission primitives, fence-first
  startup reconciliation is implemented, and the endpoint is enabled after an
  end-to-end startup test.
- A fenced attempt or a pending stop has no automatic removal path in this
  slice; reclamation waits for the retention and operator cleanup surface.
- A task whose post-stop state write fails remains blocked from claim and
  destroy until operator reconciliation.

## Open questions

- What are the default retention TTL and the operator cleanup interface?
- Should the session directory be a sibling of the workspace or a separate
  configured root?
- Who validates the session header: the root helper, the API, or both?
- What stop timeout and unit-presence evidence are sufficient to move from
  `Unknown` to `Stopped`?
- Should a resumed attempt inherit the task model and resource settings, or
  accept overrides? The current local resume reuses the task specification.
- Does the same lifecycle belong in a later non-nspawn backend?

## References

- `docs/implementation-plan.md`
- ADR-0013, startup restart policy
- ADR-0018, web task resume
- ADR-0021, nspawn resume spike
- Pi 1.8.0 CLI session options

## Acceptance scope (ADR-0027)

Accepted for the explicit resume lifecycle and manual reconciliation. Automatic resume and relaunch remain prohibited.
