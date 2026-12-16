# ADR-0013: Startup restart policy

- Status: **Accepted (2026-12-08)**
- Date: 2026-12-08
- Source: ADR-0001 restart options; ADR-0009 persistence
- Deciders: User

> The user confirmed option A. This applies to any API startup, not only a host reboot.
>
> Implementation status (current): the queue reconciliation for the internal
> `resume_launch` marker is fence-first. A confirmed `FencedUnclaimed` result
> fails the attempt with `startup_error`; a claimed/started fence or an
> unconfirmed fence is retained in `queued` for manual reconciliation and is not
> relaunched. Both local and nspawn resume are implemented (ADR-0022); nspawn
> no longer returns `501 resume_unavailable`.

## Context

The API persists task and attempt metadata in SQLite. After an unclean stop, an attempt can still be recorded as `starting`, `running`, or `cancelling`, but the process that owned it is gone. The API cannot currently prove whether an old environment is still alive, and it does not distinguish a host reboot from a service restart or a crash.

ADR-0001 left the restart behavior undecided. ADR-0009 temporarily refused startup when any non-terminal attempt remained.

## Decision

Use option A: mark attempts that were live at startup as `interrupted`, never relaunch them automatically, and require a future explicit resume to create a new attempt.

- After journal replay, reconcile the current attempt of every task:
  - `starting`, `running`, or `cancelling` becomes `interrupted`.
  - Terminal attempts are unchanged.
  - `queued` attempts remain `queued` and are not dispatched automatically.
- Reconciliation itself is persisted through the metadata journal before the API starts serving.
- Startup assumes exclusive ownership of the SQLite database. Concurrent API processes against the same database are unsupported and could interrupt each other's live work.
- A queued attempt is not interrupted because no environment was necessarily created. It normally stays queued until cancelled. A queued attempt carrying the internal `resume_launch` marker is failed with `startup_error`: resume admitted it but no runner owns it after restart. The current resume endpoint accepts only terminal attempts.
- The API does not probe or kill an old process or container. A surviving environment from before the restart remains an operator concern.

## Consequences

- Startup can proceed after an unclean stop without silently re-running tool calls.
- An old environment that survived the API restart may still be running. Marking its attempt interrupted is a metadata transition, not proof that the process or workspace is gone. Do not resume or reuse the workspace until the operator verifies cleanup.
- The local runner uses a shared workspace for tasks without a repository. Reconciliation does not quarantine it, so a new local task can reuse that directory while an old process might still survive. Do not submit new local-runner work until the operator verifies the old process is gone.
- Queued tasks survive as queued records but do not make progress after restart. They must be cancelled or handled explicitly; cancelling a reloaded queued attempt works without a live runner.
- If startup reconciliation fails after some attempts have already become `interrupted`, the process exits without logging warnings for those completed transitions. The persisted state is correct, and the next startup does not list them because they are no longer live, so that operational log is lost. This affects diagnostics only.
- A task that was `cancelling` when the process stopped becomes `interrupted`, not `cancelled`. Clients that had just requested cancellation may therefore observe `interrupted` after restart.
- The local runner now exposes explicit resume, which creates a new attempt under the same task. It refuses to resume an `interrupted` attempt with `409 resume_interrupted_unverified`; an empty runner registry does not prove that an old process is gone. The nspawn runner returns `501 resume_unavailable`.
- The policy applies to every API start: host reboot, service restart, crash, and deploy restart are treated the same.

## Alternatives

- **B: automatic resume.** Rejected because the same tool calls may run twice, and the API cannot currently guarantee idempotency or prove that the previous environment is gone.
- **C: mark interrupted attempts as failed and resume as a new task.** Rejected because infrastructure interruption would be confused with a task failure and `task_id` continuity would be lost.
- **Refuse startup until manual resolution (previous temporary behavior).** Rejected after the user chose A because it leaves the service unavailable after an unclean stop.

## Open questions

- How should a queued attempt be recovered: cancelled automatically, re-dispatched, or left for an explicit resume?
- Should the API verify that no old environment survives before marking an attempt interrupted?
- When will nspawn resume and workspace retention be designed?
- How should process ownership be re-established so an `interrupted` task can be resumed safely?

## References

- `docs/adr/0001-task-state-machine.md`
- `docs/adr/0009-metadata-and-log-storage.md`
- `docs/implementation-plan.md`, M5
