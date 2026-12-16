# ADR-0012: Session identity and read boundary

- Status: **Accepted (2026-12-08)**
- Date: 2026-12-08
- Source: M5 session discussion; ADR-0001, ADR-0002, ADR-0009
- Deciders: User

## Context

M5 needs `list_sessions` and `get_session` to reference work after its execution environment is destroyed. ADR-0002 proposed both endpoints but left the relationship between `session_id` and `task_id` unconfirmed. ADR-0009 therefore deferred the routes and MCP tools.

A session can mean either one task and its attempt history, or a longer-lived conversation that spans multiple tasks. The choice changes the public identifier, the persistence model, and which API clients can store.

## Confirmed constraints

- Execution environments are disposable.
- A task is the persistence unit today and owns an ordered attempt history.
- Session contents include conversation and history needed to resume after the environment is gone.
- Session identity is an API contract; clients may store the identifier.

## Decision

A session is exactly one task across all of its attempts.

- `session_id` equals `task_id`.
- A resume adds an attempt to the same task and therefore keeps the same session.
- A new task is a new session, even when its prompt refers to earlier work.
- No session table or cross-task session record is introduced.
- The ADR-0002 response fields remain a proposal. The identity decision does not confirm pagination, prompt excerpt length, embedded logs, or whether `repository` is an allowlist ID or a URL.

## Alternatives

- **A session spans multiple tasks.** This would model a cloned agent state shared by independent work items. The user could not identify a current use case, and it would require a separate identifier, lifecycle, ownership rules, and database schema.
- **Keep the session API deferred.** This avoids committing the public identifier, but it leaves M5 without a way to list or inspect completed work after restart.

## Consequences

- `list_sessions` is a read-only view over tasks. It does not duplicate task records.
- `get_session` returns the task specification, summarized attempts, changed files from the current attempt, and a log cursor. It references the log endpoint rather than embedding an unbounded log stream.
- The local runner implements resume as a new attempt under the same task and session. It reuses the task workspace and Pi session, but refuses an `interrupted` attempt until process ownership can be re-established. The nspawn runner remains unsupported until workspace retention and restart-after-stop are designed.
  (Current implementation note: nspawn resume, workspace/session retention, helper claim/fence admission, and fence-first startup reconciliation were implemented by ADR-0022; see `docs/http-api.md`.)
- If a future use case requires cross-task sessions, that is a new decision and a new identifier. Existing `session_id == task_id` clients must not be silently reinterpreted.
- `list_sessions` currently sorts all tasks in memory per request. This is acceptable at the current history size, but retention and larger histories will need a database-backed index.
- `prompt_excerpt` is a plain 200-character truncation without a marker. A prompt of exactly 200 characters is indistinguishable from a truncated one; this is a provisional field detail.
- The log cursor is derived from the API's loaded log cache. A task whose JSONL load failed at startup reports `0`, so clients re-read from the beginning.

## Open questions

- The exact session list and detail fields remain provisional within the accepted ADR-0002 contract. The task-ID cursor and allowlist-ID `repository` field are provisional read-shape choices; broker/gateway tasks currently report a canonical GitHub URL in that field.
- Off-host log delivery remains deferred; retention and nspawn resume are covered by ADR-0027 and ADR-0022.

## References

- `docs/adr/0001-task-state-machine.md`
- `docs/adr/0002-http-mcp-contract.md`
- `docs/adr/0009-metadata-and-log-storage.md`
- `docs/implementation-plan.md`, M5
