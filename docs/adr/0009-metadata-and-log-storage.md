# ADR-0009: Metadata and log storage

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-07
- Source: Implementation plan M5 (phase e), ADR-0001, ADR-0002
- Deciders: User (on acceptance)

> This is a proposal. The store product, off-host log delivery, and remaining fields are unconfirmed. Restart option A is confirmed by ADR-0013. Implementation may trail this proposal, but it does not make it a decision.

> Update (2026-12-08): ADR-0012 confirms that a session is exactly one task, so `session_id` equals `task_id`. The session response shape remains proposed.
>
> Implementation status (current): SQLite metadata and local JSONL logs are implemented and accepted by ADR-0027. The metadata schema now migrates through version 3 (attempt `prompt` added in version 2; task `repository_binding_json` added in version 3). Local and nspawn resume, `list_sessions`, and `get_session` are implemented; off-host log delivery and database-side retention remain deferred.

## Context

The HTTP API currently keeps tasks and attempts in memory. Restarting the API loses task status, attempt history, and the session list, even though per-task JSONL logs remain on disk. M5 requires tasks and sessions to remain referenceable after the execution environment is destroyed.

The source memo does not choose a metadata store. SQLite and Firestore are both candidates. The application is a single NixOS host in the current LAN deployment, and the authority for logs is already a per-task JSONL file.

## Confirmed constraints

- Execution environments are disposable. Conversation, logs, and artifacts are persisted outside.
- Metadata must not contain upstream credentials or secrets.
- The per-task JSONL log remains the log record; do not copy secrets into any store.
- ADR-0001's task/attempt relationship is still proposed. State means the state of an attempt.
- ADR-0012 confirms that `session_id` equals `task_id`; the `list_sessions` and `get_session` response shapes remain unconfirmed.
- Restart behavior for live attempts follows ADR-0013: startup marks `starting`, `running`, and `cancelling` attempts as `interrupted` and does not relaunch them automatically. Do not silently relaunch tasks.

## Proposal

Everything below is a proposal unless it records a decision already accepted in ADR-0012 or ADR-0013.

### 1. Store choice

Use a single SQLite database file on the API host for task and attempt metadata.

- The database path is configurable.
- SQLite is appropriate for the current single-host deployment because it needs no external service and gives transactional updates.
- Firestore remains an alternative for a multi-host or managed deployment, but it is not required for the current scope.

### 2. Stored records

Store metadata only:

```text
tasks
  task_id, prompt, repository_id, model, resources_json,
  client_label, created_at

attempts
  attempt_id, task_id, ordinal, state, step,
  created_at, updated_at, started_at, finished_at,
  reason, exit_code, changed_files_json
```

- `task_id` is the persistence unit. A task owns an ordered attempt history.
- The session identifier is `task_id` (ADR-0012). The response shape remains proposed in ADR-0002.
- `repository_id` is the allowlist ID, not the clone URL. The URL stays in server configuration.
- Logs, workspace contents, checkouts, Pi session files, and Pi authentication are not stored in SQLite. Local Pi session files live under the log root.
- A schema version is stored so an incompatible database fails closed.

### 3. Write model

- Metadata mutations are serialized.
- A mutation reads the current task, applies the state-machine operation, writes the intended task to a per-task journal, commits the task and all attempts in one SQLite transaction, and only then publishes the committed metadata to readers.
- Publishing a task must not overwrite concurrent log-cache updates.
- A database failure must not publish an uncommitted metadata change.
- Log appends remain on the existing JSONL path and do not require a metadata write.
- Each task has one journal path. An intent carries its ID, kind, and expected predecessor attempt state/identifiers. It is written with a temporary file, fsynced, renamed, and the directory is fsynced before the SQLite mutation, so a kind change atomically replaces the previous intent. Once the rename succeeds, the intent is authoritative even if the directory fsync reports an error: the caller sees the failure, but restart replay may apply the intent if its predecessor matches.
- A delete intent replaces the pending or recovery intent for the same task. A commit failure leaves the latest intent in place.

### 4. Startup and recovery

- Before loading tasks, replay the journal intent for each task; startup does not serve requests or start the runner until replay completes. A recovery intent applies only when the database is already at the intended state or still at the recorded predecessor state; a conflict fails startup and leaves the journal intact. A pending insert intent removes a database task that is still queued; a task that has left queued is treated as launched.
- Load persisted tasks and their attempt history from SQLite at startup.
- Load retained JSONL logs for those tasks so status and log queries work without the original process.
- After replay, reconcile current attempts in `starting`, `running`, or `cancelling` to `interrupted` (ADR-0013). Terminal attempts are unchanged. `queued` attempts remain queued and are not dispatched automatically.
- Do not automatically relaunch a task or discard it. Explicit resume creates a new attempt under the same task.

Reconciliation is the confirmed restart policy. It prevents a restored `running` record from being presented as live when no process handle exists.

### 5. Sessions

- ADR-0012 confirms that a session is exactly one task across its attempts, so `session_id` equals `task_id`.
- The read endpoints are implemented as read-only views over persisted task metadata. Their response shape remains a proposal in ADR-0002. Resume remains deferred.
- `list_sessions` and `get_session` were previously deferred until the session shape and the `session_id` / `task_id` relationship were confirmed.
- They read task and attempt metadata and reference the existing log endpoint rather than embedding unlimited logs.
- A session record is not a second copy of a task.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Firestore | Managed and multi-host friendly, but adds cloud dependency, credentials, and network failure modes to a single-host service |
| JSON snapshot of the whole store | Simple to write, but no transactional task/attempt update and no queryable history |
| SQLite plus logs in SQLite | One file and one transaction boundary, but duplicates the JSONL log record and grows the metadata database with high-volume output |
| Event-sourced JSONL only | Logs already carry events, but the current log stream does not contain the full task specification or attempt history |

## Consequences

- A restart can list and inspect terminal tasks without the original process.
- SQLite becomes a second persistence authority alongside JSONL. The split must be explicit: metadata in SQLite, logs in JSONL.
- A crash between a metadata commit and a log append can leave metadata ahead of logs. The API must not invent missing log entries.
- The SQLite file is a single-process resource. Running multiple API processes against it is outside this proposal.
- The pending journal narrows the window between a metadata commit and publication, and aborts a queued insert that never reached launch. It does not decide the restart policy for an attempt that was already running.
- A surviving environment from before an API restart is not probed or stopped. Marking its attempt `interrupted` prevents automatic relaunch but is not proof of cleanup; operator cleanup remains necessary.
- Off-host log delivery, retention, backup, and encryption remain open. The pending journal has no expiry; completed entries are removed during replay, while conflicting entries are retained for manual resolution.

## Open questions

- Is SQLite accepted over Firestore for the current single-host deployment?
- Resolved by ADR-0012: `session_id` equals `task_id`.
- Resolved by ADR-0013: live attempts become `interrupted`; queued attempts stay queued and are not dispatched.
- Are logs retained indefinitely, by count, by age, or by total bytes?
- How long are terminal task and attempt rows retained in SQLite? The current proposal has no database-side expiry, so startup load time grows with history.
- Is off-host log delivery required for M5, or can local JSONL satisfy the current LAN scope?
- Should the database be backed up, and where should the backup live?

## References

- `docs/implementation-plan.md`, M5
- ADR-0001, ADR-0002, ADR-0008, ADR-0012, ADR-0013

## Acceptance scope (ADR-0027)

Accepted as the current persistence choice: SQLite metadata and local JSONL logs. It does not satisfy an external audit-sink requirement; cloud stores are deferred.
