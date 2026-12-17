# Manual reconciliation

Startup reconciliation refuses to relaunch a queued resume attempt whose helper
fence is claimed, started, or unknown. These tasks stay in `queued` with the
internal `resume_launch` step and are logged as retained for manual
reconciliation. This is deliberate: the API cannot prove that the old writer
and session writer are gone, and an empty runner registry is not proof.

This procedure is for an operator with access to the API host and the helper
workspace. It does not authorize automatic retry, deletion, or reuse of the task
ID.

## 1. Identify the task and generation

Use the startup warning, or read the task status while the API is still running:

```sh
TASK='example-task-id'
curl -fsS "http://127.0.0.1:8080/v1/tasks/$TASK"
```

The task is in scope only when it is `queued`, its `step` is `resume_launch`, and
the attempt ID matches the retained attempt. Record the task ID, attempt ID,
generation, and the time of the observation. The generation comes from the
helper launch and resume records, not from the task status response. Also record
that record's claim state, fence, and stopped generation. Do not rely on a task
ID alone.

Inspect the helper artifacts under the configured helper root:

```sh
: "${TASK:?Set TASK to the verified task ID}"
HELPER_ROOT=/var/lib/home-agents-helper

ls -l "$HELPER_ROOT/state/$TASK.json" \
      "$HELPER_ROOT/state/$TASK.resume.json" \
      "$HELPER_ROOT/state/retention/$TASK.json" 2>/dev/null
```

Use `state/<task>.json` for the launch record and
`state/<task>.resume.json` for the current/stopped generation, claims, and
fences. Record those values before stopping the API. A retention record is
checked with the read-only command:

```sh
home-agents-cleanup retention \
  --workspace-root "$HELPER_ROOT" \
  --task "$TASK"
```

A retention record or a workspace/session artifact means the task is still
within the retention lifecycle. It does not authorize deletion or resume by
itself.

## 2. Freeze the task

Stop the API before making any changes. Do not restart it while the old writer
may still be alive.

Stopping the API attempts to cancel every other task, including queued tasks;
cancellation can fail (for example when metadata journal persistence fails), so
check the other tasks' states and confirm cancellation outcomes rather than
relying on shutdown alone. The exception is a queued `resume_launch` task on a
configured helper. Confirm that cancelling the other tasks is acceptable before
stopping the API.

```sh
systemctl stop home-agents
```

After the API has stopped, re-read the helper launch and resume records and the
persisted attempt metadata. Confirm that the latest persisted attempt is still
`queued` at `resume_launch`. If the task ID, attempt ID, generation, stopped
generation, claim state, or fence no longer matches the observation from step 1,
or any required state cannot be confirmed, do not stop any unit or change
anything else. Keep the task quarantined and restart the investigation.

Before relying on SQLite, inspect the pending metadata journal for the
configured database. An interrupted cancellation can leave a recovery intent
while SQLite still shows the older `queued` attempt; applying reconciliation
replaces that per-task intent with a new metadata update, preventing the old
intent from replaying at startup. If any intent is pending, keep the task
quarantined until it is resolved. For the NixOS module default
(`/var/lib/home-agents/state.db`), the journal directory is
`/var/lib/home-agents/state.db.journal`; adjust paths for `HOME_AGENTS_DATABASE`:

```sh
DATABASE=/var/lib/home-agents/state.db
ls -la "$DATABASE.journal"
sqlite3 -readonly "$DATABASE" \
  "select attempt_id, state, step from attempts where task_id = '$TASK' order by ordinal desc limit 1;"
```

The helper and any old unit are separate from the API process. Do not stop a
unit until it is identified as belonging to this task.

## 3. Stop or confirm the old writer

The nspawn unit name is `home-agents-<task-id>-<generation>`:

```sh
: "${TASK:?Set TASK to the verified task ID}"
: "${GENERATION:?Set GENERATION to the verified generation}"
UNIT="home-agents-$TASK-$GENERATION"
systemctl status "$UNIT"
```

Confirm that the unit is the task's unit, then stop it if it is still active:

```sh
systemctl stop "$UNIT"
systemctl show -p ActiveState -p SubState -p MainPID "$UNIT"
```

Do not stop an unrelated unit and do not kill a process solely because its
command line matches. After the unit is inactive, verify that no helper claim is
pending, no resume lock is held, and no session writer is still appending. Keep
the session directory read-only during this check.

A surviving process, an active claim, an unreadable fence, or a changing session
file means the writer is not proven gone. Return to quarantine; do not resume or
re-execute.

## 4. Record the evidence

Record the reason, operator, time, task ID, attempt ID, generation, unit state,
claim state, and the commands used in the incident record. Do not paste secrets
or full prompts into the record. The task log is evidence, not an authorization
channel.

## 5. Terminal state

After the old writer is proven gone, use the local reconcile command. Without
`--apply` it only verifies that the attempt is still the retained
`queued`/`resume_launch` attempt:

```sh
: "${TASK:?Set TASK to the verified task ID}"
: "${ATTEMPT:?Set ATTEMPT to the verified attempt ID}"
: "${DATABASE:?Set DATABASE to the metadata database}"
: "${LOG_ROOT:?Set LOG_ROOT to the API log root}"

home-agents-reconcile \
  --database "$DATABASE" \
  --log-root "$LOG_ROOT" \
  --task "$TASK" \
  --attempt "$ATTEMPT" \
  --reason "verified old unit inactive"
```

Use the API's configured log root, not a guessed sibling path. The Nix module
default is `/var/lib/home-agents/logs`. Apply the transition with the same
verified values:

```sh
home-agents-reconcile \
  --database "$DATABASE" \
  --log-root "$LOG_ROOT" \
  --task "$TASK" \
  --attempt "$ATTEMPT" \
  --reason "verified old unit inactive" \
  --apply \
  --confirm "$TASK"
```

The command re-checks the attempt under the metadata lock, transitions it to
`failed`, clears the `resume_launch` step, and appends the reason to the task
log. It does not stop units or verify that the old writer is gone; that remains
the operator's prerequisite. Run it only with the API stopped and never run two
reconcile commands concurrently; the metadata store is single-writer. The old
unit and session writer must already be gone: the command validates existing
log sequences but cannot serialize against a live external writer.

If the state transition succeeds but the task-log write fails, the command exits
non-zero with `task transitioned to failed but log write failed`. The attempt is
already failed and cannot be reconciled again; record the reason manually in the
incident record and inspect the log path before restarting the API.

If the command refuses because the attempt changed or is no longer pending, do
not edit the SQLite metadata directly, do not delete the pending journal, and
do not rewrite the JSONL log. Keep the task quarantined and restart the
investigation. The task ID remains reserved, and the workspace, session,
retention record, and audit stream remain in place.

## 6. Re-execution

After the old writer is proven gone and the attempt is moved to a failed
terminal state by a supported mechanism, re-execution is a new task or an
explicit resume. It is never an automatic relaunch and never a reuse of the
retained task ID.

## Related documents

- [`cleanup.md`](./cleanup.md), retention inspection, deletion, and recovery
- [`http-api.md`](./http-api.md), startup reconciliation and session state
- [`adr/0027-security-first-scope.md`](./adr/0027-security-first-scope.md),
  security-first scope and reconciliation policy
