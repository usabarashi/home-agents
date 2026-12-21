# ADR-0028: Web follow-up instructions

- Status: **Accepted** (development-only; production write authorization remains open)
- Date: 2026-12-15
- Source: User request for Cursor Agent-like iteration in the web UI
- Deciders: User

> **Update:** `POST /v1/tasks/{task_id}/messages` now also accepts a running task by
> cancelling the current attempt, waiting for it to stop, and starting a new
> attempt with the supplied prompt. If the attempt does not stop in time, the
> endpoint returns `409 task_not_resumable`; the instruction is not applied, but
> a cancel request was sent and the attempt may still be stopping. The running Pi
> process is still not steered in place. The historical decision text below is
> retained for context.
>
> This ADR accepts a terminal-task follow-up path. It does not add steering of a
> running Pi process, production authentication, or a general file editor.

## Context

The web UI could create, list, inspect, cancel, and resume a task, but its
additional-instruction control was disabled because ADR-0002 defines no endpoint
for it. Resume starts a new attempt with a fixed continuation prompt. That is
enough to retry a stopped task, but not enough to give the next attempt a new
instruction while keeping the existing workspace and Pi session.

ADR-0027 prohibited a runtime additional-instruction API. The user requested a
Cursor Agent-like follow-up loop, so this ADR supersedes that prohibition for
terminal tasks only. Live steering of a running attempt remains prohibited.

A Cursor Agent-like loop needs a user instruction after one attempt finishes. Pi
is launched as a one-shot process per attempt, so the running process cannot be
steered through the current runner. Reusing the session in a new attempt is the
supported boundary.

## Confirmed constraints

- The HTTP API remains canonical; the web UI must not start attempts by itself.
- A follow-up must reuse the task workspace and the validated Pi session.
- The existing resume guards remain in force: terminal, non-interrupted attempt,
  no live runner, unprivileged API process, valid session header and workspace.
- The original task prompt is not rewritten. The instruction belongs to the new
  attempt.
- Do not add production authentication or expose the raw API through ingress.
- Do not silently retry when the acceptance outcome is unknown.

## Decision

Add `POST /v1/tasks/{task_id}/messages` with a JSON body `{ "prompt": "..." }`.

- The endpoint appends one new `queued` attempt, validated and launched through
  the same path as resume. Resume keeps its fixed prompt; the message endpoint
  uses the supplied prompt.
- The prompt is subject to the existing 128 KiB limit and must not be blank.
- Only a terminal, non-interrupted task whose runner supports resume is eligible.
  A running task returns `409 task_not_resumable`; it is not steered.
- The response is the same shape as resume:
  `202 { task_id, attempt_id, state }`.
- The accepted prompt is stored on the attempt and exposed as `prompt` in the
  session attempt view. Existing rows without a prompt decode as `null`.
- The web UI shows the instruction field only for eligible terminal tasks. It
  sends exactly one request, keeps the draft until acceptance, and shows an
  unknown outcome instead of retrying automatically.
- The development proxy accepts only the exact task-ID path, a same-origin
  `Origin`, `application/json`, and a declared body within the existing size
  limit. It adds the `web-dev` label and does not forward `Origin`.
- SQLite schema version 2 adds a nullable `prompt` column to `attempts` and
  migrates a version 1 database in place.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Steer the running Pi process through RPC or stdin | The current runner launches one-shot Pi processes; delivery and recovery are not implemented or verified |
| Create a new task with the old context copied into the prompt | Avoids a schema change but loses the Pi session and workspace continuity |
| Reuse the fixed resume prompt only | Already implemented, but cannot carry a new user instruction |
| Allow follow-ups only through a local CLI | Keeps the API small but cannot support the requested web workflow |

## Consequences

- A finished task can be iterated from the web UI without losing its workspace.
- The attempt history now records what each attempt was asked to do.
- The SQLite schema is version 2. Older databases are migrated when opened;
  attempts written before the migration have no prompt.
- The API, dev proxy, Elm decoder, and tests all need to agree on the new route
  and attempt field.
- A follow-up is not live collaboration. The user must wait for the current
  attempt to finish before sending another instruction.
- The web UI remains a development client until production hosting and write
  authorization are decided.

## Open questions

- Should a running task support live steering, and which Pi delivery mechanism is
  reliable enough?
- Should resume accept an operator-supplied prompt instead of the fixed one?
- How should multiple human operators coordinate instructions for one task?

## References

- ADR-0002, HTTP API and MCP contract
- ADR-0005, Pi invocation contract
- ADR-0018, Web task resume
- ADR-0027, Security-first scope decisions
