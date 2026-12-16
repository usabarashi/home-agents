# ADR-0018: Web task resume

- Status: **Accepted** (development-only; production write authorization remains open)
- Date: 2026-12-10
- Source: Implementation plan M6 (phase f)
- Deciders: User (on acceptance)

> This ADR proposes a development-only resume action. It does not select a
> production hosting path, authentication mechanism, or production write
> authorization.
>
> Implementation status (current): local and nspawn resume are implemented
> (ADR-0022), and the development web client supports resume and follow-up
> instructions for both runners; the nspawn runner no longer returns
> `501 resume_unavailable`.

## Context

M6 requires a session to be opened and resumed. The canonical API already
exposes `POST /v1/tasks/{task_id}/resume`; it appends a new attempt and continues
the task's Pi session. The local runner supports resume, while the nspawn runner
returns `501 resume_unavailable` until workspace retention and helper restart
semantics are designed. Resume rejects interrupted tasks, missing workspaces,
missing sessions, live runner ownership, and execution as root.

ADR-0017 added cancellation as the development client's only write. Cancellation
asks existing work to stop. Resume differs: it starts a new attempt that can
modify the workspace and consume model and host resources. That difference needs
an explicit boundary before the route is exposed, even on loopback.

## Confirmed constraints

- The HTTP API remains canonical; the page must not implement resume a second
  way.
- Do not expose the raw HTTP API through ingress.
- Keep the development-only boundary: loopback listener, no authentication, no
  production listener.
- Do not treat a client label or an `Origin` header as authentication.
- A `202` response is an acknowledgement, not proof that a new attempt started or
  that the previous attempt is no longer current.

## Proposal

Add resume first, and leave task creation deferred. Resume reuses an existing
task and has a narrower input surface than creation, which would still require
repository, model, and resource selection plus a production hosting decision.

- Show `Start a new attempt` only for a terminal, non-interrupted task. Require a
  separate confirmation; describe the effect as starting a new attempt rather
  than as a reversible action.
- Send exactly `POST /api/v1/tasks/<task-id>/resume` with no query string and no
  request body. The development proxy validates the loopback Host and requires
  an `Origin` exactly matching the validated loopback origin. It rejects a
  query string or body rather than stripping either and forwarding a resume. It
  does not forward `Origin`. It may add the self-declared client label
  `web-dev`; that label is metadata, not authentication.
- On confirmation, record the task and its current attempt, and disable another
  resume submission before sending the request. Keep that guard for the task if
  the operator navigates away and back.
- Treat `202` as an acknowledgement. Show the accepted attempt, then refetch the
  task detail for the authoritative state. Apply the provisional queued state
  only when the detail still shows the recorded predecessor; if it already shows
  the acknowledged or a later attempt, preserve that newer detail. Release the
  guard only when the detail shows the acknowledged attempt as current, or a
  later attempt. Then apply normal eligibility: a running attempt cannot be
  resumed, while an eligible terminal attempt requires a fresh confirmation.
- When a successful resume adds an attempt, reset cancellation tracking for the
  previous attempt and invalidate its pending cancellation token. Do not show an
  old cancellation acknowledgement against the new attempt.
- If the response is lost, malformed, or a 5xx response is returned, the POST may
  still have succeeded. Treat a 5xx response as unknown rather than definitive
  failure. Show `Resume outcome unknown` and offer only a read-only refresh, not
  another resume submission. A refetch that still shows the original terminal
  attempt does not by itself resolve that uncertainty.
- Map `501 resume_unavailable` to an explanation that the current runner does
  not support resume. Map `404` and `409` to visible errors without retrying
  automatically. A `409` may offer a manual retry only after the detail refetch
  it triggers has completed, because the conflict may have been caused by a
  still-live attempt.
- Guard resume requests and refreshes with the same task/request-token rules as
  cancellation. A stale response must not apply to a newly selected task or
  attempt.
- Do not add task creation, additional-instruction delivery, log streaming,
  production hosting, authentication, or audit identity in this slice.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Defer resume until production authentication exists | Keeps the write boundary minimal but leaves an M6 acceptance criterion unmet and blocks the local-first workflow |
| Enable resume without confirmation | Saves a click but hides that a new attempt can consume resources and modify the workspace |
| Send the POST directly from the browser to the API | Requires a production CORS policy and exposes the API origin; the development proxy remains the boundary |
| Implement creation and resume together | Creation still needs repository/model/resource selection and a hosting decision; combining them expands the write surface without resolving those choices |
| Add a production write authentication scheme | Required before non-loopback hosting, but that decision is outside this slice |

## Consequences

- The development page gains a second mutating route. Its exact-path, bodyless,
  same-origin, and loopback checks must be reviewed whenever it changes.
- Resume remains unavailable on the nspawn server through the API's existing
  `501`, so this does not make production resume work.
- A local resume can start another model run and modify the task workspace. The
  operator confirmation is a safety control, not authorization.
- The client guard survives task navigation inside the running page, not a page
  reload. After a reload, the page may offer resume again. The API allows at most
  one successor per predecessor: two requests that both read the same current
  attempt cannot both append. A later retry can observe a new resumable
  predecessor and legitimately start another attempt; this proposal does not
  claim cross-reload duplicate prevention.
- Production write authorization, audit identity, and CSRF strategy beyond the
  development origin remain open.

## Open questions

- Is a development-only resume exception acceptable before production write
  authorization is designed?
- Should resume carry a distinct audit record beyond the existing runner log
  entry?
- How should an operator clear `Resume outcome unknown` after verifying
  out-of-band that no new attempt exists, without risking a duplicate resume?
- Should the production UI poll for the new attempt or use the unconfirmed SSE
  proposal?

## References

- `docs/implementation-plan.md`, M6
- ADR-0002, HTTP and MCP contract
- ADR-0014, Web UI first slice
- ADR-0017, Web task cancellation
