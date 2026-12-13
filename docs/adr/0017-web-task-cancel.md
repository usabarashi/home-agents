# ADR-0017: Web task cancellation

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-10
- Source: Implementation plan M6 (phase f)
- Deciders: User (on acceptance)

> This ADR records a development-only cancel action. It does not select a
> production hosting path, authentication mechanism, or a production write
> boundary.

## Context

M6 requires the detail screen to cancel a running task. The canonical API already
exposes `POST /v1/tasks/{task_id}/cancel`; it returns `200` with `cancelled` for a
queued task and `202` with `cancelling` for a live task. ADR-0014 through
ADR-0016 kept the web client read-only because production hosting and
authentication remain undecided.

A browser write to a loopback development server is exposed to cross-site
requests. The proxy's Host check does not prevent a page on another origin from
sending a bodyless POST to `127.0.0.1`.

## Confirmed constraints

- The HTTP API remains canonical; the page must not implement cancellation a
  second way.
- Do not expose the raw HTTP API through ingress.
- Keep the development-only boundary: loopback listener, no authentication, no
  production listener.
- Do not treat a client label or an Origin header as authentication.

## Proposal

Add an explicit two-step cancel action to the existing detail screen.

- Show `Cancel task` only for `queued`, `starting`, or `running` tasks. Require a
  separate `Confirm cancel` action; do not send a request on the first click.
- Send exactly `POST /api/v1/tasks/<task-id>/cancel` with an empty body. Treat
  `200` and `202` as acknowledgements, not proof that the task has stopped.
  Update the displayed state from the response, then refetch the detail for the
  authoritative state.
- Ignore cancellation acknowledgements and detail refreshes that do not match
  the selected task and their current request token. A refresh that started
  before cancellation must not restore the old state. Block a new refresh while
  cancellation is pending; keep displaying a cancellation failure even if a
  later detail fetch shows a terminal state.
- When a session-list response arrives, keep the selected detail's state and
  update time unless the list row has a strictly newer timestamp. The API
  encodes timestamps as UTC with a `Z` suffix and up to 12 fractional digits;
  the client compares fixed-width normalized strings, and a non-UTC timestamp
  is not treated as newer.
- Extend the development proxy only for that exact path. Reject query strings,
  other paths and methods, a non-loopback Host, and any `Origin` that is not
  exactly the validated loopback origin. Reject a non-zero `Content-Length` or
  any `Transfer-Encoding` before opening the upstream request. Do not forward
  `Origin` upstream and do not forward a request body.
- Keep creation, resume, additional instructions, log streaming, production
  hosting, and authentication out of this slice.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Keep cancellation out of the web UI | Leaves an M6 acceptance criterion unmet and forces operators to use another client |
| Send the POST from the browser directly to the API | Requires a production CORS policy and exposes the API origin to the page; the dev proxy remains the boundary |
| Cancel on a single click | Faster, but a destructive action with no confirmation is easy to trigger accidentally |
| Add a full production write authentication scheme | Required before non-loopback hosting, but that decision is still open and outside this development slice |

## Consequences

- The development page is no longer read-only; cancellation is its only write.
- The proxy now has a narrow mutating route. Its exact-path, bodyless-request,
  same-origin, and loopback checks must be reviewed whenever the route changes.
- A `202` response does not mean the task reached `cancelled`. The page shows
  the acknowledged state and refetches, but the operator may need to refresh
  again after teardown completes.
- The local server remains unsuitable for ingress and has no authentication.
- Production write authorization, CSRF strategy beyond same-origin development,
  and audit logging remain open.

## Open questions

- What production hosting path and authentication mechanism should serve the web
  client, including its write operations?
- Should cancellation require an audit record or an operator identity?
- Should the production UI poll for completion or use the unconfirmed SSE
  proposal?

## References

- `docs/implementation-plan.md`, M6
- ADR-0002, HTTP and MCP contract
- ADR-0014, Web UI first slice
- ADR-0015, Web session list
- ADR-0016, Web task logs

## Acceptance scope (ADR-0027)

Accepted for the development-only cancellation flow. Production hosting, authentication, and polling/SSE choices are not accepted here.
