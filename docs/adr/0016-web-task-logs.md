# ADR-0016: Web task logs

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-10
- Source: Implementation plan M6 (phase f)
- Deciders: User (on acceptance)

> This ADR records a development-only read-only log view. It does not select a production hosting path, log retention policy, redaction policy, or streaming mechanism.
>
> Implementation status (current): the web client loads logs immediately when a task is selected (one initial page plus up to 19 follow-up pages of 1,000 entries, 20 pages total) and polls task/session updates every five seconds; when logs remain ready, polling continues fetching entries after the current cursor. It presents parsed assistant/tool/stderr events as described in ADR-0031 and `docs/web-ui.md`. SSE remains unadopted.

## Context

ADR-0014 and ADR-0015 added a read-only task inspector and session list. The API already exposes bounded task logs through `GET /v1/tasks/{task_id}/logs?since=<seq>&limit=<n>`, and the session detail response includes a log cursor. Operators need to see what happened in a selected task without leaving the page.

Logs can contain sensitive data. Loading them eagerly for every listed task would increase exposure and traffic.

## Confirmed constraints

- The HTTP API remains canonical; the page must not implement log access a second way.
- Do not expose the raw HTTP API through ingress.
- Keep the development-only boundary: loopback listener, no authentication, no production listener.
- Render log text as text, not HTML.

## Proposal

Add an on-demand read-only log view to the existing detail screen.

- Show a `Load logs` control; do not fetch logs for the session list or for unselected tasks.
- Load the first bounded page from the beginning with `limit=100`, then load newer entries with the returned cursor and append them.
- Render the sequence number, timestamp, stream, level, and message as text. The page does not claim to redact secrets.
- If the log cursor expires, tell the operator to reload the logs. A stale log response must not appear after the selected task changes.
- Extend the development proxy only for validated `GET /v1/tasks/<task-id>/logs` queries. Other paths, methods, query keys, and duplicate query keys remain rejected before upstream.
- Do not add polling, SSE, or automatic refresh. Those depend on the still-unconfirmed streaming decision.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Load logs eagerly with the session list | Increases traffic and exposes log contents for tasks the operator did not select |
| Return all logs in one response | Ignores the API's bounded pages and can exceed the response cap |
| Add SSE now | The streaming proposal is unconfirmed and would expand the proxy and deployment scope |
| Add redaction in the browser | Does not protect logs in transit and would imply a security guarantee the page cannot make |

## Consequences

- The detail screen shows why a task reached its state without requiring a separate HTTP client.
- Logs remain opt-in, so merely viewing the session list does not expose them.
- The browser displays raw log messages. Operators must treat the local development page as trusted and must not expose it through ingress.
- The log view is a snapshot; the operator reloads or loads newer entries explicitly.
- Production hosting, authentication, retention, redaction, and streaming remain open.

## Open questions

- What production hosting and authentication path should serve logs?
- Should the server redact or truncate log fields before they reach the web client?
- Is SSE required for log updates, or is manual reloading sufficient for M6?
- What retention limits apply to logs?

## References

- `docs/implementation-plan.md`, M6
- ADR-0002, HTTP and MCP contract
- ADR-0009, metadata and log storage
- ADR-0014, Web UI first slice
- ADR-0015, Web session list

## Acceptance scope (ADR-0027)

Accepted with polling-only log updates. SSE and automatic refresh are not adopted.
