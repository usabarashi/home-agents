# ADR-0015: Web session list

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-09
- Source: Implementation plan M6 (phase f)
- Deciders: User (on acceptance)

> This ADR records the second development-only web slice. It does not select a production hosting path, authentication mechanism, or the final web UI architecture.
>
> Implementation status (current): the web client now polls the session list and selected task every five seconds and automatically loads logs (ADR-0031/current `docs/web-ui.md`); the session list still uses the same `GET /v1/sessions` cursor contract.

## Context

ADR-0014 added a read-only inspector for one task ID. The API already exposes `GET /v1/sessions`, so an operator can discover persisted tasks without knowing an ID in advance. Task creation, hosting, authentication, SSE, and additional instructions are still unresolved, so the next useful step is read-only discovery.

## Confirmed constraints

- The HTTP API remains canonical; the page must not implement task operations a second way.
- Do not expose the raw HTTP API through ingress.
- Keep the development-only boundary: loopback listener, no authentication, no production listener.
- Do not treat a client label as authentication.

## Proposal

Add a read-only recent-session list to the same page.

- Load the first page with `GET /v1/sessions?limit=50`; load older pages with the returned cursor.
- Show each summary's task ID, state, prompt excerpt, repository, client label, and update time. Selecting a summary loads the existing task detail view.
- Keep the manual task-ID lookup as an alternative when the task is not in the loaded pages.
- Extend the development proxy only for validated list queries and the existing detail route. Other paths, methods, and query parameters remain rejected before any upstream request.
- Keep the page strictly read-only. It does not create, cancel, or resume tasks, and it does not add log streaming or automatic refresh.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Keep only manual task-ID lookup | Avoids another proxy route, but requires the operator to know an ID and does not provide session discovery |
| Add task creation now | Requires repository/model/resource selection and a hosting/authentication decision that are not settled |
| Load every session without pagination | Simpler client, but does not follow the API's cursor contract and can produce an unbounded response |
| Add a separate task-list page | More routing and navigation than this development-only slice needs |

## Consequences

- The operator can discover persisted tasks without knowing an ID.
- The list is a snapshot; it does not refresh automatically and may become stale while open.
- The client adds a second response decoder and a second proxy route. The proxy query validation is intentionally narrower than the API.
- Session summaries are metadata only; logs remain behind the existing log API and are not embedded in the list.
- Production hosting, authentication, SSE, and task creation remain open.

## Open questions

- What production hosting path and authentication mechanism should serve the web client?
- Should the list auto-refresh, and if so with polling or SSE?
- When will `servant-elm` generation replace the hand-written list and detail decoders?

## References

- `docs/implementation-plan.md`, M6
- ADR-0002, HTTP and MCP contract
- ADR-0012, session identity and read boundary
- ADR-0014, Web UI first slice

## Acceptance scope (ADR-0027)

Accepted for the development-only session list. Production hosting and authentication are not accepted here.
