# ADR-0014: Web UI first slice

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-09
- Source: Implementation plan M6 (phase f)
- Deciders: User (on acceptance)

> This ADR records a development-only first slice. It does not select a production hosting path, authentication mechanism, or the final web UI architecture.
>
> Implementation status (current): the read-only first slice was extended by ADR-0015 through ADR-0019, ADR-0028, ADR-0029, ADR-0030, ADR-0031, and ADR-0032; `docs/web-ui.md` describes the current development client.

## Context

M6 calls for an Elm client of the canonical HTTP API with task creation, task detail, and session history. The API already exposes persisted sessions through `GET /v1/sessions/{session_id}`. The remaining M6 screens depend on open questions: the additional-instruction API is undefined (G5), log streaming uses an unconfirmed SSE proposal, and production hosting must not expose the raw HTTP API through ingress.

A full task list and creation flow would also require deciding how the web client selects repositories, models, and resources, and how a non-loopback listener is authenticated. Those are not settled.

## Confirmed constraints

- The HTTP API remains canonical; the web UI must not implement task operations a second way.
- Do not expose the raw HTTP API through ingress.
- A working additional-instruction control requires a confirmed API. Until then, it must be disabled or hidden with an explicit reason (implementation plan M6).
- Log streaming uses SSE only as a proposal; another mechanism is allowed with an ADR reason.
- The application must not treat a self-declared client label as authentication.

## Proposal

Build the first slice as a read-only task inspector for one task ID.

- The page calls only `GET /v1/sessions/{task_id}`. It shows the task ID, current state, prompt, client label, created/updated times, changed files, log cursor, and the attempt history. The last attempt is marked current; earlier attempts remain visible.
- Values from the API are rendered as text, not HTML.
- The page sends no mutating request. A development-only Node proxy accepts only `GET /api/v1/sessions/<task_id>` and forwards it to `HOME_AGENTS_API_URL`; it rejects other methods with `405` and other API paths with `404`.
- The development server accepts only a loopback bind and has no authentication. It validates the incoming Host authority against loopback names before dispatch and is not a production listener; it must not be placed behind ingress.
- The Elm response decoders are hand-written for this single response shape. The plan's `servant-elm` generation remains the target when the web API surface grows; duplicating a large contract is not proposed here.
- The first slice omits task listing, task creation, cancellation, resume, additional instructions, log streaming, and automatic refresh. The operator reloads explicitly.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Start with task list and creation | Requires repository/model/resource selection and a hosting/auth decision before the first useful screen |
| Serve the bundle from the Haskell API | One origin but adds a production static route and a listener decision to this slice |
| Use `elm reactor` directly | Elm reactor's origin differs from the API, and the API has no CORS policy; a local proxy keeps the production API unchanged |
| Wait for `servant-elm` generation | Avoids hand-written decoders but blocks a small read-only screen on a generation setup that the current API type does not yet need |

## Consequences

- The first screen is useful against the already-persisted session data without a runner or retention change.
- The development proxy is another local component; it is deliberately outside the production service and module.
- Hand-written decoders can drift from the Haskell response. Tests decode a fixture, but they do not prove the Haskell encoder and Elm decoder stay in sync. Generate the types before the response shape expands.
- Task-ID validation exists in the Haskell API, TypeScript adapter, Elm client, and development proxy. The rules agree today; a future grammar change must update all four validators and their tests.
- The page has no authentication and no task discovery; it is suitable only for a trusted operator on loopback.
- Production hosting, authentication, SSE, and additional instructions remain open.

## Open questions

- What production hosting path and authentication mechanism should serve the web client?
- When will `servant-elm` generation replace the hand-written decoders?
- Is SSE required for log updates, or is polling sufficient for M6?
- Will an additional-instruction API be defined before the detail screen exposes that control?

## References

- `docs/implementation-plan.md`, M6
- ADR-0002, HTTP and MCP contract
- ADR-0012, session identity and read boundary

## Acceptance scope (ADR-0027)

Accepted for the development-only UI slice. Production hosting, authentication, and restricted API routing are not accepted here.
