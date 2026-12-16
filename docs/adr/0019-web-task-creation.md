# ADR-0019: Web task creation

- Status: **Accepted** (development-only; production write authorization remains open)
- Date: 2026-12-10
- Source: Implementation plan M6 (phase f)
- Deciders: User (on acceptance)

> This ADR proposes a development-only task-creation form. It does not select a
> production hosting path, authentication mechanism, repository/model policy, or
> production write authorization.
>
> Implementation status (current): the runner clamps the effective execution
> timeout to 86400 seconds while the HTTP API validation accepts a larger
> positive value and no new API upper bound is imposed by this ADR.

## Context

Task creation is the remaining functional M6 screen. The canonical API already
accepts `POST /v1/tasks` with a prompt and optional repository, model, and
resource overrides. The web page can list, inspect, cancel, and resume tasks, but
an operator still needs another client to start one.

The API has no discovery endpoint for allowlisted repositories, available models,
or resource defaults. ADR-0014 deferred creation because repository/model/resource
selection and non-loopback authentication were unresolved. Those questions remain
open. Creation also starts code execution and consumes resources, so it needs a
stronger boundary than the read-only screens. Resource overrides are especially
uncertain: the API rejects non-positive values but does not establish upper bounds
for CPU, memory, or timeout.

## Confirmed constraints

- The HTTP API remains canonical; the page must not create tasks a second way.
- Do not expose the raw HTTP API through ingress.
- Keep the development boundary: loopback listener, no authentication, no
  production listener.
- Do not treat a client label or an `Origin` header as authentication.
- `research_repository` remains unavailable until the nspawn and egress paths are
  designed; do not expose it in this form.
- A `202` response means accepted, not completed.

## Proposal

Add a development-only creation form without introducing discovery or settling
repository/model/resource policy.

- Require a prompt. Expose optional repository and model fields. A blank repository
  uses the API's workspace default; a blank model uses the server default. Enter
  repository IDs and models as text and let the API validate them against its
  configured allowlist and model rules. Do not expose CPU, memory, or timeout
  overrides in this version; use the server's configured defaults until upper
  bounds and units are settled.
- Do not add a repository/model discovery endpoint. The form labels the
  repository as an allowlist ID and reports validation errors from the API rather
  than claiming to enumerate available values.
- Use a review step before submission: show the exact payload, including
  `server default` for omitted repository/model values and for resources, then
  require a separate create action. Do not submit on the first click.
- Send exactly `POST /api/v1/tasks` with no query string. The development proxy
  requires a loopback Host, an exact same-origin `Origin`, `Content-Type:
  application/json`, a declared body no larger than 256 KiB, and no
  `Transfer-Encoding`. It also checks the bytes actually received, rejects
  incomplete or oversized bodies, and opens the upstream connection only after a
  complete valid body. It forwards the JSON body but not `Origin`, and adds the
  self-declared `web-dev` client label.
- Treat `202` as an accepted task ID. Hold and display the ID, then load the
  task detail. A failed detail load must not turn the accepted creation into a
  creation failure or trigger another POST; retry only the detail read. If the
  POST response is lost or a 5xx response leaves the outcome ambiguous, show
  `Task acceptance unknown` and direct the operator to the session list without
  automatic retry. Bound the browser wait and the proxy's upstream request so a
  hung response reaches the same unknown state instead of leaving the form
  pending forever. Surface API validation, repository, and model errors without
  retrying automatically.
- Keep creation, additional-instruction delivery, log streaming, production
  hosting, authentication, and audit identity scoped separately. Creation is a
  development-only write, not a production authorization design.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Wait for production authentication | Keeps the write surface minimal but leaves the last functional M6 screen incomplete |
| Hard-code one repository and model | Avoids input design but cannot exercise the API's task-specific overrides and hides the selection decision |
| Add repository/model discovery endpoints first | Cleaner future UX but expands the API and configuration contract before those policies are decided |
| Put the form behind ingress without authentication | Unacceptable: it would expose code execution to the network |
| Expose `research_repository` | The read-only repository path is blocked until nspawn and egress isolation exist |

## Consequences

- The development page gains a third mutating route and can launch code, not only
  stop or continue existing work. The loopback and same-origin checks are safety
  controls, not authorization.
- Free-text repository and model inputs can fail server validation; the page must
  show those errors rather than implying discovery or guaranteed availability.
- Resource overrides are not exposed in this version; the server's configured
  defaults apply. Adding them requires a separate decision about upper bounds and
  units.
- Production creation authorization, CSRF strategy beyond the development
  origin, audit identity, and repository/model discovery remain open.

## Open questions

- Is free-text repository/model entry acceptable for the development-only form,
  or should creation wait for discovery endpoints?
- When should CPU, memory, and timeout overrides be exposed, and with which
  server-enforced upper bounds and units?
- Should creation require an additional confirmation beyond the review step?
- Should a development-created task carry a distinct audit record?

## Addendum (2026-12-13): development-only timeout override

The development-only task creation form may expose
`resources.timeout_seconds`.

- The form accepts integer values from 1 to 86400 seconds
  (24 hours), inclusive. A blank value uses the server default.
- The 24-hour upper bound is a development UI guardrail against
  accidental input, not an HTTP API contract or an enforced
  resource policy.
- The HTTP API retains its existing timeout validation semantics.
  This change introduces no new upper bound for API clients.
- CPU and memory overrides remain hidden because the runner does
  not apply them.
- The loopback, same-origin, review-before-create, and no-ingress
  boundaries remain unchanged.
- Production write authorization, resource limits, and the
  concrete defaults discussed in ADR-0004 remain open.

## References

- `docs/implementation-plan.md`, M6
- ADR-0002, HTTP and MCP contract
- ADR-0014, Web UI first slice
- ADR-0018, Web task resume
