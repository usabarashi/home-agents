# ADR-0002: HTTP API and MCP contract

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-11-30
- Source: Implementation brief sections 5.1, 8.2, and 9 (pre-holiday and phase a)
- Deciders: User (on acceptance)

> The source memo has no schemas, error representation, or client-attribution method. This ADR is a draft; field names, types, and status codes are not settled. M1 may translate this draft into Servant types while keeping it `Proposed`, and breaking changes are acceptable until it is confirmed.
>
> Implementation status (current): the operational API contract and route list are documented in `docs/http-api.md`. The implemented API includes additional publication, pull-request CI/merge/update, workspace-editing, and session routes beyond this initial draft; nspawn resume is implemented by ADR-0022 rather than returning `501 resume_unavailable`, and terminal follow-up uses ADR-0028. Response fields and cursor details marked provisional remain subject to that contract.

## Context

MCP and the web UI are clients of the same HTTP API. Task operations must not be implemented twice, so the contract lives in one place. The source memo settles the role of each tool and some inputs and outputs, but not the schemas.

Phase (a) acceptance covers `start_task` and `get_status`. Whether `cancel_task` and `get_logs` belong in phase (a) is unconfirmed. `list_sessions` and `get_session` belong to the persistence phase (e). The source memo defines no API or MCP tool for the web UI's "send an additional instruction" field.

## Confirmed constraints

- `start_task` submits a request and returns a task ID immediately. It starts the agent environment.
- `get_status` returns the state, the current step, recent logs, and changed files.
- `cancel_task` stops a running task.
- `get_logs(task_id, since)` returns detailed logs on demand and keeps `get_status` light.
- `list_sessions` lists past sessions.
- `get_session` returns the contents of one session.
- Completion is checked by polling. There is no blocking completion tool.
- Task logs record the requesting client.
- Secrets (LLM API keys, GitHub tokens, and so on) never enter the container. They are not passed over HTTP, MCP, or logs either.
- The web UI's create form can specify repository, prompt, model, and resources.
- Server-sent events for log streaming are an option, not a decision.

## Proposal

Everything below is a proposal, not a decision.

### 1. Basics

- Base path: `/v1`. The version is in the URL.
- Encoding: JSON (UTF-8). Field names use `snake_case`.
- Time: RFC 3339 (UTC), for example `2026-12-10T09:00:00Z`.
- IDs: Opaque strings. The `task_id` generation scheme (UUIDv7, ULID, and so on) is undecided. Clients do not parse them.
- Authentication: the phase (a) API binds to loopback and has no application authentication. Public exposure is behind an infrastructure-owned authenticated ingress. Do not add another auth mechanism to the API unilaterally. Loopback limits network reach, not credential access; it is not a credential boundary. See ADR-0004 for the phase (a) host-auth exception.
- Versioning: breaking changes go to `/v2`. Not confirmed.

### 2. Requesting-client attribution

- Proposal: an HTTP header `X-Home-Agents-Client` carrying a self-declared label, such as `personal-agent`, `mcp-inspector`, `web`, or `curl`.
- Optional companion header: `X-Home-Agents-Client-Version`.
- The API records the label in task metadata and JSONL logs. It is a label for audit and debugging, not an authenticated identity.
- Proposal: the MCP adapter derives the label from its own configuration (for example, an environment variable) and sets the header. It is not a tool argument. If one adapter serves multiple clients, the label cannot distinguish them; in that case a `client` tool argument is an alternative. Not confirmed.
- A missing label is recorded as `unknown`.
- Labels must not contain secrets or personal data. A length limit (for example, 64 characters) is proposed.

### 3. Endpoints (draft)

| Method | Path | Operation | Phase |
| --- | --- | --- | --- |
| `POST` | `/v1/tasks` | `start_task` | (a) |
| `GET` | `/v1/tasks/{task_id}` | `get_status` | (a) |
| `POST` | `/v1/tasks/{task_id}/cancel` (optional `attempt_id` query) | `cancel_task` | (a) API allowed; MCP exposure unconfirmed |
| `POST` | `/v1/tasks/{task_id}/resume` | `resume_task` | (e) local runner only |
| `GET` | `/v1/tasks/{task_id}/logs` | `get_logs` | (a) API allowed; MCP exposure unconfirmed |
| `GET` | `/v1/sessions` | `list_sessions` | (e) |
| `GET` | `/v1/sessions/{session_id}` | `get_session` | (e) |
| `POST` | `/v1/tasks/{task_id}/messages` | Additional instruction (terminal-task follow-up) | (f) accepted by ADR-0028; MCP exposure unconfirmed |
| `GET` | `/v1/tasks/{task_id}/events` | Log stream (SSE proposal) | (f) proposal only |
| `GET` | `/healthz` | Liveness | (a) minimal operational endpoint |

- `healthz` is an implementation detail for deployment and monitoring, not a new requirement.
- `messages` is defined by ADR-0028 as a terminal-task follow-up. `events` remains an unconfirmed proposal.
- The cancel endpoint's optional `attempt_id` query parameter is proposed; see section 6.

### 4. `start_task` (`POST /v1/tasks`)

Request (draft):

```json
{
  "prompt": "Fix the failing tests",
  "repository": "git@github.com:example/repo.git",
  "model": "opencode-go/deepseek-v4.1-flash",
  "resources": {
    "cpu": 2,
    "memory_mib": 4096,
    "timeout_seconds": 1800
  }
}
```

| Field | Type | Required | Meaning | Status |
| --- | --- | --- | --- | --- |
| `prompt` | string | Yes | The request | Source memo's "request (prompt)" |
| `repository` | string | No | Target repository | The web UI create form specifies it. MCP support is not specified |
| `model` | string | No | Model override. Defaults to configuration | Source memo settles per-task override |
| `resources.cpu` | number | No | CPU per task | Not specified. Provisional value in ADR-0004 |
| `resources.memory_mib` | number | No | Memory in MiB | Not specified |
| `resources.timeout_seconds` | number | No | Timeout in seconds | Not specified |

- ADR-0011 proposes replacing the free-form repository URL with an allowlisted `repository` ID and adding a separate `research_repository` field for read-only public repositories. The URL examples above remain draft until that boundary is accepted.
- The working directory when `repository` is omitted is undefined. A configured default workspace is one option, not a decision.
- The `resources` field names (`memory_mib` versus `memory`, whether to include units) are unconfirmed.
- Rejecting unknown fields with 400 is one option. Ignoring them for forward compatibility is another. Not confirmed.

Response (draft): `202 Accepted`

```json
{
  "task_id": "01JEXAMPLE..."
}
```

- `202` versus `200` is unconfirmed. `202` expresses that processing has not completed synchronously.
- The response does not wait for the environment to start. Observe `queued`, `starting`, or `running` through `get_status`.
- If acceptance fails (bad configuration, concurrency limit, and so on), return 4xx or 5xx with an error body.

### 5. `get_status` (`GET /v1/tasks/{task_id}`)

Response (draft): `200 OK`

```json
{
  "task_id": "01JEXAMPLE...",
  "attempt_id": "01JATTEMPT...",
  "state": "running",
  "step": "bash: npm test",
  "created_at": "2026-12-10T09:00:00Z",
  "updated_at": "2026-12-10T09:03:12Z",
  "started_at": "2026-12-10T09:00:02Z",
  "finished_at": null,
  "recent_logs": [
    {
      "seq": 42,
      "ts": "2026-12-10T09:03:10Z",
      "stream": "agent",
      "level": "info",
      "message": "running tests"
    }
  ],
  "changed_files": [
    "src/example.ts"
  ],
  "exit": null,
  "reason": null,
  "client": {
    "label": "personal-agent",
    "version": "1.0"
  }
}
```

| Field | Type | Meaning | Status |
| --- | --- | --- | --- |
| `task_id` | string | Task ID | Settled (needed in context) |
| `attempt_id` | string or null | Current attempt. See ADR-0001 | Proposal |
| `state` | string | Current attempt state (ADR-0001) | Source memo's "state" |
| `step` | string or null | Current step | Source memo's "current step" |
| `created_at` / `updated_at` | string | Creation and update times | Proposal |
| `started_at` / `finished_at` | string or null | Start and finish times | Proposal |
| `recent_logs` | array | Bounded tail of logs | Source memo's "recent logs". Bound is a proposal |
| `changed_files` | array of string | Changed files | Source memo's "changed files". Representation is a proposal |
| `exit` | object or null | Exit code and related data | Proposal |
| `reason` | string or null | Failure or interruption reason | Proposal (ADR-0001) |
| `client` | object | Requesting client | Source memo's "record the requester". Shape is a proposal |

- Proposal: `recent_logs` defaults to 50 entries and is capped at 200. `get_logs` returns the full stream.
- `state` reports the current attempt, not the whole task (ADR-0001). Resume starts a new attempt in `queued` and changes `attempt_id`.
- Proposal: `GET /v1/tasks/{task_id}?attempt_id=...` returns the status of the specified attempt. If the parameter is omitted, return the current attempt. This lets a client continue polling the attempt it requested cancellation for after a resume changes the current attempt. Unconfirmed. The cancellation procedure below depends on this lookup; if it is not adopted, use the fallback in that section.
- How `changed_files` is detected (git status versus tool events) is unconfirmed. Relative paths are proposed.
- How `step` is produced (running tool name versus a fixed stage) is unconfirmed.
- An unknown `task_id` returns `404` `task_not_found`. With the proposed `attempt_id` parameter, an attempt that does not belong to that task returns `404` `attempt_not_found`; do not reveal attempts from other tasks.
- In a terminal state (`succeeded`, `failed`, `cancelled`, `interrupted`), include `finished_at` and `reason` (and `exit` where relevant).
- The API does not prescribe a polling interval; that is an MCP adapter and web UI detail.

### 6. `cancel_task` (`POST /v1/tasks/{task_id}/cancel`)

Request (draft): no body, or

```json
{ "reason": "user request" }
```

Response (draft): `202 Accepted`

```json
{
  "task_id": "01JEXAMPLE...",
  "attempt_id": "01JATTEMPT...",
  "state": "cancelling"
}
```

- Cancellation targets the task's current attempt at the time the API processes the request. A `200`/`202` response identifies the targeted attempt with `attempt_id`. A `202` with `state: cancelling` means cancellation is pending for the identified attempt; poll that attempt for its terminal status. A `200` means the queued shortcut completed and the attempt is already cancelled. A stale-pin `409` returns the stale pin as `details.attempt_id` and, when known, the current attempt as `details.current_attempt_id`; it changes no attempt. The proposed behavior for a terminal current attempt is a `409` returning that attempt as `details.attempt_id` and its state.
- If a resume creates a newer attempt, a retry targets the then-current attempt, not necessarily the attempt the caller meant. An optional `attempt_id` query parameter is proposed to pin an attempt. Resolve the target and apply the transition atomically so a concurrent resume cannot redirect the cancellation:
  - Omitted: target the current attempt.
  - Supplied but not found under the task: return `404` `attempt_not_found`; do not reveal attempts from other tasks.
  - Supplied and found but not current: return `409` with code `attempt_not_current`; details identify the stale pin and, when known, the current attempt; do not affect the current attempt.
  - Supplied and current, terminal: proposed `409` with code `task_not_cancellable`, the attempt ID, and the terminal state.
  - Supplied and current, `cancelling`: return `202` idempotently.
  - Supplied and current, `queued` / `starting` / `running`: apply the normal outcomes below.

| Situation | HTTP | Body state |
| --- | --- | --- |
| Accepted; teardown is required | `202` | `cancelling` |
| Already `cancelling` | `202` (idempotent while the same attempt is current) | `cancelling` |
| Queued shortcut adopted and already complete | `200` | `cancelled` |
| Already terminal | `409` (proposal) | Error body with the current state |

- The default proposal sends cancellation through `cancelling`. ADR-0001 also allows a queued task to move directly to `cancelled`; if that shortcut is adopted, use `200 OK` with `state: cancelled`. The shortcut and its status are unconfirmed.
- The behavior for an already-terminal task is unconfirmed. The proposed default is `409 Conflict` with the current state and `attempt_id`; idempotent `202` is an alternative.
- A `202` with `state: cancelling` does not wait for teardown. A resume can change the current attempt or leave the old attempt `interrupted`.
  - With attempt-specific lookup: track the returned `attempt_id`, poll `get_status` for that attempt, and stop on any terminal state (`succeeded`, `failed`, `cancelled`, `interrupted`), not only `cancelled`.
  - Without attempt-specific lookup: poll the current task. If `attempt_id` changes before a terminal state, the old attempt's outcome is unknown; do not report it as cancelled. Use `get_session` or logs when available.
- A repeated `202` with `state: cancelling` is idempotent only while the same attempt is current and remains `cancelling`.
- After a resume, an unpinned retry targets the new current attempt. A retry carrying the old pin returns `409 attempt_not_current` and changes neither attempt.
- When `cancel_task` is exposed over MCP, `202 cancelling` (including a repeat while the same attempt is current) and `200 cancelled` from the queued shortcut map to tool success with `task_id`, `attempt_id`, and `state`. The terminal alternative's MCP result is unspecified until its HTTP response is decided. Map `409` to a tool error. Exposure in phase (a) is unconfirmed.
- Whether `cancel_task` and `get_logs` are exposed as phase (a) MCP tools is unconfirmed. They may exist in the API without appearing in the MCP tool list.

### 7. `resume_task` (`POST /v1/tasks/{task_id}/resume`)

Request (draft): no body.

Response (draft): `202 Accepted`

```json
{
  "task_id": "01JEXAMPLE...",
  "attempt_id": "01JATTEMPT...",
  "state": "queued"
}
```

- The current attempt must be terminal. A non-terminal task, or a task whose runner is still cleaning up, returns `409 task_not_resumable`. An `interrupted` attempt returns `409 resume_interrupted_unverified`; an empty runner registry does not prove that an old process is gone.
- The new attempt reuses the task specification, workspace, and Pi session. The API sends a fixed continuation message, not the original prompt again. This message and the following behavior are provisional.
- If the task workspace or a Pi session matching the task ID and canonical workspace is missing, return `409 resume_workspace_missing` or `409 resume_session_missing`; do not silently start a fresh session.
- Only one concurrent resume appends an attempt. Losing requests return `409 task_not_resumable`.
- A resumed attempt is marked internally as `resume_launch` until the runner takes ownership. If the API stops before ownership transfer, startup fails that queued attempt with `startup_error` instead of leaving it queued without a runner.
- The local runner supports this endpoint. The nspawn runner returns `501 resume_unavailable` before changing metadata because workspace retention and restart-after-stop are not implemented.
- Resume does not prove that an old process is gone. The operator must verify cleanup before resuming an `interrupted` task (ADR-0013).

### 8. `get_logs` (`GET /v1/tasks/{task_id}/logs?since=...&limit=...`)

| Query | Type | Required | Meaning | Status |
| --- | --- | --- | --- | --- |
| `since` | string | No | Return logs after this cursor | Source memo's `since`; format unspecified |
| `limit` | number | No | Maximum entries | Proposal |

Response (draft):

```json
{
  "entries": [
    {
      "seq": 43,
      "ts": "2026-12-10T09:03:11Z",
      "stream": "runner",
      "level": "info",
      "message": "pi exited with code 0"
    }
  ],
  "next_cursor": "43"
}
```

- Proposal: `since` is an opaque cursor from the previous `next_cursor`. Accepting an ISO 8601 timestamp is an alternative. Not confirmed.
- Omitting `since` returns from the beginning; `recent_logs` in `get_status` returns only the tail.
- Pagination and the name `next_cursor` are unconfirmed.
- The entry shape (`seq`, `ts`, `stream`, `level`, `message`) is a proposal. Normalize Pi events rather than returning them raw; add a `raw` field if raw events are needed (proposal).
- Never log secrets, authorization headers, or environment values. Redact before output.

### 9. `list_sessions` and `get_session`

> Implementation note (2026-12-08): ADR-0012 confirms that a session is exactly one task, so `session_id` equals `task_id`. The response fields and pagination below remain a proposal.


`GET /v1/sessions?limit=50&cursor=...` (draft)

```json
{
  "items": [
    {
      "task_id": "01JEXAMPLE...",
      "created_at": "2026-12-10T09:00:00Z",
      "updated_at": "2026-12-10T09:10:00Z",
      "state": "succeeded",
      "prompt_excerpt": "Fix the failing tests",
      "repository": "git@github.com:example/repo.git",
      "client": { "label": "personal-agent" }
    }
  ],
  "next_cursor": "..."
}
```

- Filters (client, state, time range) and pagination are unconfirmed.
- Whether the session ID equals `task_id` is unconfirmed. Under ADR-0001's attempt proposal, a task is the session unit and attempts are its history.

`GET /v1/sessions/{session_id}` (draft)

```json
{
  "session": {
    "task_id": "01JEXAMPLE...",
    "created_at": "2026-12-10T09:00:00Z",
    "updated_at": "2026-12-10T09:10:00Z",
    "state": "succeeded",
    "prompt": "Fix the failing tests",
    "repository": "git@github.com:example/repo.git",
    "client": { "label": "personal-agent" }
  },
  "attempts": [
    {
      "attempt_id": "01JATTEMPT...",
      "state": "succeeded",
      "started_at": "2026-12-10T09:00:02Z",
      "finished_at": "2026-12-10T09:10:00Z"
    }
  ],
  "changed_files": ["src/example.ts"],
  "log_cursor": "0"
}
```

- Whether to embed the full conversation and logs or reference `get_logs` is unconfirmed. Referencing avoids large responses.
- `log_cursor` reflects the logs currently loaded into the API cache. If a task's JSONL load failed at startup, the cursor is `0`; clients should treat that as re-reading from the beginning.
- The source memo does not define what "session contents" includes, so this shape is only a proposal.

### 10. MCP tools (draft)

| Tool | Input | Output | Exposed in phase (a) |
| --- | --- | --- | --- |
| `start_task` | `prompt` (required), `repository`?, `model`?, `resources`? | `task_id` | Yes |
| `get_status` | `task_id` | State, step, recent logs, changed files | Yes |
| `resume_task` | `task_id` | New `attempt_id` and `queued` state | Local runner only |
| `cancel_task` | `task_id` | Acceptance result | Unconfirmed (API may exist) |
| `get_logs` | `task_id`, `since`?, `limit`? | Logs, `next_cursor` | Unconfirmed (API may exist) |
| `list_sessions` | `limit`?, `cursor`? | Session list | No (phase e) |
| `get_session` | `session_id` | Session contents | No (phase e) |

- Use the source memo's tool names exactly.
- Tool inputs have the same meaning as the HTTP JSON. Do not add MCP-only required fields.
- Proposal: return JSON in MCP `structuredContent` and also include a text rendering. SDK support must be checked. Not confirmed.
- Return errors as MCP tool errors (`isError: true`). Do not leak HTTP internals, stack traces, or secrets.
- Transport is Streamable HTTP over HTTPS. Authentication is handled behind infrastructure-owned ingress. Do not add another auth mechanism to the adapter unilaterally.
- The adapter is a thin layer and holds no state or logs. It can restart and re-read everything from the API.

### 11. Additional instructions

ADR-0028 accepts a terminal-task follow-up at `POST /v1/tasks/{task_id}/messages` with `{ "prompt": "..." }`. It starts a new attempt in the existing session; it does not steer a running task. The mid-run RPC/stdin proposal below remains unimplemented.

The first web UI includes a field for sending an additional instruction while a task runs. The source memo defines no API or MCP tool for it.

Historical mid-run proposal (not implemented; superseded for terminal tasks by ADR-0028):

- `POST /v1/tasks/{task_id}/messages` with `{ "message": "..." }`, delivered to a running task through Pi RPC (`steer` / `follow_up`) or stdin. Not implemented; ADR-0028 uses `prompt` and starts a new attempt after the task finishes.
- Whether to add an MCP tool is undecided. If added, its name and arguments require user confirmation.

### 12. Log streaming (SSE proposal)

- `GET /v1/tasks/{task_id}/events` returning `text/event-stream` is one option.
- Event types: `status`, `log`, `end` (draft).
- SSE is a proposal, not a decision. Polling is sufficient if the detail screen requirements are met without it.
- Even with SSE, `get_status` and `get_logs` remain the source of truth; SSE is only a notification path and may drop events.

### 13. Error representation (draft)

```json
{
  "error": {
    "code": "task_not_found",
    "message": "task not found",
    "details": {}
  }
}
```

| HTTP | Example `code` | Meaning |
| --- | --- | --- |
| 400 | `invalid_request` | Invalid input |
| 404 | `task_not_found` / `session_not_found` / `attempt_not_found` | Target does not exist |
| 409 | `task_not_cancellable` (proposed) / `attempt_not_current` | Terminal task (proposed 409), or a stale attempt pin |
| 429 | `too_many_requests` | Rate limited (whether to implement is undecided) |
| 500 | `internal_error` | Internal error |
| 503 | `unavailable` | Cannot start, or a dependency is unavailable |

- `message` is human-readable. It must not contain secrets or internal paths.
- The shape of `details` is unconfirmed. Per-field validation details are one option.
- MCP converts this error into a tool error. Do not pass the HTTP status code through as an MCP response field.

### 14. TypeScript adapter versus native Haskell MCP (reference)

| Option | Pros | Cons |
| --- | --- | --- |
| Thin TypeScript adapter (start in phase a) | Mature MCP SDK. Thin HTTP client | One more process. TypeScript build and dependency management |
| Native Haskell MCP | Fewer processes. Easier type sharing | Maturity of Haskell MCP implementations must be checked. Implementation cost is uncertain |

- Phase (a) may start with the TypeScript adapter (brief section 4). Switching to native Haskell MCP is not a unilateral decision.
- Either way, the HTTP API remains the single implementation.

## Alternatives

- A single RPC endpoint instead of per-tool endpoints. Easier Servant-to-MCP mapping, but complicates HTTP caching, observability, and ingress configuration.
- Embed full logs in `get_status`. Simpler, but every poll returns a large response, contradicting the source memo's separation of `get_logs`.
- Use a session ID distinct from `task_id`. Easier to model resume lineages, but makes the relationship between `get_session` and `get_status` less obvious.

## Consequences

- Translating this contract into Servant types determines the MCP adapter and Elm type generation. Field-name changes ripple to clients, so confirm them while `Proposed`.
- Without a clear split between `recent_logs` and `get_logs`, `get_status` becomes heavy.
- A self-declared client label cannot prevent impersonation. Authentication is delegated to the ingress; the label is audit-only.
- Even without additional-instruction support and SSE, the detail screen can meet its requirements by polling. Decide in M6.

## Open questions

1. Is `prompt` the only required `start_task` field? What is the working directory when `repository` is omitted?
2. What are the `resources` field names and units (`memory_mib`, `memory`, or `memory_mb`)?
3. Is `start_task` `202` or `200`? Does the response contain anything besides `task_id`?
4. Should `get_status` include `attempt_id`? What is the `recent_logs` bound, and how are `changed_files` detected?
5. How should `cancel_task` treat a terminal task (409 or idempotent 202)? Are `cancel_task` and `get_logs` exposed in phase (a) MCP?
6. What is the `since` format (cursor or timestamp), and what pagination is used?
7. Is the session ID identical to `task_id`? How much does `get_session` return?
8. How is the requesting client recorded (header, tool argument, or both)? What are the label limits?
9. Should an MCP tool expose the ADR-0028 follow-up? The HTTP path is accepted; the MCP name and arguments are undecided.
10. Should log streaming use SSE? If so, what event format?
11. What is the full set of error `code` values and the shape of `details`?
12. Keep the TypeScript adapter, or switch to native Haskell MCP after phase (a)?
13. Should `resume_task` accept an additional instruction for the new attempt instead of the fixed continuation message? ADR-0028 leaves this open; the web client uses `messages` for a custom prompt.

## References

- Implementation brief sections 5.1, 8.2, and 9
- ADR-0001 (state machine), ADR-0004 (resources)
- Pi CLI and RPC documentation (`pi --help`, `docs/rpc.md`)

## Acceptance scope (ADR-0027)

Accepted as the current HTTP/MCP operating contract. It does not approve remote exposure or an ingress authentication method, and field-level details marked provisional remain provisional.
