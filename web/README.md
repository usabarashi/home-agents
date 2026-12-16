# home-agents task inspector

Development-only Elm client for persisted tasks and repository workspaces. The
shell is full-width; the conversation column is centered and width-limited. The
sidebar groups loaded sessions by repository value (canonical GitHub URL for
broker/gateway tasks, allowlist ID for legacy tasks; `General` when absent),
lists recent tasks, and also provides New task, Recent tasks, and Task ID
lookup. Selecting a project opens its latest loaded task, or the filtered task
list when the project has no loaded task. On desktop the sidebar collapses
completely and is restored from the top bar; on narrow screens it is an overlay
drawer closed by Escape or the backdrop. It lists recent tasks from
`GET /v1/sessions`, loads more with the API cursor, and reads a selected task
from `GET /v1/sessions/{task_id}`.

The selected task shows the initial prompt once, a timeline of additional
instructions and run cards, an Agent-like conversation parsed from logs, task
actions, collapsible execution details and raw logs, and a Workspace section.
The timeline is an instruction/run history, not an assistant transcript. The
fixed resume prompt is shown as a resume event. Logs are loaded automatically
when a task is selected, up to 20 pages of 1,000 entries. The conversation
thread interleaves user prompts, assistant `message_end` text, tool cards, and
stderr events by timestamp; run completion markers separate attempts, and raw
logs remain available in Task details. Selecting a task scrolls to the newest
content; during a run, new logs follow only when the view is near the bottom.
The rest of the page polls every five seconds and refreshes the selected task
and session list.

A sticky bottom composer sends the next instruction through
`POST /v1/tasks/{task_id}/messages`; Command+Enter or Ctrl+Enter sends the
prompt. It is visible while the task runs but disabled with an explanation, and
Resume is available inside Task details for a fixed continuation without an
instruction. The composer also accepts an optional model for the next local
attempt and keeps its draft until acceptance; it does not steer a running
attempt. Creation, cancellation, resume, follow-up instructions, and file saves
are the only writes; creation is development-only, and resume and follow-ups
support both local and nspawn runners.

For a terminal repository task, the Workspace section lists the workspace,
opens a UTF-8 text file, and saves it with optimistic concurrency. Editing is
limited to editable repository bindings; read-only bindings and the shared
workspace reject saves. Files are limited to 96 KiB; symlinks, hardlinks,
`.git`, traversal, and non-UTF-8 content are not editable. Saves preserve the
file mode; uniformly CRLF files keep CRLF, while mixed line endings are
normalized to LF with a visible editor notice. A retained draft remains
available when the listing fails or the task becomes non-editable. Unsaved
edits block task switching, project switching, directory navigation, and
follow-up submission.

UI labels use Task terminology; the read routes retain the historical
`sessions` name (`session_id` equals `task_id`, per ADR-0012).

The page is deliberately not a production listener. It has no authentication or
log streaming. A follow-up instruction is a new attempt, not live steering of a
running task. Production hosting and authentication remain open. Run it on
loopback while the API is running:

```sh
nix develop
cd web
./build.sh
node dev-server.mjs
```

Open `http://127.0.0.1:8081/` and select a task or paste a task ID. A task is
also directly addressable at `/tasks/<task-id>`; reload, bookmark, and browser
back/forward are supported. The development server serves the Elm shell for
`/tasks/<single-segment>` but does not disguise missing static files. The dev
server serves the static files and proxies the validated routes listed below to
`INNER_LOOP_API_URL` (default `http://127.0.0.1:8080`). Configure it with:

- `INNER_LOOP_API_URL`
- `INNER_LOOP_WEB_HOST` (default `127.0.0.1`; only a loopback host is accepted)
- `INNER_LOOP_WEB_PORT` (default `8081`)

Run the decoder and validation tests with:

```sh
cd web
elm-test
node --test dev-server.test.mjs
```

The proxy accepts only validated `GET /api/v1/sessions` list queries,
`GET /api/v1/sessions/<task-id>`, and `GET /api/v1/tasks/<task-id>/logs`, plus
`POST /api/v1/tasks` and `POST /api/v1/tasks/<task-id>/messages` with a JSON
body, `PUT /api/v1/tasks/<task-id>/file` with a JSON body, GET
`files`/`file` reads, and `POST /api/v1/tasks/<task-id>/cancel` and
`POST /api/v1/tasks/<task-id>/resume`, both with no query string and no request
body. Creation requires `application/json`, a declared body of at most 256 KiB,
and no transfer encoding; the proxy rejects an incomplete or invalid JSON body
before contacting the API. A task-creation wait is bounded; a timeout is shown as
`Task acceptance unknown` and is not retried automatically. Each POST must carry
an `Origin` exactly matching the validated loopback Host. The proxy does not
forward `Origin`; creation, messages, and resume add the self-declared
`X-Inner-Loop-Client: web-dev` label. Other API paths, methods, and query
strings are rejected before any upstream request. Requests whose Host authority
is not `127.0.0.1`, `localhost`, or `[::1]` on the listener port are rejected.

The API must allow the Host header used by the proxy. With the default API
settings, the proxy sends `Host: 127.0.0.1:8080` and works on loopback.
