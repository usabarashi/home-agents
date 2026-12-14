# inner-loop task inspector

Development-only Elm client for persisted tasks. It uses a two-pane layout: a
task navigation sidebar and a detail pane. The sidebar collapses to an icon rail:
New task, Recent tasks, and Task ID lookup remain clickable, while the detail pane
shows the corresponding form or list. Expanded, the sidebar adds labels and a
short preview of recent tasks; selecting a preview opens that task in the detail
pane. New task opens the create form, Recent tasks opens the paginated task
list, and selecting a task switches to its detail. A toggle at the top-left of the sidebar collapses it into a 56px icon rail; on narrow screens the sidebar starts as the collapsed icon rail and expands
as an overlay; Escape or the backdrop closes it. It lists recent tasks from `GET /v1/sessions`, loads
more with the API cursor, and shows a selected task's current state, attempt
history (state, step, timestamps), changed files, and log cursor from
`GET /v1/sessions/{task_id}`. The task list and selected task are refreshed
by polling every five seconds; log loading remains manual. A task can be created from a
prompt with an optional repository allowlist ID, model, and timeout override;
a blank timeout uses the server default. The form rejects values outside
1-86400 seconds as a UI guardrail; the HTTP API has no such upper bound. CPU and
memory overrides are not applied by the runner, so the form does not expose
them. Logs are loaded on demand from `GET /v1/tasks/{task_id}/logs`. A queued,
starting, or running task can be cancelled, and a terminal non-interrupted task
can be resumed, each after a separate confirmation. A terminal non-interrupted
task also accepts an additional instruction through
`POST /v1/tasks/{task_id}/messages`; this starts one new attempt with the
supplied prompt in the same workspace and Pi session. The attempt list shows the
recorded prompt for each attempt. Creation, cancellation, resume, and follow-up
instructions are the only writes; creation is development-only, and resume and
follow-ups support both local and nspawn runners. For a terminal repository task,
a Files section lists the workspace, opens a UTF-8 text file, and saves it with
optimistic concurrency. Files are limited to 96 KiB; symlinks, hardlinks, `.git`,
and the shared workspace are not editable.

UI labels use Task terminology; the read routes retain the historical `sessions` name (`session_id` equals `task_id`, per ADR-0012).

The page is deliberately not a production listener. It has no authentication or
log streaming. A follow-up instruction is a new attempt, not live steering of a
running task; the instruction field appears only after the task finishes. Log
streaming and production hosting remain M6 work. Run it on loopback while the API is running:

```sh
nix develop
cd web
./build.sh
node dev-server.mjs
```

Open `http://127.0.0.1:8081/` and select a task or paste a task ID. The dev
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
an `Origin` exactly matching the validated loopback Host. The proxy does not forward `Origin`; creation, messages, and
resume add the self-declared `X-Inner-Loop-Client: web-dev` label. Other API
paths, methods, and query strings are rejected before any upstream request.
Requests whose Host authority is not `127.0.0.1`, `localhost`, or `[::1]` on the
listener port are rejected.

The API must allow the Host header used by the proxy. With the default API
settings, the proxy sends `Host: 127.0.0.1:8080` and works on loopback.
