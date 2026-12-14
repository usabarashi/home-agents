# Web UI (development)

A development-only client of the HTTP API. Production hosting, authentication, and the remaining screens are deferred.

The web UI under `web/` is a development-only task creator, task list, and task inspector. It uses a two-pane layout: a task sidebar with a New task button, pagination, and task-ID lookup, and a detail pane for the selected task. The create form opens in the detail pane instead of occupying the sidebar. A persistent header button collapses the desktop sidebar; on narrow screens the sidebar starts closed and opens in place without taking over the page. It loads recent tasks from `GET /v1/sessions`, can load the next page, and selecting a summary shows its current state, attempt history, changed files, and log cursor from `GET /v1/sessions/{task_id}`. The task list and selected task are refreshed by polling every five seconds; log loading remains manual. The page can create a task from a prompt with an optional repository allowlist ID, model, and timeout override; a blank timeout uses the server default, and a value must be a positive integer no greater than 86400 (24 hours). This is a UI guardrail; the HTTP API does not impose this upper bound. CPU and memory overrides are not applied by the runner, so the form does not expose them. It can load logs on demand from `GET /v1/tasks/{task_id}/logs`; log updates are manual. It can cancel a queued, starting, or running task, and resume a terminal non-interrupted task, each after a separate confirmation. Creation, cancellation, and resume are the only mutating requests; creation is development-only, and resume supports both local and nspawn runners. Startup reconciliation fences pending nspawn resume attempts before failing or retaining them. The page does not stream logs. UI labels use Task terminology; the read routes retain the historical `sessions` name (`session_id` equals `task_id`, per ADR-0012).

```sh
nix develop
cd web
./build.sh
node dev-server.mjs
```

Open `http://127.0.0.1:8081/`. The development server proxies validated `GET /api/v1/sessions` list queries, `GET /api/v1/sessions/{task_id}`, and `GET /api/v1/tasks/{task_id}/logs`, plus a JSON `POST /api/v1/tasks` and exact bodyless `POST /api/v1/tasks/{task_id}/cancel` and `POST /api/v1/tasks/{task_id}/resume` requests that require a same-origin `Origin`, to `INNER_LOOP_API_URL` (default `http://127.0.0.1:8080`) and serves the Elm bundle. It accepts only a loopback bind, rejects non-loopback Host authorities, and has no authentication; do not expose it through ingress. Production hosting and the remaining screens are deferred (ADR-0014). Tests run with `cd web && elm-test && node --test dev-server.test.mjs`.
