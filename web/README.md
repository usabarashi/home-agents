# home-agents task inspector

Development-only Elm client for persisted tasks and repository workspaces. See [`docs/web-ui.md`](../docs/web-ui.md) for behavior, layout, and editing rules.

## Run

```sh
nix develop
cd web
./build.sh
node dev-server.mjs
```

Open `http://127.0.0.1:8081/`; a task is directly addressable at `/tasks/<task-id>`. The server accepts only a loopback bind.

- `HOME_AGENTS_API_URL` (default `http://127.0.0.1:8080`)
- `HOME_AGENTS_WEB_HOST` (default `127.0.0.1`; loopback only)
- `HOME_AGENTS_WEB_PORT` (default `8081`)

## Tests

```sh
cd web
elm-test
node --test dev-server.test.mjs
```

## Development proxy

The proxy validates requests before contacting the API:

- Allowed: `GET /api/v1/sessions` list queries, `GET /api/v1/sessions/<task-id>`, `GET /api/v1/tasks/<task-id>/logs`, GET `files`/`file` reads, JSON `POST /api/v1/tasks`, `POST /api/v1/tasks/<task-id>/messages`, `PUT /api/v1/tasks/<task-id>/file`, and bodyless/queryless `POST /api/v1/tasks/<task-id>/cancel` and `/resume`.
- Creation and message/file writes require `application/json`, a declared body, and no transfer encoding; limits are 256 KiB for creation/messages and 2 MiB for file saves. Incomplete/invalid JSON is rejected before opening the upstream connection.
- Every mutating request (POST/PUT) requires an `Origin` matching the validated loopback Host. `Origin` is not forwarded; the proxy adds `X-Home-Agents-Client: web-dev`.
- Unsupported paths, methods, and query strings are rejected. Requests with a non-loopback `Host` (`127.0.0.1`, `localhost`, `[::1]` on the listener port) are rejected.
- A task-creation timeout is shown as `Task acceptance unknown` and is not retried automatically.
- Every proxied API request has an upstream deadline (30 seconds by default; task creation uses a longer deadline), so an unresponsive API cannot leave polling stuck forever.

The API must accept the Host header used by the proxy (default proxy sends `Host: 127.0.0.1:8080`). The dev server has no authentication; do not expose it through ingress.
