# Local smoke test

This procedure verifies the real Pi path: MCP Inspector → MCP adapter → HTTP API → Pi. It runs against a trusted local repository on the host and does not use a container.

## Prerequisites

- Pi is installed and authenticated for the current OS user.
- The 1Password CLI is signed in, and `op read "$AGENT_GH_OP_REF" >/dev/null` succeeds for the configured item.
- `AGENT_GH_OP_REF` is exported before starting the API. It is an `op://` reference, not a token.
- The target repository is trusted. The local runner uses host authentication and configuration.
- The API and adapter bind to loopback.

## Start the API

From the repository root:

```sh
nix develop
cabal build all
export AGENT_GH_OP_REF="op://<vault>/<item>/<field>"
HOME_AGENTS_WORKSPACE=/path/to/trusted/repository \
HOME_AGENTS_PI_PATH="$(command -v pi)" \
HOME_AGENTS_LOG_ROOT=/tmp/home-agents-logs \
cabal run home-agents-server
```

Expected: the server listens on `127.0.0.1:8080` and `GET /healthz` returns `{"status":"ok"}`.

## Start the MCP adapter

In another terminal:

```sh
cd mcp-adapter
npm ci
npm test
npm run build
HOME_AGENTS_API_URL=http://127.0.0.1:8080 npm start
```

Expected: the adapter listens on `127.0.0.1:8090/mcp`, and `GET /healthz` returns `{"status":"ok"}`.

## Call the tools from MCP Inspector

1. Open MCP Inspector.
2. Add a Streamable HTTP server with URL `http://127.0.0.1:8090/mcp`.
3. Confirm the tool list contains `start_task`, `get_status`, `resume_task`, `send_message`, `list_sessions`, and `get_session`.
4. Call `start_task`:

   ```json
   {
     "prompt": "Inspect this repository and report its test command. Do not modify files."
   }
   ```

5. Copy the returned `task_id`.
6. Call `get_status` with that `task_id` and repeat until the state is terminal.
7. Call `list_sessions` and confirm the task appears. Call `get_session` with the same ID and confirm the task, attempts, changed files, and log cursor.

Expected states: `queued`, `starting`, `running`, then `succeeded`, `failed`, `cancelled`, or `interrupted`. On success, `changed_files` should be empty for this read-only prompt. The `recent_logs`, `exit`, and `reason` fields should reflect the run. JSONL logs are written under `HOME_AGENTS_LOG_ROOT`.

Resume the terminal task and confirm the new attempt starts with the same Pi session. This is the real-Pi check for the added `--session-dir` and `--session-id` arguments. A task created before session persistence should instead return `409 resume_session_missing`.

## Direct HTTP check

The same flow without MCP:

```sh
curl -sS -X POST http://127.0.0.1:8080/v1/tasks \
  -H 'Content-Type: application/json' \
  -H 'X-Home-Agents-Client: smoke' \
  --data '{"prompt":"Inspect this repository and report its test command. Do not modify files."}'

curl -sS http://127.0.0.1:8080/v1/tasks/<task_id>
```

## Failure checks

- Set `HOME_AGENTS_PI_PATH` to a nonexistent executable: the task should end `failed` with `startup_error`.
- Use a fake Pi that exits 1 after launching: the task should end `failed` with `agent_error`. Authentication failures are one possible cause; confirm the actual cause from `recent_logs`.
- Set a short timeout and let the task exceed it: the task should end `failed` with `timeout`.
- A teardown failure is reported as `teardown_error`; the normal smoke procedure does not force it.
- Stop the API while a task runs: `get_status` should report an unavailable API; `get_status` is the source of truth after recovery.
- Stop the adapter and restart it: existing task IDs remain readable through the API.

## Cleanup

Stop the adapter and API with Ctrl-C, or send `SIGTERM`/`SIGINT`; the API cancels all tasks before exiting. Remove the temporary workspace and log directory if they are no longer needed.
