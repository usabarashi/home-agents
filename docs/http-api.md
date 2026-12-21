# HTTP API

The canonical task API. MCP and the web UI are clients of this API. The local runner uses host authentication and is not a filesystem sandbox; use it only for trusted repositories. Local-runner task processes run as the API UID, so they share the API's trust boundary and can read or modify its home, authentication, database, logs, and workspaces, and can connect to the loopback API. The NixOS module forbids combining the local runner with the root container helper; use the nspawn runner when task isolation or helper access is required.

The API does not authenticate requests. Any client that can reach it can submit tasks (code execution), read state/logs/files, cancel or resume tasks, edit workspace files, and request publication or merge/update operations. `X-Home-Agents-Client` is a self-declared label, not authentication. Host allowlisting (`HOME_AGENTS_ALLOWED_HOSTS`) only mitigates DNS rebinding; it is not authentication. Loopback Host headers are auto-accepted only when the API binds to a loopback address; on a non-loopback bind, every accepted Host value (including any loopback Host) must be listed explicitly. Keep the API on loopback or put it behind an authenticated ingress and network restrictions.

## Startup and configuration

Start the API on loopback:

```sh
HOME_AGENTS_WORKSPACE=/path/to/workspace cabal run home-agents-server
```

- `HOME_AGENTS_WORKSPACE` (required): shared workspace when a task has no repository.
- `HOME_AGENTS_HOST` (`127.0.0.1`), `HOME_AGENTS_PORT` (`8080`), and `HOME_AGENTS_ALLOWED_HOSTS` (comma-separated `host:port` entries; DNS rebinding protection only, not authentication). A non-loopback bind requires at least one allowed host; loopback Host headers are only automatic for loopback binds.
- `HOME_AGENTS_PI_PATH` (`pi`), `HOME_AGENTS_LOG_ROOT` (`var/home-agents`), `HOME_AGENTS_MODEL`.
- `HOME_AGENTS_MAX_CONCURRENCY` (1-64, default `2`) and `HOME_AGENTS_TIMEOUT_SECONDS` (1-86400, default `1800`).
- `HOME_AGENTS_DATABASE`: SQLite metadata file. Without it, metadata is in memory. One API process per database.
- `HOME_AGENTS_WRITE_REPOSITORIES` and `HOME_AGENTS_REPOSITORY_CLONE=1`: legacy trusted-local checkout path when no GitHub broker or gateway is configured.

## GitHub access

GitHub access is optional.

- `repository` is an optional canonical GitHub HTTPS URL (`https://github.com/<owner>/<repo>`).
- With `HOME_AGENTS_REPOSITORY_CLONE=1`, checkout runs host-side with the configured Git executable. GitHub URLs are routed through the credential gateway by `GIT_CONFIG_*` environment settings.
- The agent holds no GitHub credentials. Ordinary `git` commands and the `create-pr` CLI talk to the gateway, which injects GitHub App installation tokens and enforces repository, branch, and PR-creation limits.
- `research_repository` is rejected as unavailable.
- `pull_request` requires `repository`; automatic publication cannot be combined with `pull_request`.
- Prompt-only tasks work without any repository or GitHub configuration.

## Routes

- `GET /healthz`
- `POST /v1/tasks` with `prompt`, optional `repository`, `pull_request`, `publication`, `model`, `resources`, and `attachments`
- `GET /v1/tasks/{task_id}`
- `POST /v1/tasks/{task_id}/cancel`
- `POST /v1/tasks/{task_id}/resume`
- `POST /v1/tasks/{task_id}/messages` with `prompt` and optional `model` and `attachments`
- `GET /v1/tasks/{task_id}/attachments/{attachment_id}`
- `GET /v1/tasks/{task_id}/files?path=<relative>`
- `GET /v1/tasks/{task_id}/file?path=<relative>`
- `PUT /v1/tasks/{task_id}/file` with `path`, `content`, `expected_content`
- `GET /v1/tasks/{task_id}/logs?since=<cursor>&limit=<n>`
- `GET /v1/sessions?limit=<n>&cursor=<task_id>`
- `GET /v1/sessions/{session_id}`

`POST /v1/tasks` supports `publication: {"mode":"create_draft_pr"}` only with a broker editable binding and `repository`; it cannot be combined with `pull_request`. `pull_request` is a positive integer (max 1,000,000,000) and requires `repository`.

## Tasks, sessions, and persistence

- Task creation returns `202 Accepted` with a task ID. Prompts are limited to 128 KiB and must not be blank. Request bodies are limited to 256 KiB except task creation and messages (16 MiB, to carry Base64 attachments) and file saves (2 MiB); logs `limit` is 1-1000; session `limit` is 1-100.
- `resources.cpu` and `resources.memory_mib` are rejected with `400 invalid_request` because neither runner enforces them. `resources.timeout_seconds` must be positive; the runner clamps the effective timeout to 86400 seconds. The UI's 1-86400 limit is a UI guardrail only.
- Cancelling a queued task returns `200` with `cancelled`; cancelling a live task returns `202` with `cancelling`. A terminal task returns `409 task_not_cancellable`.
- A session is one task across all attempts (`session_id == task_id`, ADR-0012). `list_sessions` returns summaries newest first with a task-ID cursor (null at the end); `get_session` returns the task specification, attempt summaries, changed files, and log cursor. The summary `repository` is the canonical repository URL or configured repository ID.
- With `HOME_AGENTS_DATABASE`, metadata survives restart and JSONL logs are loaded from the log root. A pending journal in `<database>.journal` is replayed before loading tasks. Startup marks `starting`, `running`, and `cancelling` attempts as `interrupted` without relaunching them. Queued attempts without `resume_launch` stay queued and are not dispatched; cancel them explicitly. A queued `resume_launch` attempt is reconciled fence-first: a confirmed unclaimed fence fails with `startup_error`, while claimed/started/unconfirmed outcomes remain queued for manual reconciliation. A surviving old environment is not probed or stopped.
- Without a database, task metadata is lost on restart.

## Resume, messages, and workspace editing

`POST /resume` requires a terminal, non-interrupted attempt, no live runner, and an unprivileged API process; it reuses the workspace and Pi session with a fixed continuation prompt. `POST /messages` uses the same path for terminal tasks, and also accepts a `running` task by cancelling the current attempt, waiting for it to stop, then starting a new attempt with the supplied prompt. If the running attempt does not stop in time, the request returns `409 task_not_resumable` (`task did not stop in time`): the instruction was not applied, but a cancel request was sent and the attempt may still be stopping. Neither endpoint steers a running Pi process in place. The accepted prompt is stored on the attempt (`null` for schema-v1 migrated rows).

- Local session files live under `<HOME_AGENTS_LOG_ROOT>/pi-sessions/<task_id>`; missing/mismatched workspace or session headers return `409` instead of starting fresh (`resume_session_missing` for older tasks).
- Nspawn retains workspace/session under the helper root, requires exactly one matching session before a durable claim, and starts the next generation only after the claim. A retention record blocks resume (`409 resume_deleted`); unreadable state returns `409 resume_state_unreadable`.
- An `interrupted` task returns `409 resume_interrupted_unverified`; automatic resume is not implemented.
- An optional `model` on messages overrides only that local attempt. Nspawn returns `409 model_override_unavailable` because its helper uses a fixed model.

Workspace editing is available for a terminal, non-interrupted, editable repository task with no live runner; the shared workspace and read-only bindings reject saves. The workspace path is derived from the task; clients supply relative paths only. `.git`, traversal, symlinks, hardlinks, FIFOs, devices, and non-UTF-8 content are rejected, and files are limited to 96 KiB. Saves require the exact content loaded as `expected_content`; a mismatch returns `409 file_conflict` without changes. Saves preserve file mode via a temporary file and rename in the verified parent directory and use the same per-task workspace lock as follow-ups. A `409 publication_preparing` is returned while publication snapshot capture (`snapshot_pending`) is in progress.

Logs are returned with a string `next_cursor`; the memory store keeps the newest 10,000 entries per task, status includes up to 50 recent logs, and log responses are capped at 1 MiB. SIGINT/SIGTERM cancel all tasks before shutdown. Application errors use JSON `ErrorResponse`; malformed or duplicate-key JSON, non-UTF-8 bodies, unsupported `Content-Encoding`, and invalid `Transfer-Encoding` return JSON `ErrorResponse` (`invalid_json`, `unsupported_content_encoding`, or `invalid_request`).

## Attachments

Attachments are disabled by default. Set `HOME_AGENTS_ATTACHMENTS_ENABLED=1` and list image-capable models in `HOME_AGENTS_ATTACHMENT_IMAGE_MODELS` (`*` allows all models); the storage root is `HOME_AGENTS_ATTACHMENT_ROOT` (default `<HOME_AGENTS_LOG_ROOT>/attachments`).

- `POST /v1/tasks` and `POST /v1/tasks/{task_id}/messages` accept `attachments`: an array of up to 4 objects with `media_type` (`image/png`, `image/jpeg`, or `image/webp`), Base64 `data`, and optional `name`. Each decoded image is limited to 4 MiB and the total to 8 MiB; dimensions are limited to 8192 px per side and 33 MP, and animated/MPO images are rejected. Each attachment belongs to the attempt that uploaded it; `task.spec.attachments` holds the initial attempt attachments.
- `GET /v1/tasks/{task_id}/attachments/{attachment_id}` returns the stored bytes with the validated `Content-Type`, `X-Content-Type-Options: nosniff`, and `Cache-Control: private, no-store`. Attempt metadata in task and session responses includes `id`, `name`, `media_type`, `size`, and `sha256`.
- Failures use `409 attachments_unavailable`, `409 attachments_model_unsupported`, `400 invalid_attachment`, `415 unsupported_attachment_type`, `413 attachment_too_large`, `400 too_many_attachments`, `507 insufficient_storage`, `404 attachment_not_found`, or `500 attachment_storage_error`. Malformed JSON, duplicate keys, non-UTF-8 bodies, unsupported `Content-Encoding`, and oversized bodies return `400 invalid_json` or `413 payload_too_large`.
- With the nspawn runner, the helper copies verified files read-only into the container at `/attachments`; `HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT` must point at the API attachment root.

## Pull request creation

With `repository` and `publication.mode = "create_draft_pr"` or `"create_pr"`, task creation appends a prompt instruction to commit the task changes, push a new branch, and run `create-pr`. The caller chooses draft or non-draft. The instruction asks the agent for a concise, descriptive English PR title (not a generic `home-agents: task <id>` title) and a Markdown body with the same structure as existing PRs: `## Why` (problem/background), `## What` (main changes plus verification/tests and results), and `## References` (`Closes #<N>` for a corresponding issue, otherwise `N/A`). It may optionally include the task ID for traceability, and shows how to pass a multi-line body safely with a temporary file and `--body "$(cat ...)"`. The gateway enforces GitHub App installation repository selection, non-default branch pushes, denied default-branch/tag/delete pushes, denied merge operations, and PR creation through the REST API. No broker publication, merge, or existing-PR update API is documented or supported by the current agent flow.
