# HTTP API

The canonical task API. MCP and the web UI are clients of this API. The local runner uses host authentication and is not a filesystem sandbox; use it only for trusted repositories.

## Startup and configuration

Start the API on loopback:

```sh
HOME_AGENTS_WORKSPACE=/path/to/workspace cabal run home-agents-server
```

- `HOME_AGENTS_WORKSPACE` (required): shared workspace when a task has no repository.
- `HOME_AGENTS_HOST` (`127.0.0.1`), `HOME_AGENTS_PORT` (`8080`), and `HOME_AGENTS_ALLOWED_HOSTS` (comma-separated `host:port` entries; not authentication).
- `HOME_AGENTS_PI_PATH` (`pi`), `HOME_AGENTS_LOG_ROOT` (`var/home-agents`), `HOME_AGENTS_MODEL`.
- `HOME_AGENTS_MAX_CONCURRENCY` (1-64, default `2`) and `HOME_AGENTS_TIMEOUT_SECONDS` (1-86400, default `1800`).
- `HOME_AGENTS_DATABASE`: SQLite metadata file. Without it, metadata is in memory. One API process per database.
- `HOME_AGENTS_WRITE_REPOSITORIES` and `HOME_AGENTS_REPOSITORY_CLONE=1`: legacy trusted-local checkout path when no GitHub broker or gateway is configured.

## GitHub access

- **Legacy local mode**: `repository` is an allowlist ID from `HOME_AGENTS_WRITE_REPOSITORIES`; checkout runs host-side. `research_repository` is rejected as unavailable.
- **Broker mode**: `HOME_AGENTS_GITHUB_REQUEST_SOCKET` connects the API to the broker; `repository` is an optional canonical GitHub URL (`https://github.com/<owner>/<repo>`). The broker process selects its mode through `HOME_AGENTS_GITHUB_BROKER_MODE` (NixOS module default `gateway-publication`):
  - `public-read-only`: anonymous public repository resolution and checkout; private/missing/visibility-changed repositories fail closed; publication is disabled.
  - `gateway-publication`: repository reads and typed write operations go through the external credential gateway; gateway action policy, operator approval, and PR/CI rules apply.
- **Gateway consumer mode**: `HOME_AGENTS_GITHUB_GATEWAY_URL`, `HOME_AGENTS_GITHUB_GATEWAY_CA_FILE`, `HOME_AGENTS_GITHUB_GATEWAY_CLIENT_CERT_FILE`, and `HOME_AGENTS_GITHUB_GATEWAY_CLIENT_KEY_FILE` (optional `..._CURL` / `..._GIT`) enable the ADR-0034 read-only consumer. It is mutually exclusive with the broker socket; partial or invalid settings fail startup. Publication endpoints return `503 publication_unavailable`; newly resolved gateway bindings are read-only and reject workspace edits, while a completed task carrying a legacy editable binding from broker mode remains locally editable without gateway revalidation. There is no direct GitHub fallback.
- **Disabled**: prompt-only tasks work without any broker, gateway, or GitHub App.

Broker mode binds the task to resolved repository identity (and optional PR identity). Read-only bindings reject workspace save/edit with `409 workspace_read_only` and reject publication. In broker mode, while a task is active, the API GitHub lease loop periodically revalidates its repository binding and cancels the task on authorization or identity change (`HOME_AGENTS_GITHUB_LEASE_SECONDS`, default 60). The API-direct `githubGateway` mode does not run this lease loop, so authorization changes after checkout do not automatically cancel a running task. Terminal reads, workspace operations, and resume/message admission are local and do not call GitHub.

## Routes

- `GET /healthz`
- `POST /v1/tasks` with `prompt`, optional `repository`, `pull_request`, `publication`, `model`, and `resources`
- `GET /v1/tasks/{task_id}`
- `POST /v1/tasks/{task_id}/cancel`
- `POST /v1/tasks/{task_id}/resume`
- `POST /v1/tasks/{task_id}/messages` with `prompt` and optional `model`
- `POST /v1/tasks/{task_id}/publications` with `{}` (request manual publication)
- `GET /v1/tasks/{task_id}/publications/{operation_id}`
- `GET /v1/tasks/{task_id}/pull-request-ci`
- `POST /v1/tasks/{task_id}/pull-request-merges` with `{}` or `{"merge_method":"merge"|"squash"|"rebase"}`
- `GET /v1/tasks/{task_id}/pull-request-merges/{operation_id}`
- `POST /v1/tasks/{task_id}/pull-request-updates` with `{}`
- `GET /v1/tasks/{task_id}/pull-request-updates/{operation_id}`
- `GET /v1/tasks/{task_id}/files?path=<relative>`
- `GET /v1/tasks/{task_id}/file?path=<relative>`
- `PUT /v1/tasks/{task_id}/file` with `path`, `content`, `expected_content`
- `GET /v1/tasks/{task_id}/logs?since=<cursor>&limit=<n>`
- `GET /v1/sessions?limit=<n>&cursor=<task_id>`
- `GET /v1/sessions/{session_id}`

`POST /v1/tasks` supports `publication: {"mode":"create_draft_pr"}` only with a broker editable binding and `repository`; it cannot be combined with `pull_request`. `pull_request` is a positive integer (max 1,000,000,000) and requires `repository`.

## Tasks, sessions, and persistence

- Task creation returns `202 Accepted` with a task ID. Prompts are limited to 128 KiB and must not be blank. Request bodies are limited to 256 KiB except file saves (2 MiB); logs `limit` is 1-1000; session `limit` is 1-100.
- `resources.cpu` and `resources.memory_mib` are rejected with `400 invalid_request` because neither runner enforces them. `resources.timeout_seconds` must be positive; the runner clamps the effective timeout to 86400 seconds. The UI's 1-86400 limit is a UI guardrail only.
- Cancelling a queued task returns `200` with `cancelled`; cancelling a live task returns `202` with `cancelling`. A terminal task returns `409 task_not_cancellable`.
- A session is one task across all attempts (`session_id == task_id`, ADR-0012). `list_sessions` returns summaries newest first with a task-ID cursor (null at the end); `get_session` returns the task specification, attempt summaries, changed files, and log cursor. The summary `repository` is the canonical GitHub URL for broker/gateway tasks and the allowlist ID for legacy tasks.
- With `HOME_AGENTS_DATABASE`, metadata survives restart and JSONL logs are loaded from the log root. A pending journal in `<database>.journal` is replayed before loading tasks. Startup marks `starting`, `running`, and `cancelling` attempts as `interrupted` without relaunching them. Queued attempts without `resume_launch` stay queued and are not dispatched; cancel them explicitly. A queued `resume_launch` attempt is reconciled fence-first: a confirmed unclaimed fence fails with `startup_error`, while claimed/started/unconfirmed outcomes remain queued for manual reconciliation. A surviving old environment is not probed or stopped.
- Without a database, task metadata is lost on restart.

## Resume, messages, and workspace editing

`POST /resume` and `POST /messages` require a terminal, non-interrupted attempt, no live runner, and an unprivileged API process; they reuse the workspace and Pi session. Resume uses a fixed continuation prompt; messages uses the supplied prompt. A follow-up starts a new attempt and does not steer a running Pi process. The accepted prompt is stored on the attempt (`null` for schema-v1 migrated rows).

- Local session files live under `<HOME_AGENTS_LOG_ROOT>/pi-sessions/<task_id>`; missing/mismatched workspace or session headers return `409` instead of starting fresh (`resume_session_missing` for older tasks).
- Nspawn retains workspace/session under the helper root, requires exactly one matching session before a durable claim, and starts the next generation only after the claim. A retention record blocks resume (`409 resume_deleted`); unreadable state returns `409 resume_state_unreadable`.
- An `interrupted` task returns `409 resume_interrupted_unverified`; automatic resume is not implemented.
- An optional `model` on messages overrides only that local attempt. Nspawn returns `409 model_override_unavailable` because its helper uses a fixed model.

Workspace editing is available for a terminal, non-interrupted, editable repository task with no live runner; the shared workspace and read-only bindings reject saves. The workspace path is derived from the task; clients supply relative paths only. `.git`, traversal, symlinks, hardlinks, FIFOs, devices, and non-UTF-8 content are rejected, and files are limited to 96 KiB. Saves require the exact content loaded as `expected_content`; a mismatch returns `409 file_conflict` without changes. Saves preserve file mode via a temporary file and rename in the verified parent directory and use the same per-task workspace lock as follow-ups. A `409 publication_preparing` is returned while publication snapshot capture (`snapshot_pending`) is in progress.

Logs are returned with a string `next_cursor`; the memory store keeps the newest 10,000 entries per task, status includes up to 50 recent logs, and log responses are capped at 1 MiB. SIGINT/SIGTERM cancel all tasks before shutdown. Application errors use JSON `ErrorResponse`; malformed JSON and invalid query/header values rejected by Servant use Servant's default error body.

## GitHub publication and pull requests

Detailed gateway preparation, digest, and reconciliation rules are in ADR-0033, ADR-0034, and `docs/deploy.md`.

### Manual publication

- `POST /publications` with `{}` is accepted only for a succeeded task with an editable broker binding in `gateway-publication` mode. It captures an immutable snapshot under the task workspace lock and returns `202` with a pending publication state; commit preparation runs asynchronously and reaches `snapshot_ready` only after commit/tree preparation completes.
- Workspace saves and resume/message requests return `409 publication_preparing` while `snapshot_pending`; edits are allowed after capture because preparation uses the immutable snapshot.
- Operator approval requires `snapshot_ready` and is a CLI/socket action. The broker binds snapshot digest and operation data into a single-use approval, executes policy verification/push/draft-PR creation after approval, and does not bind gateway-resolved PR policy metadata. Manual publication is unavailable unless `githubBroker.enable = true` and `mode = "gateway-publication"`.
- `GET /publications/{operation_id}` returns the operation state. Publication errors such as `publication_unavailable`, `repository_not_editable`, and `publication_preparing` are returned explicitly.

### Explicit Task publication

With `publication.mode = "create_draft_pr"`, the API background loop waits for a succeeded task with no live runner, requests an automatic broker publication (which discovers and includes new workspace files), and auto-approves a ready snapshot into the gateway publication worker. It exposes the latest publication operation/state/PR ID/PR number/commit SHA in status `publication`.

The broker persists the automatic intent and marker before preparation; automatic start/advance/approval require both, so manual publications are never auto-approved. A task publishes at most once: later attempts do not create another automatic revision, status includes `attempt_id`, and a ready snapshot from a different attempt returns `publication_attempt_mismatch`. Failed, cancelled, or interrupted tasks are never published. No operator approval is required for this explicit flow, but repository/action/workflow/branch/gateway policy still applies and merge authority is not granted.

### Read-only PR Tasks and CI

`pull_request` creates a read-only Task bound to fixed PR identity, base/head refs and SHAs; the broker inspects the PR and checks out `refs/pull/<n>/head` only after matching the bound head SHA. Task reads do not revalidate live PR head/base; broker active-task lease revalidation checks repository binding identity (API-direct `githubGateway` has no periodic lease loop), and gateway write operations revalidate PR state. PR Tasks cannot publish or edit workspace.

`GET /pull-request-ci` asks the broker/gateway for normalized check runs and legacy commit statuses for the pinned head SHA. Missing permissions, incomplete pagination, malformed responses, or upstream errors produce explicit `unavailable`/incomplete evidence rather than success. Merge verification requires Checks: Read and Commit statuses: Read permissions.

### Operator-approved merge

For a succeeded PR Task, `POST /pull-request-merges` creates a single-use merge operation in `awaiting_approval`; the broker verifies gateway merge policy before creating an approval bound to operation/task/attempt/revision, repository, PR/head/base identity, merge method, and gateway policy digest. Operator approval/execution runs through the CLI/socket and the gateway, which revalidates PR/base/head identity, workflow paths, complete required checks/statuses, and mergeability before calling GitHub's merge API with the expected head SHA.

States progress through `awaiting_approval` → `approved` → `executing` → `merged`/`failed`/`outcome_unknown`. `409 merge_pending` blocks resume/message changes while a merge is active. Ambiguous outcomes are not retried automatically; `reconcile-merge` records authoritative PR state without attributing an external merge. Merge stays default-off (`merge_pull_request` action plus required-check policy), and without rulesets base/CI TOCTOU remains documented.

### Existing-PR head update

For a succeeded PR Task, `POST /pull-request-updates` returns immediately with a durable `preparing` operation (idempotently returning an existing active one). A background worker captures existing-file additions/modifications/deletions (new untracked files are excluded), computes the expected tree and canonical delta digest, asks the gateway to validate policy, branch, workflow paths, file modes, and current identity, then transitions to `awaiting_approval` or `preparation_failed`. `preparing` operations are not approvable and preparation resumes after broker restart.

Approval binds task/attempt/revision, allowlisted repository/PR number, expected old head SHA, snapshot digest, expected tree SHA, canonical delta digest, and commit message; it does not store gateway policy metadata. After operator approval the broker calls gateway execute; the gateway calls GitHub GraphQL `createCommitOnBranch` with `expectedHeadOid` and verifies the returned parent/tree. Ambiguous outcomes become `outcome_unknown` for explicit `reconcile-update`; default-branch/force-push/unapproved-branch updates, executable/mode changes, and workflow changes are rejected. `409 update_pending` blocks resume/message while an update is active.
