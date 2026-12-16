# MCP adapter

A thin Node.js 22 + TypeScript adapter in front of the HTTP API.

The MCP adapter is a thin Node.js 22 + TypeScript layer under `mcp-adapter/`. It exposes `start_task`, `get_status`, `resume_task`, `request_publication`, `get_publication_status`, `get_pull_request_ci`, `request_pull_request_merge`, `get_pull_request_merge_status`, `request_pull_request_update`, `get_pull_request_update_status`, `list_sessions`, and `get_session` over Streamable HTTP. `request_publication` captures an immutable snapshot and returns a pending publication operation without waiting for commit preparation; it never approves or writes to GitHub. Use `get_publication_status` with the task ID and operation ID to poll preparation (`commit_pending` → `snapshot_ready`) and approval state. With the GitHub broker or `githubGateway` path, `start_task.repository` is an optional canonical GitHub URL. An optional `publication: {"mode":"create_draft_pr"}` requests automatic draft-PR publication after the Task succeeds; the opt-in is persisted broker-side, no separate publication request or operator approval is needed, manual publications can never be auto-approved, and a task publishes at most once (status includes the publication attempt_id; a ready snapshot from a different attempt is rejected). An optional positive integer `pull_request` requires `repository` and creates a read-only Task bound to that PR's fixed base/head identity, checked out at `refs/pull/<n>/head` after verifying the bound head SHA. The adapter schema also accepts the planned `research_repository` field, but the current API rejects it with `research_repository_unavailable`; use `repository` with a public read-only broker binding instead. `get_pull_request_ci(task_id)` returns gateway-observed check-run/commit-status evidence for that task's pinned head SHA. After an approved update advances the PR head, the original PR Task remains bound to its old head; start a new PR Task bound to the updated head and poll its CI with `get_pull_request_ci`. `request_pull_request_merge(task_id, merge_method?)` verifies gateway merge policy and creates a pending merge operation bound to the PR identity; it never approves or merges. Merge and update operations are available only through the broker `gateway-publication` mode; the API-direct `githubGateway` mode is read-only and returns `pull_request_merge_unavailable`/`pull_request_update_unavailable`. `get_pull_request_merge_status` polls its state. `request_pull_request_update(task_id)` durably creates a `preparing` update operation and returns immediately; the broker background preparation worker captures the succeeded PR Task workspace snapshot (existing-file changes), computes the expected tree and canonical delta digest locally, has the gateway validate the prepared update, and transitions to `awaiting_approval` or `preparation_failed`; it never pushes. The gateway rejects executable/mode changes (including changes to existing executable files), workflow paths, disallowed branches, stale heads, and policy violations. `get_pull_request_update_status` polls its state. Human operator approval remains an operator CLI/socket action; after approval the gateway pushes a single child commit onto the existing PR branch using GitHub GraphQL `createCommitOnBranch` with `expectedHeadOid`, then CI can be polled again.

```sh
cd mcp-adapter
npm ci
npm test
npm run build
INNER_LOOP_API_URL=http://127.0.0.1:8080 npm start
```

The adapter listens on `http://127.0.0.1:8090/mcp` by default. Configure it with:

- `INNER_LOOP_API_URL` (default `http://127.0.0.1:8080`)
- `INNER_LOOP_MCP_HOST` / `INNER_LOOP_MCP_PORT`
- `INNER_LOOP_CLIENT_LABEL` (sent as `X-Inner-Loop-Client`)
- `INNER_LOOP_API_TIMEOUT_MS`
- `INNER_LOOP_START_TIMEOUT_MS` (default `180000`; `start_task` may wait for checkout)
- `INNER_LOOP_MCP_SESSION_TTL_MS` (default `300000`)
- `INNER_LOOP_MCP_MAX_SESSIONS` (default `100`)
- `INNER_LOOP_MCP_ALLOWED_HOSTS` (required for non-loopback binds; comma-separated Host header values, ports are ignored)

Use `http://127.0.0.1:8090/mcp` as the MCP Inspector Streamable HTTP URL. The adapter holds no task state or secrets. The end-to-end manual procedure is in [`local-smoke.md`](./local-smoke.md). Binding `INNER_LOOP_MCP_HOST` to a non-loopback address exposes unauthenticated task submission; put authentication or network restrictions in front of it.

The flake packages the adapter as `.#packages.<system>.mcp-adapter`. The NixOS module can run it with `services.inner-loop.mcp.enable = true` and `services.inner-loop.mcp.package`; `services.inner-loop.mcp.address` and `.port` select the MCP bind. For the interim LAN check before public ingress, including generated systemd units and a remote client test, see [`deploy-lan.md`](./deploy-lan.md). The LAN path exposes an unauthenticated MCP endpoint and must remain on a trusted network.
