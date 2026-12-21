# MCP adapter

Thin Node.js 22 + TypeScript MCP server (Streamable HTTP) in front of the HTTP API. It holds no task state or secrets.

The adapter does not authenticate requests by default: anyone who can reach its port can call every tool, including `start_task` (code execution) and `request_pull_request_merge` (merge/update operations still require separate operator approval). `HOME_AGENTS_MCP_ALLOWED_HOSTS` only mitigates DNS rebinding and is not authentication. Bind to loopback and use an authenticated ingress or strict network restrictions, or enable the opt-in Cloudflare Access JWT verification described below.

## Tools

- Task and sessions: `start_task`, `get_status`, `resume_task`, `send_message`, `list_sessions`, `get_session`.
- Publication: `request_publication`, `get_publication_status`.
- Pull requests: `get_pull_request_ci`, `request_pull_request_merge`, `get_pull_request_merge_status`, `request_pull_request_update`, `get_pull_request_update_status`.

Tool behavior follows the HTTP API:

- `start_task` accepts `prompt`, optional `repository`, `model`, `resources`, `pull_request`, `publication: {"mode":"create_draft_pr"}`, and `attachments` (up to 4 PNG/JPEG/WebP Base64 objects, same size and model limits as the HTTP API). With the broker or `githubGateway` path, `repository` is a canonical GitHub URL. `pull_request` requires `repository` and creates a read-only PR Task pinned to that PR's base/head identity. The schema still accepts `research_repository`, but the API rejects it with `research_repository_unavailable`.
- `send_message(task_id, prompt, model?, attachments?)` continues a finished (terminal, non-interrupted) task by starting a new attempt in its existing workspace and Pi session with the supplied follow-up prompt. It does not steer a running task. `model` overrides the model for that new attempt only; the nspawn runner returns `409 model_override_unavailable`.
- `request_publication` requests operator approval for a succeeded task; it captures an immutable snapshot, returns a pending operation without waiting for commit preparation, and never approves or writes to GitHub. Use `get_publication_status` to poll preparation (`commit_pending` → `snapshot_ready`) and approval state. Manual publication requires the broker `gateway-publication` mode.
- `publication.mode = "create_draft_pr"` requests automatic draft-PR publication after a successful Task. The opt-in is persisted broker-side, no separate publication request or operator approval is needed, manual publications are never auto-approved, and a task publishes at most once (status includes the publication `attempt_id`; a ready snapshot from another attempt is rejected).
- `get_pull_request_ci(task_id)` returns gateway-observed check-run/commit-status evidence for the Task's pinned head SHA. After an approved update moves the PR head, the original PR Task remains pinned to its old head; create a new PR Task for the updated head.
- `request_pull_request_merge(task_id, merge_method?)` verifies gateway merge policy and creates a pending operator-approved merge operation; it never approves or merges. `get_pull_request_merge_status` polls its state.
- `request_pull_request_update(task_id)` creates a durable `preparing` operation and returns immediately. A broker background worker captures existing-file changes, computes the expected tree and delta digest, asks the gateway to validate them, and moves to `awaiting_approval` or `preparation_failed`; it never pushes before approval. `get_pull_request_update_status` polls its state.

Merge and update operations require the broker `gateway-publication` mode; the API-direct `githubGateway` mode returns `pull_request_merge_unavailable` / `pull_request_update_unavailable`. Human approval remains an operator CLI/socket action. After update approval, GitHub GraphQL `createCommitOnBranch` with `expectedHeadOid` creates one child commit on the PR branch, after which CI can be polled again.

## Build and run

```sh
cd mcp-adapter
npm ci
npm test
npm run build
HOME_AGENTS_API_URL=http://127.0.0.1:8080 npm start
```

The adapter listens on `http://127.0.0.1:8090/mcp` by default. Configuration:

- `HOME_AGENTS_API_URL` (default `http://127.0.0.1:8080`)
- `HOME_AGENTS_MCP_HOST` / `HOME_AGENTS_MCP_PORT`
- `HOME_AGENTS_CLIENT_LABEL` (sent as `X-Home-Agents-Client`)
- `HOME_AGENTS_API_TIMEOUT_MS` / `HOME_AGENTS_START_TIMEOUT_MS` (start default `180000`; may wait for checkout)
- `HOME_AGENTS_MCP_SESSION_TTL_MS` (default `300000`) / `HOME_AGENTS_MCP_MAX_SESSIONS` (default `100`)
- `HOME_AGENTS_MCP_ALLOWED_HOSTS` (required for non-loopback binds; comma-separated Host values, ports ignored; DNS rebinding protection only, not authentication)
- `HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN` / `HOME_AGENTS_MCP_ACCESS_AUD` (optional Cloudflare Access JWT verification; must be set together; default off)
- `HOME_AGENTS_MCP_ACCESS_CERTS_URL` (optional HTTPS JWKS URL; defaults to `<team domain>/cdn-cgi/access/certs`)

When Access JWT verification is enabled, requests to `/mcp` must carry a valid `Cf-Access-Jwt-Assertion` token signed by the configured team's JWKS. The adapter validates the RSA signature, issuer, audience, expiration, and optional `not-before` claim (allowing 30 seconds of clock skew), refuses JWKS fetch redirects, and rejects missing tokens with `401` and invalid tokens with `403`. `/healthz` stays unauthenticated for health probes. This check only protects the MCP adapter; the direct HTTP API remains unauthenticated and should stay on loopback or behind its own restrictions.

Use `http://127.0.0.1:8090/mcp` as the MCP Inspector Streamable HTTP URL. Binding a non-loopback address exposes unauthenticated task submission unless Access JWT verification or a separate authentication/network layer is used. The manual end-to-end procedure is in [`local-smoke.md`](./local-smoke.md); the LAN procedure is in [`deploy-lan.md`](./deploy-lan.md).

The flake exposes `.#packages.<system>.mcp-adapter`. The NixOS module can run it with `services.home-agents.mcp.enable = true`; configure `services.home-agents.mcp.package`, `.address`, `.port`, and `.allowedHosts`, and optionally `.accessTeamDomain` / `.accessAudience` / `.accessCertsUrl` for Cloudflare Access JWT verification.
