# home-agents

A self-hosted inner loop for coding agents. Personal AI agents send work over MCP; the nspawn runner executes Pi Coding Agent in a disposable, isolated environment per task on NixOS. The web UI is another client of the same HTTP API.

## Architecture (planned)

```mermaid
flowchart LR
  Agent["Personal AI Agent"]
  MCP["MCP adapter"]
  Web["Web UI (Elm)"]
  API["HTTP API"]

  subgraph Env["per-task environment (nspawn)"]
    Pi["Pi Coding Agent"]
    Egress["infrastructure-owned egress control"]
    Pi --- Egress
  end

  Agent -->|"MCP over authenticated ingress"| MCP
  MCP --> API
  Web -->|"private/LAN HTTP"| API
  API --> Env
```

- There is one canonical HTTP API. MCP and the web UI are clients; task operations are not implemented twice.
- Starting a task returns immediately. Completion is observed by polling `get_status`.
- Containers are disposable. Conversations, logs, and artifacts are persisted outside.
- Planned: an infrastructure-managed egress proxy will inject credentials per destination. Egress control is not yet implemented.

## Getting started

Choose the path that matches what you are running.

- HTTP API and local runner: [`docs/http-api.md`](./docs/http-api.md)
- Web UI (development): [`docs/web-ui.md`](./docs/web-ui.md)
- MCP adapter: [`docs/mcp-adapter.md`](./docs/mcp-adapter.md)
- NixOS deployment: [`docs/deploy.md`](./docs/deploy.md)
- Development, tests, and CI: [`docs/development.md`](./docs/development.md)
- Retention cleanup and explicit deletion: [`docs/cleanup.md`](./docs/cleanup.md)
- Manual reconciliation for retained resume attempts: [`docs/reconciliation.md`](./docs/reconciliation.md)

The local runner is intended for trusted repositories only. It uses host authentication and does not provide filesystem isolation.

## Status

This is an implementation in progress. The HTTP API, MCP adapter, local and nspawn runners, session persistence, explicit resume, terminal-task follow-up instructions, repository workspace editing, and a development-only web UI exist. GitHub broker support is implemented behind the default-off `githubBroker` configuration (`enable = true` is required in addition to setting `mode`). ADR-0033 remains Proposed, but its status does not disable writes at runtime: a configured `gateway-publication` broker can perform operator-approved merge and update operations, and an explicit `publication.mode = "create_draft_pr"` Task intent can automatically publish a draft PR subject to gateway policy. A deployment using `public-read-only` must also set `githubBroker.enable = true` and `githubBroker.mode = "public-read-only"` to resolve and check out public repositories anonymously with read-only bindings; publication and workspace editing are disabled, and prompt-only tasks also work with the broker disabled. Alternatively, `githubGateway.enable = true` delegates read-only repository resolution and Git clone to an external infrastructure-managed credential gateway over mTLS (ADR-0034); the proxy implementation is not in this repository, publication remains disabled, and local broker credentials are not configured in that mode. Read-only does not sandbox repository code on the trusted local runner. Public ingress, egress control, automatic retention policy, manual record clearing, and production web hosting are not complete. Failed-record recovery is an explicit single-task command. See the [implementation plan](./docs/implementation-plan.md) and [decision records](./docs/adr/) for the current boundaries and open decisions.
