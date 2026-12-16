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
  API -.->|"optional GitHub access"| Broker["GitHub broker / gateway consumer"]
  Broker --> GitHub["GitHub / credential gateway"]
```

- There is one canonical HTTP API. MCP and the web UI are clients; task operations are not implemented twice.
- Starting a task returns immediately. Completion is observed by polling `get_status`.
- Containers are disposable. Conversations, logs, and artifacts are persisted outside.
- Planned: an infrastructure-managed egress proxy will inject credentials per destination. Container egress control is not yet implemented.
- GitHub access through the broker/gateway is optional and default-off; publication, merge, and update writes are gateway-policy-gated (ADR-0033/0034).

## Getting started

- HTTP API and local runner: [`docs/http-api.md`](./docs/http-api.md)
- Web UI (development): [`docs/web-ui.md`](./docs/web-ui.md)
- MCP adapter: [`docs/mcp-adapter.md`](./docs/mcp-adapter.md)
- NixOS deployment: [`docs/deploy.md`](./docs/deploy.md)
- Development, tests, and CI: [`docs/development.md`](./docs/development.md)
- Retention cleanup and explicit deletion: [`docs/cleanup.md`](./docs/cleanup.md)
- Manual reconciliation for retained resume attempts: [`docs/reconciliation.md`](./docs/reconciliation.md)

The local runner is intended for trusted repositories only. It uses host authentication and does not provide filesystem isolation.

## Status

Implemented: the HTTP API, MCP adapter, local and nspawn runners, session persistence, explicit resume, terminal-task follow-up instructions, repository workspace editing, and a development-only web UI.

GitHub access is optional and default-off:

- `services.home-agents.githubBroker` supports `public-read-only` (anonymous public checkout) and `gateway-publication` (reads and typed writes through an external credential gateway). `gateway-publication` supports read-only PR Tasks/CI, operator-approved publication/merge/existing-PR updates, and explicit Task `publication.mode = "create_draft_pr"` draft publication. Manual flows require operator approval; the explicit `create_draft_pr` Task flow auto-approves only its own persisted publication. Merge is never automatic.
- `services.home-agents.githubGateway` is a mutually exclusive read-only gateway consumer for repository resolution and clone; publication endpoints are unavailable in that mode.
- ADR-0033 and ADR-0034 remain Proposed. Configured runtime behavior does not make them Accepted.

Not complete: public ingress, container egress control, automatic retention deletion, manual record clearing, and production web hosting. Failed-record recovery is an explicit single-task command. See the [implementation plan](./docs/implementation-plan.md) and [decision records](./docs/adr/).
