# home-agents

A self-hosted inner loop for coding agents. Personal AI agents send work over MCP; the nspawn runner executes Pi Coding Agent in a disposable, isolated environment per task on NixOS. The web UI is another client of the same HTTP API.

## Architecture

```mermaid
flowchart LR
  Agent["Personal AI Agent"]
  MCP["MCP adapter"]
  Web["Web UI (Elm)"]
  API["HTTP API"]

  subgraph Env["per-task environment (nspawn)"]
    Pi["Pi Coding Agent"]
  end

  Agent -->|"MCP"| MCP
  MCP --> API
  Web -->|"HTTP"| API
  API --> Env
```

- There is one canonical HTTP API. MCP and the web UI are clients; task operations are not implemented twice.
- Starting a task returns immediately. Completion is observed by polling `get_status`.
- Containers are disposable. Conversations, logs, and artifacts are persisted outside.
- Model credentials stay outside the agent in a credential-injecting loopback proxy; tasks receive only a placeholder key and a local proxy base URL. Container egress control is not yet implemented.
- GitHub credentials likewise stay outside the agent in the GitHub credential gateway. GitHub access is optional and default-off; branch pushes and pull-request writes are gateway-policy-gated (ADR-0033/0034).

## Getting started

- HTTP API and local runner: [`docs/http-api.md`](./docs/http-api.md)
- Web UI (development): [`docs/web-ui.md`](./docs/web-ui.md)
- MCP adapter: [`docs/mcp-adapter.md`](./docs/mcp-adapter.md)
- NixOS deployment: [`docs/deploy.md`](./docs/deploy.md)
- Development, tests, and CI: [`docs/development.md`](./docs/development.md)
- Retention cleanup and explicit deletion: [`docs/cleanup.md`](./docs/cleanup.md)
- Manual reconciliation for retained resume attempts: [`docs/reconciliation.md`](./docs/reconciliation.md)

The local runner is intended for trusted repositories only. It uses host authentication and does not provide filesystem isolation.
