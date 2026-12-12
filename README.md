# inner-loop

A self-hosted inner loop for coding agents. Personal AI agents send work over MCP; the inner loop runs Pi Coding Agent in a disposable, isolated environment per task on NixOS. The web UI is another client of the same HTTP API.

- `inner-loop` is a provisional repository name.
- Plan: [`docs/implementation-plan.md`](./docs/implementation-plan.md)
- Decision records: [`docs/adr/`](./docs/adr/)

## Architecture (planned)

```
Personal AI Agent ──MCP over authenticated ingress──> MCP adapter ──> HTTP API
Web UI (Elm) ──private/LAN HTTP──────────────────────────────────────────────^
HTTP API ──> per-task environment (nspawn) ──> Pi Coding Agent
                                             └─ infrastructure-owned egress control
```

- There is one canonical HTTP API. MCP and the web UI are clients; task operations are not implemented twice.
- Starting a task returns immediately. Completion is observed by polling `get_status`.
- Containers are disposable. Conversations, logs, and artifacts are persisted outside.
- Secrets never enter the container. The egress proxy injects credentials per destination (phase d).

## Getting started

Choose the path that matches what you are running.

- HTTP API and local runner: [`docs/http-api.md`](./docs/http-api.md)
- Web UI (development): [`docs/web-ui.md`](./docs/web-ui.md)
- MCP adapter: [`docs/mcp-adapter.md`](./docs/mcp-adapter.md)
- NixOS deployment: [`docs/deploy.md`](./docs/deploy.md)
- Development, tests, and CI: [`docs/development.md`](./docs/development.md)

## Status

This is an implementation in progress. The HTTP API, MCP adapter, local and nspawn runners, session persistence, explicit resume, and a development-only web UI exist. Public ingress, egress control, retention cleanup, and production web hosting are not complete. See the [implementation plan](./docs/implementation-plan.md) and [decision records](./docs/adr/) for the current boundaries and open decisions.
