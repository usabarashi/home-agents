# Home Agents

A self-hosted inner loop for coding agents. Personal AI agents send work over MCP; the nspawn runner executes Pi Coding Agent in a disposable, isolated environment per task on NixOS. The web UI is another client of the same HTTP API.

## Status

This repository is not approved for production use. Production web hosting and a production deployment policy are not adopted; the web UI is development-only, the local runner is for trusted repositories only, and the nspawn runner is the isolation path for untrusted repositories. Do not expose the API, MCP adapter, or web development server directly to untrusted networks.

## Architecture (current implementation)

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

- Implemented: one canonical HTTP API, MCP and development web clients, local and nspawn runners, session persistence, workspace editing, and the optional GitHub credential gateway.
- Planned or not implemented: public ingress, container egress isolation, automatic retention deletion, and production web hosting.
- Starting a task returns immediately. Completion is observed by polling `get_status`.
- Containers are disposable. Conversations, logs, and artifacts are persisted outside.
- Model credentials stay outside the agent in a credential-injecting loopback proxy; tasks receive only a placeholder key and a local proxy base URL. Container egress control is not yet implemented.
- GitHub credentials likewise stay outside the agent in the GitHub credential gateway. GitHub access is optional and default-off; branch pushes and pull-request writes are gateway-policy-gated (ADR-0033/0034).

## Security model

The HTTP API and MCP adapter do not authenticate requests by default. Network reachability is effectively full authority:

- Any client that can reach the API can submit tasks (which execute code in the task environment), read task/session state, logs, and workspace files, cancel or resume tasks, edit workspace files, and request publication or GitHub merge/update operations.
- Any client that can reach the MCP adapter can call every MCP tool, including `start_task` and `request_pull_request_merge`. Merge and PR update operations still require separate operator approval, but task submission and data access do not.
- `X-Home-Agents-Client` is a self-declared label, not authentication. `Host` allowlisting (`HOME_AGENTS_ALLOWED_HOSTS` / `allowedHosts`) only mitigates DNS rebinding; it does not authenticate or authorize clients. Binding to loopback limits network exposure but does not protect against other users or processes on the same host.
- The default safe deployment binds both services to loopback and places an authenticated ingress or strict network policy in front of them. A non-loopback bind still accepts unauthenticated requests; the NixOS module requires an explicit Host allowlist for DNS rebinding protection, and the API only auto-accepts loopback Host headers when bound to loopback.
- The MCP adapter supports opt-in Cloudflare Access JWT verification (`Cf-Access-Jwt-Assertion`) as defense in depth, configured with `services.home-agents.mcp.accessTeamDomain` / `.accessAudience` (default off). It protects `/mcp`, leaves `/healthz` public, and does not protect the direct HTTP API.
- The LAN installer requires a non-`/0` `CLIENT_CIDR` firewall restriction unless an explicit unsafe override is supplied, and rejects identical API and MCP ports.

See [`docs/deploy.md`](./docs/deploy.md), [`docs/mcp-adapter.md`](./docs/mcp-adapter.md), and [`docs/deploy-lan.md`](./docs/deploy-lan.md) for deployment details.

## Getting started

- HTTP API and local runner: [`docs/http-api.md`](./docs/http-api.md)
- Web UI (development): [`docs/web-ui.md`](./docs/web-ui.md)
- MCP adapter: [`docs/mcp-adapter.md`](./docs/mcp-adapter.md)
- NixOS deployment: [`docs/deploy.md`](./docs/deploy.md)
- Development, tests, and CI: [`docs/development.md`](./docs/development.md)
- Retention cleanup and explicit deletion: [`docs/cleanup.md`](./docs/cleanup.md)
- Manual reconciliation for retained resume attempts: [`docs/reconciliation.md`](./docs/reconciliation.md)

The local runner is intended for trusted repositories only. It uses host authentication and does not provide filesystem isolation. Local-runner Pi and task processes run as the same UID and group as the API, so every process running as that user is inside one trust boundary: task code can read or modify the API home, Pi authentication, metadata database, logs, and every task workspace, and can reach the loopback API. The NixOS module rejects combining `runner = "local"` with `containerHelper.enable`, because local tasks could otherwise connect to the root container helper socket. The legacy GitHub broker socket is no longer exposed by the module. The MCP adapter runs under a separate dynamic user, so it cannot read API files or the helper socket. Use `runner = "nspawn"` for untrusted repositories.
