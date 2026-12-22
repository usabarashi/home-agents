# Deployment contract

- Status: Application contract; host and ingress values are environment-specific. Production deployment policy is not adopted.
- Date: 2026-12-07
- Scope: Application deployment, MCP ingress requirements, and a public-agent example

This document defines what the home-agents application expects from a deployment. Infrastructure owns public ingress, the concrete credential gateway, and the credential-injecting proxy for model requests. For the full API contract see [`http-api.md`](./http-api.md); for GitHub design history and boundaries see ADR-0033 and ADR-0034.

## 1. Application contract

| Item | Value |
| --- | --- |
| HTTP API | Loopback `127.0.0.1:18080` (module/example value) |
| MCP endpoint | Loopback or LAN adapter address; path `/mcp` |
| Authentication | None by default in the API or MCP adapter; terminated by infrastructure ingress or network policy. Optional Cloudflare Access JWT verification in the MCP adapter is off by default. |
| MCP transport | Streamable HTTP |
| Task lifecycle | `start_task`, then poll `get_status` |
| Secrets | Never passed into task containers or application logs |

**Security model.** The API and MCP adapter do not authenticate requests by default. Network reachability equals authority: any reachable client can submit tasks (code execution), read task/session state, logs, and workspace files, cancel or resume tasks, edit files, and request publication or merge/update operations. `X-Home-Agents-Client` is a self-declared label, not authentication. Host allowlisting only mitigates DNS rebinding; it is not authentication. Binding to loopback limits network exposure but does not isolate other users or processes on the same host. A non-loopback bind requires an explicit Host allowlist for DNS rebinding protection, and the API only includes loopback Host values in its allowlist when its own bind address is loopback (otherwise loopback Host values must be listed explicitly).

The application does not provide public ingress, DNS, identity-provider, or certificate configuration. An ingress in front of MCP must:

- terminate TLS before forwarding to the adapter;
- authenticate external clients before they reach the adapter;
- prevent unauthenticated direct reachability;
- expose only the authenticated MCP endpoint through ingress, keep the backing HTTP API private, and block direct public access to both service ports;
- forward the MCP endpoint without rewriting session semantics.

Any reverse proxy in front of the HTTP API must allow at least 16 MiB request bodies for task creation and follow-up message endpoints so Base64 image attachments are not rejected with an empty `413` before reaching the application (for example nginx `client_max_body_size 16m;`).

## 2. NixOS module integration

The flake exposes `nixosModules.default`. Replace the placeholder hostnames and paths for the environment:

```nix
{
  inputs.home-agents.url = "path:/srv/home-agents";

  outputs = { self, nixpkgs, home-agents, ... }: {
    nixosConfigurations.server = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      specialArgs = { inherit home-agents; };
      modules = [
        ./hardware-configuration.nix
        ./configuration.nix
        home-agents.nixosModules.default
        {
          services.home-agents = {
            enable = true;
            package = home-agents.packages.x86_64-linux.default;
            address = "127.0.0.1";
            port = 18080;
            runner = "nspawn";
            piPath = "/run/current-system/sw/bin/pi";
            piSettings = {
              defaultTools = [ "+codemode" ];
              defaultProjectTrust = "never";
            };
            agentsMd = builtins.readFile ./AGENTS.md;
            workspaceRoot = "/var/lib/home-agents/workspace";
            logRoot = "/var/lib/home-agents/logs";
            containerHelper = {
              enable = true;
              rootfs = home-agents.packages.x86_64-linux.container-rootfs;
            };
            mcp = {
              enable = true;
              package = home-agents.packages.x86_64-linux.mcp-adapter;
              address = "127.0.0.1";
              port = 18090;
              apiUrl = "http://127.0.0.1:18080";
              allowedHosts = [ "mcp.example.com" ];
            };
          };
        }
      ];
    };
  };
}
```

Attachments are disabled by default. Set `attachments.enable = true`, list allowed models in `attachments.imageModels` (`"*"` allows all), and optionally override `attachments.root` (default `<logRoot>/attachments`); the helper attachment source root is derived from the same setting.

The module requires `services.home-agents.package`; `mcp.package` is required when MCP is enabled. The nspawn runner additionally requires an absolute `piPath`, `containerHelper.enable = true`, and a prepared `containerHelper.rootfs`. The module rejects `runner = "local"` together with `containerHelper.enable = true`: local-runner task processes share the API UID and could otherwise reach the root helper socket. The MCP adapter runs under a separate dynamic user rather than the API user. The legacy GitHub broker socket is not exposed by the module. `piSettings` accepts a JSON-compatible attribute set that is written as Pi's `settings.json` (for local tasks, under the service user's `.pi/agent`; for nspawn tasks, copied into a writable per-container agent directory selected with `PI_CODING_AGENT_DIR`). `agentsMd` accepts a string written as Pi's user-level `AGENTS.md` for local tasks. For nspawn tasks it is appended to Pi's system prompt via `--append-system-prompt` so the container's default agent directory and profile stay in use; when `piSettings` is also set, both files are copied into the writable per-container agent directory instead. An existing JSON file can be loaded with `piSettings = builtins.fromJSON (builtins.readFile ./pi-settings.json);`, and an existing instructions file with `agentsMd = builtins.readFile ./AGENTS.md;`. The serialized settings and instructions live in the Nix store, so they must not contain credentials; real model credentials stay in the proxy outside the agent, and any local-runner authentication is provisioned separately. Setting `piSettings` or `agentsMd` to `null` leaves any previously written local file in place. With the nspawn runner, `piSettings` and `agentsMd` require `containerHelper.store = "/nix/store"` so the task container can read the generated files. The ingress must preserve the public hostname from `allowedHosts` as the upstream `Host` header (with or without port); the adapter rejects other Host values with 403.

For defense in depth, the MCP adapter can verify Cloudflare Access JWTs on `/mcp` using `Cf-Access-Jwt-Assertion`. Set both `mcp.accessTeamDomain` (an HTTPS origin such as `https://team.cloudflareaccess.com`) and `mcp.accessAudience` (the Access application AUD tag); `mcp.accessCertsUrl` optionally overrides the default `<teamDomain>/cdn-cgi/access/certs` JWKS URL. Verification checks the RSA signature, `iss`, `aud`, `exp`, and optional `nbf` (with 30 seconds of clock skew leeway), rejects redirects when fetching the JWKS URL, and rejects missing tokens with `401` and invalid tokens with `403`. Verification is disabled when both options are null (the default). `/healthz` remains unauthenticated, and this check does not authenticate the direct HTTP API.

## 3. Public personal-agent example

After infrastructure ingress authentication, a personal AI agent calls:

```text
https://mcp.example.com/mcp
```

It calls `start_task` with a prompt and optional model/resources, then `get_status` until a terminal state. The application does not inspect agent identity; authentication and authorization belong to the ingress. A generic application-level bearer token is not implemented and requires an explicit decision (ADR-0007); opt-in Cloudflare Access JWT verification in the MCP adapter is available as an additional layer but is off by default.

## 4. Real Pi prerequisites

### Local runner

The API service user needs an absolute `piPath`, a writable `HOME`, non-interactive Pi authentication, and a workspace repository the task may modify. Use only trusted repositories; the local runner uses host authentication and is not a filesystem sandbox (ADR-0004 phase (a) exception, to be removed before public exposure). Pi and task processes run as the API user, so they are inside the same trust boundary: they can read or modify the API home, Pi authentication, metadata database, logs, and all workspaces, can signal the API process, and can reach the loopback API directly. The module forbids enabling the root container helper with the local runner; use the nspawn runner when task isolation or helper access is required.

### Nspawn runner

The container rootfs needs Pi and its runtime dependencies. When `piSettings` is set, it also needs `/bin/sh` plus `/bin/mkdir`, `/bin/cp`, and `/bin/chmod` in the rootfs so the task wrapper can populate the writable agent directory. `agentsMd` alone does not require those utilities because Pi reads the generated store path directly. Do not pass Pi credentials or upstream API keys into the container. Model credentials are held by a credential-injecting loopback proxy outside the agent and injected only on upstream requests; the task environment receives only a placeholder key and the local proxy base URL. A fake Pi remains useful for transport/lifecycle tests that do not exercise a real model session.

## 5. Verification

- `nix flake check` on the host configuration.
- `systemctl status home-agents home-agents-mcp`.
- An unauthenticated request to the public hostname is rejected; an authenticated MCP `initialize` succeeds. When MCP Access JWT verification is enabled, requests without a token fail with `401`, invalid tokens fail with `403`, and a valid token succeeds.
- Direct connections from an external host to the API and MCP ports fail.
- Direct outbound connections from a task to non-proxy destinations fail; only the loopback gateway and Web proxy ports are reachable.
- A controlled fake-Pi task reaches `succeeded` (`failed` is not a pass).
- No ingress secret or real model credential appears in the Nix store, application environment, or container environment; tasks receive only the placeholder model key.

## 6. GitHub access

GitHub access is optional. The current deployment gives tasks a workspace through ordinary HTTPS Git and lets tasks use normal `git` commands and the `create-pr` CLI through a local credential gateway. Agents hold no GitHub credentials.

### Task flow

- `repository` is a canonical GitHub HTTPS URL. The API clones it with the configured Git executable; `GIT_CONFIG_*` routes GitHub URLs through the gateway.
- The gateway is reachable at the loopback HTTP endpoint configured by `usabarashi.githubCredentialGateway.agentPort` (default `18444`).
- GitHub App installation selection is the repository source of truth. The gateway discovers the selected repositories at startup and verifies App ID, installation ID, account, selected-repository mode, and suspension state. Restart the gateway after changing selected repositories.
- Allowed operations are `git-upload-pack`, `git-receive-pack` to non-default `refs/heads/*` branches, and `POST /github-api/repos/{owner}/{repo}/pulls`. Default-branch pushes, deletions, tag pushes, and merge operations are denied. Force-push protection relies on GitHub Rulesets.
- `create-pr --repo OWNER/REPO --head BRANCH --base main --title TITLE --body BODY [--draft]` creates a pull request through the gateway. The caller chooses draft or non-draft.
- `publication.mode = "create_draft_pr"` or `"create_pr"` only appends instruction to commit, push, and call `create-pr` to the task prompt; it does not run a broker publication workflow. The appended instruction asks for a descriptive English PR title (not `home-agents: task <id>`) and a Markdown body with `## Why`, `## What` (changes and verification), and `## References` (`Closes #N` or `N/A`).
- GitHub App credentials and installation tokens stay in the gateway process. Tokens are scoped per operation and cached only by the gateway.

### Gateway client credential checks

When the API talks to the credential gateway, it validates its local gateway configuration before each curl or git operation and fails closed if it is unsafe:

- The client key must be an absolute path to a regular file owned by the API effective user (or root) with no group or other permission bits (`0600` or stricter). Its parent directory must not be group- or world-writable unless it has the sticky bit.
- The client certificate and CA bundle must be absolute paths to regular files that are not group- or world-writable.
- The configured `curl` and `git` executable paths must be absolute.

These checks `stat` the configured paths immediately before use; `stat` follows symlinks, and the key check covers the immediate lexical parent directory rather than every ancestor or symlink target's parent. They do not open the files with `O_NOFOLLOW` or pin them by file descriptor, so a local attacker able to race path replacement could still exploit a TOCTOU window; the key, certificate, CA bundle, executable paths, and their parent directories must be controlled by the API service user or root.

### Trust boundary and limitations

The deployment must restrict the service to loopback with host policy (for example systemd `IPAddressAllow=localhost` / `IPAddressDeny=any` plus per-port egress rules) and provide a credential-less loopback Web forward proxy. The module itself configures neither the network policy nor proxy processes; the host configuration supplies them, and verification must confirm that direct task outbound connections fail.

The local runner still executes task processes under the same host user as the
service. Task-level process/filesystem isolation is not provided by this
loopback-only network policy alone, and third-party Web relays can still reach
GitHub without GitHub App credentials. Treat repository code as trusted until
nspawn/filesystem isolation is enabled for every task.

## 7. Database upgrade and rollback

API metadata migrations are forward-only (current schema v3). Before upgrading, stop the service and take a consistent backup of the API database (`HOME_AGENTS_DATABASE`) and its journal directory.

Before switching from a deployment that ran the broker group on shared workspace checkouts, migrate retained workspace directory ownership to the API user and group (or otherwise confirm those directories are accessible). Database migration alone does not change workspace ownership, and resume or cleanup will fail on directories the API user cannot access.

For nspawn tasks, stopped workspaces and session directories that still use the legacy host UID/GID 1000 are migrated to a private UID/GID range when the task is next resumed. The helper performs this migration only after the task is confirmed stopped; identity mapping remains rejected.

To roll back: stop the new binary, restore the pre-upgrade backup and journal over the upgraded files, then start the previous binary. Task metadata created or modified after the upgrade is not in the restored backup; preserve needed records before restoring. Do not start the previous binary against an upgraded schema without restoring first.
