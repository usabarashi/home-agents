# Deployment contract

- Status: Draft contract; host and ingress values are environment-specific
- Date: 2026-12-07
- Scope: Application deployment, MCP ingress requirements, and a public-agent example

This document defines what the home-agents application expects from a deployment. Infrastructure owns public ingress and the concrete credential gateway. For the full API contract see [`http-api.md`](./http-api.md); for GitHub design history and boundaries see ADR-0033 and ADR-0034.

## 1. Application contract

| Item | Value |
| --- | --- |
| HTTP API | Loopback `127.0.0.1:18080` (module/example value) |
| MCP endpoint | Loopback or LAN adapter address; path `/mcp` |
| Authentication | Terminated by infrastructure ingress, not the application |
| MCP transport | Streamable HTTP |
| Task lifecycle | `start_task`, then poll `get_status` |
| Secrets | Never passed into task containers or application logs |

The application does not provide public ingress, DNS, identity-provider, or certificate configuration. An ingress in front of MCP must:

- terminate TLS before forwarding to the adapter;
- authenticate external clients before they reach the adapter;
- prevent unauthenticated direct reachability;
- expose only the authenticated MCP endpoint through ingress, keep the backing HTTP API private, and block direct public access to both service ports;
- forward the MCP endpoint without rewriting session semantics.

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

The module requires `services.home-agents.package`; `mcp.package` is required when MCP is enabled. The nspawn runner additionally requires an absolute `piPath`, `containerHelper.enable = true`, and a prepared `containerHelper.rootfs`. The ingress must preserve the public hostname from `allowedHosts` as the upstream `Host` header (with or without port); the adapter rejects other Host values with 403.

## 3. Public personal-agent example

After infrastructure ingress authentication, a personal AI agent calls:

```text
https://mcp.example.com/mcp
```

It calls `start_task` with a prompt and optional model/resources, then `get_status` until a terminal state. The application does not inspect agent identity; authentication and authorization belong to the ingress. An application-level bearer token is not implemented and requires an explicit decision (ADR-0007).

## 4. Real Pi prerequisites

### Local runner

The API service user needs an absolute `piPath`, a writable `HOME`, non-interactive Pi authentication, and a workspace repository the task may modify. Use only trusted repositories; the local runner uses host authentication and is not a filesystem sandbox (ADR-0004 phase (a) exception, to be removed before public exposure).

### Nspawn runner

The container rootfs needs Pi and its runtime dependencies. Do not pass Pi credentials or upstream API keys into the container. A real model task requires the infrastructure egress path to authenticate model requests without placing credentials in the container; until then use a fake Pi for transport/lifecycle tests. Record any temporary network path and do not treat reachability alone as authentication.

## 5. Verification

- `nix flake check` on the host configuration.
- `systemctl status home-agents home-agents-mcp`.
- An unauthenticated request to the public hostname is rejected; an authenticated MCP `initialize` succeeds.
- Direct connections from an external host to the API and MCP ports fail.
- A controlled fake-Pi task reaches `succeeded` (`failed` is not a pass).
- No ingress secret or model credential appears in the Nix store, application environment, or container environment.

## 6. GitHub access

GitHub access is optional. `githubBroker.enable` is `false` by default; prompt-only tasks need no GitHub configuration. ADR-0033 and ADR-0034 remain Proposed. Runtime write behavior is default-off and requires explicit broker enablement, mode selection, gateway action policy, and operator approval (apart from the explicit `create_draft_pr` Task flow). `githubBroker` and `githubGateway` are mutually exclusive.

### Broker modes

`services.home-agents.githubBroker` creates a dedicated broker user/group, state directory, request socket under `/run/home-agents-github-broker`, and (in `gateway-publication` mode) an operator socket. `operatorUser` defaults to `root`; the API user is added to the broker group for socket access.

- `mode = "gateway-publication"` (default): delegates GitHub reads and typed write/merge/update operations to the external credential gateway configured with `gatewayUrl`, runtime mTLS CA/client certificate/client key files, and a non-empty `gatewayPublicationRepositoryIds` list. No GitHub App private key or token minting lives in home-agents; the gateway is the final policy enforcement point. Other repositories remain read-only.
- `mode = "public-read-only"`: requires no gateway settings or operator socket. Resolves and checks out public repositories anonymously as read-only bindings; private, missing, renamed, or visibility-changed repositories fail closed. Publication is always disabled; local-runner tasks still execute repository code with host authentication, so use only trusted repositories.

```nix
services.home-agents.githubBroker = {
  enable = true;
  mode = "gateway-publication";
  operatorUser = "root";
  gatewayUrl = "https://127.0.0.1:18443";
  gatewayCaFile = "/run/github-credential-gateway-certs/ca.crt";
  gatewayClientCertificateFile = "/run/github-credential-gateway-certs/client.crt";
  gatewayClientKeyFile = "/run/github-credential-gateway-certs/client.key";
  gatewayPublicationRepositoryIds = [ 766979350 ];
};
```

Module assertions require HTTPS origins without userinfo/query/fragment/path/trailing slash/whitespace, absolute runtime certificate paths outside the Nix store, `broker`/`operator`/`API` users distinct when applicable (the API and broker users/groups must not be `root`, and broker group must differ from the API group), no gateway settings in `public-read-only` mode, broker database state outside user-writable directories, and non-overlapping helper/broker socket directories, API/MCP ports, and helper workspace paths; `githubBroker` and `githubGateway` are mutually exclusive. The broker state root is derived beside `githubBroker.databasePath` and created with broker ownership. Switching from `gateway-publication` to `public-read-only` does not turn existing editable bindings or pending publications into read-only writes: editable bindings fail revalidation and publication is rejected. The broker holds only a broker-scoped mTLS client credential in `gateway-publication` mode; GitHub App credentials and token minting remain in the gateway deployment ([ADR-0034](./adr/0034-credential-aware-egress-and-trust-domains.md)).

### External read-only gateway consumer

`services.home-agents.githubGateway` enables the API-direct read-only consumer. It resolves canonical repository URLs and clones through the gateway using isolated Git configuration; newly resolved gateway bindings are read-only and reject workspace edits, publication endpoints return `503 publication_unavailable`, and no local broker or direct GitHub fallback is used. Runtime env equivalents: `HOME_AGENTS_GITHUB_GATEWAY_URL`, `..._CA_FILE`, `..._CLIENT_CERT_FILE`, `..._CLIENT_KEY_FILE`, and optional `..._CURL` / `..._GIT`.

Fresh clone happens at task creation. The API-direct `githubGateway` mode does not run a periodic lease/revalidation loop or automatically cancel a running task if repository authorization changes after checkout; terminal-task reads, workspace operations, and resume/message admission reuse the existing workspace. In broker mode, the API lease loop performs periodic repository revalidation and cancellation. A completed task carrying a legacy editable binding can still edit its local workspace without gateway revalidation; publication remains unavailable, and pending broker publications are not resumed in this mode. Gateway outage, denied repositories, identity changes, and invalid responses fail closed. In this mode the local broker service, operator socket, and broker publication workers are not configured.

### Publication, PR Tasks, merge, and updates

Gateway actions are explicit per repository: `read`, `create_draft_pr`, `merge_pull_request`, and `update_pull_request_head`. Write execution routes require the corresponding action; merge/update also require their configured policies and necessary GitHub App permissions. The infrastructure prototype uses the reduced policy label `gateway-enforced-create-only` and can restrict repositories without GitHub rulesets to create-only draft PRs; merge remains default-off and has not been exercised live. Reduced policy is not a substitute for ADR-0033 ruleset-backed acceptance.

- **Manual publication**: operator-approved CLI/socket flow after snapshot preparation reaches `snapshot_ready`; approval binds the snapshot digest and publication operation. Snapshot collection accepts workflow changes because the gateway enforces workflow-path policy on the write path.
- **Explicit Task publication**: `publication.mode = "create_draft_pr"` makes the API automatically request a broker publication after success, discovers new workspace files, and auto-approves only that persisted automatic publication. Failed, cancelled, or interrupted tasks are not published; a task publishes at most once.
- **PR Tasks and CI**: read-only Tasks bind fixed PR/head identity and expose gateway-mirrored check/status evidence. Task reads are local; live PR head/base checks occur in gateway write operations. PR Tasks cannot publish or edit the workspace.
- **Merge**: operator-approved single-use operations progress through `awaiting_approval` → `approved` → `executing` → `merged`/`failed`/`outcome_unknown`. The gateway revalidates policy, PR/base/head identity, workflow paths, checks/statuses, and mergeability before GitHub's merge API with expected head SHA. Ambiguous outcomes require explicit `reconcile-merge`; do not retry blindly. GitHub's merge API is not atomic with base/CI changes. Merge support is default-off (`merge_pull_request` action plus non-empty required-check policy), and interrupted `executing` records become `outcome_unknown` on broker startup.
- **Existing-PR update**: prepares existing-file modifications/deletions asynchronously (`preparing` → `awaiting_approval` or `preparation_failed`; preparation resumes after broker restart), then after operator approval calls GitHub GraphQL `createCommitOnBranch` with `expectedHeadOid` and verifies the returned commit parent/tree. Mode/executable changes and workflow changes are rejected; new untracked files are excluded. Ambiguous outcomes become `outcome_unknown` and require explicit `reconcile-update`; expired approvals require a new request.

Operator commands (publication operation IDs are `publication-<task-id>-<revision>`):

```sh
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock inspect publication-<task-id>-1
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock list <task-id>
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock approve publication-<task-id>-1 <digest>
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock reject publication-<task-id>-1
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock include publication-<task-id>-1 PATH...

home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock inspect-merge merge-<task-id>-1
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock approve-merge merge-<task-id>-1 <payload-digest>
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock reject-merge merge-<task-id>-1
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock list-merges <task-id>
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock reconcile-merge merge-<task-id>-1

home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock inspect-update update-<task-id>-1
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock approve-update update-<task-id>-1 <payload-digest>
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock reject-update update-<task-id>-1
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock list-updates <task-id>
home-agents-github-operator --socket /run/home-agents-github-broker/operator.sock reconcile-update update-<task-id>-1
```

Use `--socket` or `HOME_AGENTS_GITHUB_OPERATOR_SOCKET`. Publication operations use `inspect`/`list`/`approve`/`reject`/`include`; merge and update use the subcommands shown above.

### Trust boundary and limitations

Co-located operation is not isolated production. The host can compromise both services. In API-direct `githubGateway` mode the API user and local-runner task processes share a Unix identity and can read the workload client key; this is not per-task or per-workload isolation. Network-enforced container egress remains unimplemented. Keep the local runner limited to trusted repositories and keep publication disabled for repositories whose real-environment ruleset/policy acceptance cannot be verified. See ADR-0034's assurance levels and residual risks.

## 7. Database upgrade and rollback

API and broker metadata migrations are forward-only (current schema v3 for API metadata and v10 for broker metadata). Before upgrading, stop the services and take a consistent backup of the API database (`HOME_AGENTS_DATABASE`) or broker database and its journal directory.

To roll back: stop the new binary, restore the pre-upgrade backup and journal over the upgraded files, then start the previous binary. Task metadata created or modified after the upgrade is not in the restored backup; preserve needed records before restoring. Do not start the previous binary against an upgraded schema without restoring first.
