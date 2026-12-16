# Deployment contract

- Status: Draft contract; host and ingress values are environment-specific
- Date: 2026-12-07
- Scope: Application deployment, MCP ingress requirements, and a public-agent example

This document defines what the inner-loop application expects from a deployment. The public ingress implementation is infrastructure-owned; it is not part of this repository. The LAN check in [`deploy-lan.md`](./deploy-lan.md) remains the first transport validation.

## 1. Application contract

| Item | Value |
| --- | --- |
| HTTP API | Loopback `127.0.0.1:18080` |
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
- forward the MCP endpoint without rewriting the session semantics.

## 2. NixOS module integration

The inner-loop flake exposes `nixosModules.default`. Add the flake as an input to the host configuration and import the module. The example uses placeholder hostnames; replace them with the environment's values.

```nix
{
  inputs.inner-loop.url = "path:/srv/inner-loop";

  outputs = { self, nixpkgs, inner-loop, ... }: {
    nixosConfigurations.server = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      specialArgs = { inherit inner-loop; };
      modules = [
        ./hardware-configuration.nix
        ./configuration.nix
        inner-loop.nixosModules.default
        {
          services.inner-loop = {
            enable = true;
            package = inner-loop.packages.x86_64-linux.default;
            address = "127.0.0.1";
            port = 18080;
            runner = "nspawn";
            piPath = "/run/current-system/sw/bin/pi";
            workspaceRoot = "/var/lib/inner-loop/workspace";
            logRoot = "/var/lib/inner-loop/logs";
            containerHelper = {
              enable = true;
              rootfs = inner-loop.packages.x86_64-linux.container-rootfs;
            };
            mcp = {
              enable = true;
              package = inner-loop.packages.x86_64-linux.mcp-adapter;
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

The module requires `services.inner-loop.package` and `services.inner-loop.mcp.package`. The nspawn runner additionally requires an absolute `piPath` and a prepared `containerHelper.rootfs`; see the module assertions.

The ingress must preserve the public hostname from `allowedHosts` as the upstream `Host` header, with or without a port. Do not replace it with the adapter loopback address; the adapter rejects any other Host value with 403.

## 3. Public personal-agent example

A personal AI agent can call the MCP endpoint after the infrastructure ingress has authenticated it.

```text
https://mcp.example.com/mcp
```

The client calls:

1. `start_task` with a prompt and optional model/resources.
2. `get_status` until the task reaches a terminal state.

The application does not inspect the agent's identity. Authentication and authorization belong to the ingress. An application-level bearer token is a fallback that requires an explicit decision in ADR-0007 and a documented rotation procedure.

## 4. Real Pi prerequisites

The LAN check uses a fake Pi. Authentication is runner-specific.

### Local runner

The API service user needs:

- an absolute `piPath`
- a writable `HOME`
- non-interactive Pi authentication for that user
- a workspace repository that the task may modify

Use this runner only with trusted repositories. It uses the ADR-0004 phase (a) host-auth exception, which must be removed before public exposure in phase (c).

### Nspawn runner

The container rootfs needs the same Pi executable and its runtime dependencies. Do not pass Pi credentials or upstream API keys into the container. A real model task is out of scope until the infrastructure egress path can authenticate the model request without placing a credential in the container; until then, use a fake Pi for transport and lifecycle tests.

For an initial local run, use a documented temporary network path if needed and record which path was used. Do not treat network reachability alone as authentication.

## 5. Verification

- `nix flake check` on the host configuration.
- `systemctl status inner-loop inner-loop-mcp`.
- A request to the public hostname without ingress authentication is rejected.
- An authenticated MCP `initialize` succeeds.
- Direct connections from an external host to the API port and MCP service port both fail.
- A controlled fake-Pi task reaches `succeeded`; `failed` is not a passing result.
- No ingress secret or model credential appears in the Nix store, application environment, or container environment.

## Open questions

- Which host owns the application deployment?
- Which ingress implementation and identity provider does the infrastructure use?
- Which MCP hostname and authentication flow does the client support?
- Real Pi first, or an authenticated MCP smoke test with a fake Pi first?

## GitHub repository broker (ADR-0033, Proposed)

`services.inner-loop.githubBroker` is default-off. When enabled it creates a dedicated
broker user/group, state directory, request socket, and (in gateway-publication mode) an
operator socket under `/run/inner-loop-github-broker`. The API user is added to the
broker group for socket access; `operatorUser` defaults to `root`.

The broker has two explicit modes:

- `mode = "gateway-publication"` (default): all GitHub reads and typed write,
  merge, and update operations are delegated to the external credential gateway configured with
  `gatewayUrl`, the mTLS CA/client certificate/client key runtime files, and
  `gatewayPublicationRepositoryIds`. No GitHub App private key or token minting
  lives in inner-loop; gateway repository/action/branch/workflow policy remains
  the final enforcement point. Merge/update operations and manual publication
  still require operator approval; explicit `publication.mode =
  "create_draft_pr"` Tasks advance only their persisted automatic publication.
- `mode = "public-read-only"`: requires no gateway settings or operator socket. It
  resolves and checks out public GitHub repositories anonymously as read-only
  bindings; private, missing, renamed, or visibility-changed repositories fail
  closed. Publication is always disabled and anonymous API rate limits apply per
  source IP. Read-only means no GitHub publication or repository writes; the local
  runner still executes repository contents with host authentication, so use it
  only with trusted repositories.

Prompt-only tasks work with `githubBroker.enable = false` and do not require any
GitHub configuration. Switching a deployment from `gateway-publication` to `public-read-only` does not
turn existing editable bindings or pending publications into read-only writes:
editable bindings fail revalidation and publication is rejected.

`public-read-only` has no GitHub credentials. `gateway-publication` holds
only a broker-scoped mTLS client credential for the external gateway; GitHub
App credentials and token minting remain outside inner-loop in the gateway
deployment. Both modes share the current host trust domain unless the gateway
is separately hosted; ADR-0034 (Proposed) defines the middleware-first,
split-ready gateway contract for later relocation to an independent trust
domain. ADR-0033 and ADR-0034 remain Proposed, but runtime write behavior is
default-off and enabled only by explicit `githubBroker.enable = true`,
`mode = "gateway-publication"`, gateway action policy, and operator approval
(or an explicit Task `publication.mode = "create_draft_pr"` intent).

## External GitHub credential gateway consumer (ADR-0034)

`services.inner-loop.githubGateway` enables the consumer side of the external
credential gateway contract. The concrete middleware/adapter implementation is
not owned by this repository; infrastructure deploys it and exposes a
configurable HTTPS base URL. The API authenticates to it with a workload-identity mTLS
client certificate and calls only the typed read-only resolve operation; fresh
Git clone uses the gateway's read-only smart-HTTP URL. The current consumer does
not refresh existing workspaces through the gateway; fresh clone is used at
task creation. While a task is active, the API lease loop periodically
revalidates its repository binding through the gateway and cancels the task on
identity or authorization failure (interval `INNER_LOOP_GITHUB_LEASE_SECONDS`,
default 60); terminal-task resume/message/workspace paths are local and reuse
the existing workspace without revalidating GitHub. Credentials are never
returned to the API or workspaces.

```nix
services.inner-loop.githubGateway = {
  enable = true;
  url = "https://127.0.0.1:18443";
  caFile = "/run/github-credential-gateway-certs/ca.crt";
  clientCertificateFile = "/run/github-credential-gateway-certs/client.crt";
  clientKeyFile = "/run/github-credential-gateway-certs/client.key";
};
```

The corresponding runtime environment variables are
`INNER_LOOP_GITHUB_GATEWAY_URL`,
`INNER_LOOP_GITHUB_GATEWAY_CA_FILE`,
`INNER_LOOP_GITHUB_GATEWAY_CLIENT_CERT_FILE`,
`INNER_LOOP_GITHUB_GATEWAY_CLIENT_KEY_FILE`, optional
`INNER_LOOP_GITHUB_GATEWAY_CURL` / `INNER_LOOP_GITHUB_GATEWAY_GIT`, and are
mutually exclusive with `INNER_LOOP_GITHUB_REQUEST_SOCKET` (the local broker).
Partial or invalid gateway settings fail startup; no legacy broker or direct
GitHub fallback is attempted. In gateway mode the local broker service,
operator socket, and broker publication workers are not configured.

Canonical GitHub repository URLs are resolved as read-only bindings and cloned
through the gateway with isolated Git configuration (no system/global config,
no credential helper, no redirects, HTTPS only, and no inherited SSL/proxy
configuration). The gateway policy pins both resolve and Git paths to immutable
repository IDs, so a renamed or replaced repository in the same path fails
closed rather than checking out a different repository. Active-task revalidation calls the
gateway and fails closed on identity changes; a legacy editable binding from
broker mode fails with `repository_identity_changed`, and pending local broker
publications are never resumed by this mode. Publication endpoints return
`503 publication_unavailable`; workspace edits remain rejected with
`409 workspace_read_only`. Gateway outage, denied repositories, and invalid
responses fail closed. Existing `public-read-only` and prompt-only modes are
unchanged when the gateway is not configured.

Gateway mode is a co-located read-only prototype boundary, not isolated
production: the host can still compromise both services, environment-level
egress denial is not implemented, and `git-upload-pack` grants repository-level
read access. The inner-loop service user and local-runner task processes share
the same Unix identity, so a task process can read the workload client key and
use the gateway's allowlisted read-only capability; this is not per-task
workload isolation. A dedicated read-only GitHub App and an independently
hosted gateway are prerequisites for stronger assurance.

### Gateway-backed publication controller (`githubBroker.mode = "gateway-publication"`)

For operator-approved draft PR publication without placing a GitHub App private
key in the broker, `services.inner-loop.githubBroker.mode` also accepts
`"gateway-publication"`. In this mode the broker still owns repository
bindings, immutable snapshot capture, local commit/tree preparation (the parent
commit is fetched through the gateway), publication/approval state, the operator
socket, and reconciliation. It holds only a broker-scoped gateway mTLS client
credential and calls typed gateway publication endpoints; it has no App key and
no local token minting.

```nix
services.inner-loop.githubBroker = {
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

Gateway resolution returns read-only resolution metadata plus an explicit
publication identity for gateway policy repos; the broker intersects that with
`gatewayPublicationRepositoryIds` to create an editable binding with the real
write installation ID. Other repos remain read-only. Snapshot collection accepts workflow changes; manual publications use an
explicit inclusion manifest, while automatic `create_draft_pr` publication
discovers new workspace files. Workflow-change rejection is enforced by the
gateway on the write path. Manual publication approval remains a human operator
CLI action bound to the snapshot digest and publication operation; the explicit
autonomous Task flow below auto-approves only its own persisted automatic
publication. Gateway execution uses immutable snapshot files and
canonical commit metadata after approval, verifies the requested tree/commit,
creates a new `inner-loop/<task-id>/<revision>` branch only if absent, opens a
draft PR, and persists per-publication request digests for idempotent recovery.
Generic Git push routes are not exposed.

Publication execution routes are gated by explicit per-repository gateway
`actions` (`read`, `create_draft_pr`, `merge_pull_request`,
`update_pull_request_head`). The infrastructure prototype also uses the reduced
policy label `gateway-enforced-create-only` and can restrict a repository
without GitHub rulesets to create-only draft PRs: base ref must equal the
default branch, the destination branch namespace is fixed, branch
updates/force-push/deletion are rejected, and only draft PRs are created. When
`merge_pull_request` or `update_pull_request_head` is enabled for a repository,
those actions additionally require their configured merge policy (base refs and
required checks) or update policy (allowed head branches), plus the necessary
GitHub App permissions. Merge is default-off and the current deployment has not
exercised a live merge. A reduced policy without rulesets is not a substitute
for ADR-0033 acceptance on protected repositories. Existing `githubGateway`
(API-direct read-only) and `githubBroker.mode = "gateway-publication"` /
`"public-read-only"` modes remain separate; broker and API-direct gateway
settings are mutually exclusive.

### Task/control-plane boundary after refactor

Task status, logs, sessions, workspace reads/edits, and resume/cancel no
longer call GitHub to revalidate PR head/base freshness; they are local reads
and lifecycle operations. Repository authorization is checked at Task
resolution/checkout and by gateway/broker policy at write execution. PR/head
metadata in the Task binding is retained only as checkout provenance/target
reference for existing PR workflows, not as live GitHub policy state. Workflow
path prohibition is enforced by the gateway on every write path (publication
parent tree, PR update delta/existing PR files, merge PR files), and the
duplicate inner-loop snapshot workflow rejection was removed. Gateway
resolution validates an explicit actions capability list (`read`,
`create_draft_pr`, `merge_pull_request`, `update_pull_request_head`) instead of
driving control flow from a hardcoded policy-mode string; bounded publication
metadata (`app_id`, `installation_id`, `policy_mode`) remains non-authoritative
metadata. The API automatic
publication loop delegates progression to a single broker
`advance_automatic_publication` request instead of interpreting gateway
publication states itself.

### Autonomous Task-requested draft PR publication

For a broker-backed editable repository (explicitly enabled by gateway
publication policy), `start_task` may include
`publication = { mode = "create_draft_pr" }`. The intent is persisted in the
Task repository binding; admission rejects missing repository, `pull_request`,
non-broker access, or non-editable bindings. After the Task succeeds and no
runner owns the workspace, the API task-publication loop requests an automatic
broker publication. The broker discovers all new workspace files (validated by
the same snapshot path/forbidden/size rules), captures the immutable
snapshot, and lets the normal gateway commit preparation reach
`snapshot_ready`. The loop then auto-approves that exact operation (without
impersonating a human operator UID) and the existing gateway publication worker
executes the draft-PR flow. The task status `publication` field
exposes the latest operation state, PR ID/number, and commit SHA. Failed,
cancelled, or interrupted Tasks are never published automatically; merge and
existing-PR update operations retain their operator-approval requirement.

### Read-only pull request Tasks, CI evidence, and approved merges

With the gateway-backed broker, `POST /v1/tasks` / MCP `start_task` may include
`pull_request` together with `repository`. The broker resolves the repository
and fixed PR identity through `/v1/pull-requests/inspect`, stores a read-only
binding with PR number/ID, base ref/SHA, head repository ID/ref/SHA, checks out
`refs/pull/<n>/head` only after matching the bound head SHA, and returns the
binding in task status. The active-task lease loop revalidates the repository binding identity; the
fixed PR head/base identity is checked by gateway write operations (merge/update)
at verify and execute time, and Task reads do not revalidate live PR head/base.
PR Tasks cannot publish or edit the workspace through the API.

`GET /v1/tasks/{task_id}/pull-request-ci` (MCP `get_pull_request_ci`) asks the
gateway for normalized check runs and legacy commit statuses for the fixed head
SHA. The gateway uses separate read-only installation tokens for `checks:read`
and `statuses:read`; missing permissions, incomplete pagination, malformed
responses, and upstream failures never produce a success state and instead
return explicit `unavailable`/incomplete evidence. The GitHub App must be
granted Checks: Read and Commit statuses: Read for merge verification to
succeed.

`POST /v1/tasks/{task_id}/pull-request-merges` (MCP
`request_pull_request_merge`) is accepted only for a succeeded PR Task. The
broker calls gateway merge verification, which checks the repository action
policy, allowed base ref, open/non-draft same-repository PR, exact bound base/head
identities, current base ref SHA, complete PR file list for workflow-path
immutability, mergeability, and required check runs matched by name and
producing App ID (plus no pending/failing legacy statuses). The broker stores an
`awaiting_approval` merge operation with a canonical payload digest that binds
the operation/task/attempt/revision, repository, PR/head/base identities, merge
method, and gateway policy digest. Human approval is required through the
operator CLI/socket. The operator commands are:

```sh
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock inspect-merge merge-<task-id>-1
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock approve-merge merge-<task-id>-1 <payload-digest>
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock reject-merge merge-<task-id>-1
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock list-merges <task-id>
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock reconcile-merge merge-<task-id>-1

# Existing pull request head update (snapshot -> commit onto existing PR branch)
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock inspect-update update-<task-id>-1
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock approve-update update-<task-id>-1 <payload-digest>
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock reject-update update-<task-id>-1
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock list-updates <task-id>
inner-loop-github-operator --socket /run/inner-loop-github-broker/operator.sock reconcile-update update-<task-id>-1
```

After approval an asynchronous broker worker claims the operation, calls the
gateway execute endpoint, and persists `merged` with the merge commit SHA or a
fail-closed error. The gateway persists operation intent/idempotency state,
revalidates all preconditions immediately before mutation (including a fresh PR
and base-ref check), binds the approved policy digest, rejects replayed/conflicting
requests, and calls GitHub's merge API with the expected head SHA. Any lost or
ambiguous upstream outcome is recorded as `outcome_unknown` and is never blindly
retried; new merge operations for that PR are blocked until the operator runs
`reconcile-merge`, which records the authoritative open/merged/closed PR state
without attributing an external merge to the approved operation. Interrupted
executing records are marked `outcome_unknown` on broker startup. GitHub's REST merge API does not make base movement or CI status changes
atomic with the merge; without GitHub rulesets this residual TOCTOU risk remains
documented, and merge support stays default-off (`merge_pull_request` action +
non-empty required-check policy in the gateway allowlist).

### Existing pull request head updates

For a Task bound to an existing pull request, MCP `request_pull_request_update`
(or `POST /v1/tasks/{id}/pull-request-updates`) durably creates an operation in
`preparing` state and returns immediately (idempotently returning an existing
active operation if the request is retried). A broker background preparation
worker then captures a snapshot of existing file modifications/deletions,
computes the expected tree SHA, and asks the gateway
`POST /v1/pull-requests/update-head/verify (gateway-owned preparation validation; the broker calls it asynchronously and does not bind its policy digest)` to validate the configured
`update_pull_request_head` action, allowed bot branch patterns (for example
`renovate/*`, `update/main/*`, `dependabot/*`), exact PR/head/base identity,
the expected old head SHA, current tree/parent identity, and that existing PR
files and the proposed delta do not touch `.github/workflows/**`. On success
the operation atomically becomes `awaiting_approval` with a payload digest bound
to the task/attempt/revision, repository and PR number, expected old head SHA,
snapshot digest, expected tree SHA, canonical delta digest, and commit message;
preparation errors become `preparation_failed` with a bounded error code and a
new revision can be requested. `preparing` operations are never approvable, and
interrupted preparation resumes after broker restart. Poll
`get_pull_request_update_status` instead of waiting on the request call. Human approval is required via the operator CLI (`inspect-update`,
`list-updates`, `approve-update`, `reject-update`, `reconcile-update`).

After approval the broker worker atomically claims the operation and calls
`POST /v1/pull-requests/update-head/execute`. The gateway independently
revalidates all preconditions and calls GitHub GraphQL `createCommitOnBranch`
with `expectedHeadOid` so GitHub performs the server-side conditional head
update without a force-push route. It verifies the returned commit's sole
parent equals the expected old head and its tree equals the approved tree SHA.
Ambiguous outcomes become `outcome_unknown` and are not retried automatically;
`reconcile-update` reads the authoritative PR head/commit and records whether
the approved commit was applied, not applied, or conflicts. Executable/mode
changes, new untracked files, force pushes, default-branch pushes, and workflow
changes are rejected. Existing PR private data/branch targets remain limited to
allowlisted immutable repository IDs.

## Database upgrade and rollback

Broker metadata migrations are forward-only (schema v3 in the API metadata DB and
broker schema v10). Before upgrading, stop the services and take a consistent
backup of `${INNER_LOOP_DATABASE}` (or the configured broker database) and its
journal directory. To roll back, stop the new binary, restore the pre-upgrade
backup and journal over the upgraded files, and then start the previous binary;
the restored database is compatible with the previous schema. Task metadata
created or modified after the upgrade is not present in the restored backup, so
export or preserve any needed post-upgrade task records before restoring; do not
start the previous binary against an upgraded schema without restoring first.
