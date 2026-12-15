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
broker user/group, state directory, request socket, and (in GitHub App mode) an
operator socket under `/run/inner-loop-github-broker`. The API user is added to the
broker group for socket access; `operatorUser` defaults to `root`.

The broker has two explicit modes:

- `mode = "github-app"` (default): requires `appId`, a non-empty
  `allowedInstallations`, and exactly one of `privateKeyFile` or
  `privateKeyEncryptedFile`. The App private key is delivered only to the broker
  service via `LoadCredential` or `LoadCredentialEncrypted` from a root-owned source
  outside the Nix store. Selected repositories are editable; unselected public
  repositories are anonymous read-only; publication remains disabled until ADR-0033
  and the real GitHub ruleset/push/PR acceptance tests are accepted.
- `mode = "public-read-only"`: requires no GitHub App registration, App ID,
  installation, private key, or operator socket. It resolves and checks out public
  GitHub repositories anonymously through the existing canonical
  `start_task.repository` field as read-only bindings; private, missing, renamed, or
  visibility-changed repositories fail closed. Publication is always disabled, the
  operator socket and App credentials are not created, workers are not started, and
  anonymous GitHub API rate limits apply per source IP. Read-only means no GitHub
  publication or repository writes; the local runner still executes repository
  contents with host authentication, so use it only with trusted repositories.

```nix
services.inner-loop.githubBroker = {
  enable = true;
  mode = "public-read-only";
};
```

Prompt-only tasks work with `githubBroker.enable = false` and do not require any
GitHub configuration. Switching a deployment from `github-app` to
`public-read-only` does not turn existing editable bindings or pending publications
into read-only writes: editable bindings fail revalidation and publication is
rejected.

The host-local broker is a trusted-local/development arrangement: its key and
tokens run on the same host as task execution. ADR-0034 (Proposed) reconsiders
GitHub credential custody and proposes a middleware-first, split-ready
credential-aware egress gateway contract. It permits a co-located gateway
prototype on the current host and later relocation to an independent trust
domain when infrastructure is available; independent proxy hardware is not
required now. Publication remains disabled until an accepted boundary is
implemented.

## External GitHub credential gateway consumer (ADR-0034)

`services.inner-loop.githubGateway` enables the consumer side of the external
credential gateway contract. The concrete middleware/adapter implementation is
not owned by this repository; infrastructure deploys it and exposes a
configurable HTTPS base URL. The API authenticates to it with a workload-identity mTLS
client certificate and calls only the typed read-only resolve operation; fresh
Git clone uses the gateway's read-only smart-HTTP URL. The current consumer does
not refresh existing workspaces through the gateway; resume and retry reuse the
existing workspace after gateway revalidation. Credentials are never returned
to the API or workspaces.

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
GitHub fallback is attempted. In gateway mode the local broker service, App
private key, operator socket, and publication workers are not configured.

Canonical GitHub repository URLs are resolved as read-only bindings and cloned
through the gateway with isolated Git configuration (no system/global config,
no credential helper, no redirects, HTTPS only, and no inherited SSL/proxy
configuration). The gateway policy pins both resolve and Git paths to immutable
repository IDs, so a renamed or replaced repository in the same path fails
closed rather than checking out a different repository. Revalidation calls the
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
