# ADR-0034: Credential-aware GitHub egress and independent trust domains

- Status: **Proposed**
- Date: 2026-12-15
- Source: User request to reconsider GitHub authentication using the Ubie cloud-agent egress proxy design
- Deciders: User (on acceptance)

> This ADR reconsiders the credential custody and egress boundary in this
> repository. It does not change ADR-0033's status or make this ADR an Accepted
> decision. Both ADRs remain Proposed; runtime GitHub access is default-off and
> requires explicit broker/gateway configuration. The current stop point is a
> **split-ready, middleware-first design**; the design does not require an
> independent trust-domain deployment as its starting point, and no current
> service authentication is changed by this ADR alone.
>
> Implementation status (current): the home-agents legacy local GitHub App
> broker mode was removed. The external gateway and its co-located Nginx/adapter
> prototype are implemented in the infrastructure repository, and home-agents
> consumes them through the read-only `githubGateway` consumer and the
> default-off broker `gateway-publication` mode. See the implementation status
> section below for action-policy and prototype boundaries.

## Context

The referenced cloud-agent design keeps all credentials outside the execution
sandbox. Sandboxes contain only placeholders; all egress traverses a proxy that
attaches credentials only to allowlisted destinations, paths, and operations
(for example, restricting GitHub writes to a permitted organization). The goal
is not merely central storage: the execution environment may request an
operation, but must not possess credentials that authorize arbitrary
operations.

The current deployment does not meet that boundary:

- Execution environments and credential-bearing services share a trust
  domain. Credential brokers hold GitHub App private keys and mint installation
  tokens; an escape from an execution environment to that domain can reach
  those keys and tokens.
- Several services manage GitHub credentials independently, with App private
  keys and installation tokens delivered through multiple service credential
  paths and process environments. Some paths inject tokens into sandbox
  environments, where prompt-injected code can read and exfiltrate them; that
  deployment documents this as an accepted residual risk.
- ADR-0004 originally delegated GitHub credential delivery to an egress proxy,
  while ADR-0033 amended delivery to a host-local broker. ADR-0008 (task egress
  isolation) remains Proposed and no enforceable sandbox egress boundary is
  deployed.
- Multiple services need GitHub read access, and home-agents separately needs
  operator-approved publication. Copying App keys or token-minter code into
  each service does not scale and expands the credential blast radius.
- Deployment in a separate trust domain may not be immediately possible, but
  the design must allow a future move to an independent proxy without
  redesigning consumers or changing their protocol.

## Confirmed constraints

- Credentials must not be placed in untrusted execution environments, task
  workspaces, logs, or absolute paths readable by those environments.
- The trusted control plane makes application-level policy decisions; the
  credential domain supplies upstream authority only for a specific permitted
  operation.
- Home-agents publication remains default-off while ADR-0033 is Proposed. Manual
  publication, merge, and existing-PR updates are human-approved and single-use;
  the explicit Task `publication.mode = "create_draft_pr"` flow auto-approves
  only its own persisted automatic publication. No automatic merge is added.
- The existing App permissions and installation-selection constraints remain
  least-privilege boundaries; centralizing custody must not merge materially
  different privileges into one omnipotent App.
- A separate UID, container, or network namespace within the same trust domain
  improves defense in depth but does not protect against compromise of that
  domain. Only a separate trust domain (host, VM, or external service with
  independently managed secrets and networking) can claim that boundary.
- The design must be able to start at a split-ready contract without requiring a
  separate trust domain immediately. A co-located gateway deployment may be an
  intermediate implementation step, but must not be described as isolated
  production.
- Prefer an existing gateway/middleware for authentication, routing, streaming,
  observability, and policy enforcement; implement only the small GitHub-specific
  adapter behind its extension interface.

## Proposal

### 1. Target decomposition: middleware plus GitHub credential adapter

Use an off-the-shelf proxy/middleware as the gateway facade and a small
GitHub-specific adapter for App JWT signing, installation-token lifecycle, and
repository/operation policy. Do not build a proprietary HTTP proxy.

Preferred candidate pending validation against the requirements below:
standalone **Envoy Proxy** with `ext_authz` (gRPC), without requiring Envoy
Gateway or Kubernetes initially.

```text
Execution domain
  home-agents / Temporal agents / CI / other services
                 │
                 │ HTTPS + workload identity
                 ▼
┌── Credential gateway deployment unit ──────────┐
│ Envoy Proxy                                   │
│   TLS / authentication / routing / streaming  │
│   rate limiting / access logging              │
│                │                              │
│                │ ext_authz (gRPC)             │
│                ▼                              │
│ GitHub credential adapter                     │
│   authorization / repository policy           │
│   App JWT / installation token lifecycle      │
│   upstream Authorization header generation    │
└──────────────────────┬────────────────────────┘
                       │ HTTPS
                       ▼
                    GitHub
```

- Envoy and the adapter form one moveable deployment unit. It can run on the
  current NixOS host at first and later move to an independent host/VM without
  changing consumer protocol.
- Envoy handles TLS, workload authentication, routing, streaming, rate limits,
  access logging, stripping client-supplied auth headers, and upstream header
  injection/ext_authz header mutation.
- For initial read-only REST/Git operations, `ext_authz` is sufficient; avoid
  body-processing `ext_proc` or custom WASM plugins unless a concrete
  requirement needs them. Do not assume `ext_authz` validates arbitrary
  streaming bodies: operations requiring body-level authorization need complete
  bounded validation or a dedicated adapter.
- Envoy, the adapter, the gRPC channel between them, and their administrative
  interfaces are inside the credential trust boundary. `ext_authz` header
  mutation returns upstream credentials to Envoy, so their transport must be
  authenticated or private, administration endpoints must be restricted, and
  credentials must be redacted from access logs, traces, and diagnostics.
- The existing Haskell broker's signing/token-minting logic is a candidate to
  reuse in the adapter after dependency extraction; it is not the proxy layer.
- A separate fixed-upstream **Cloudflare Worker** is an alternative candidate if
  external hosting is preferred because it does not require a separate local
  gateway deployment. Do not add GitHub App keys to the existing arbitrary-destination forward
  proxy: arbitrary forwarding and credential injection are different trust
  boundaries. A Worker must be a dedicated fixed-upstream gateway; free-plan
  CPU/streaming limits and Git smart HTTP behavior require measurement before
  adoption.

### Repository ownership and delegation boundary

This repository specifies the consumer-side contract for delegating
credential-bearing GitHub operations to an infrastructure-managed gateway. It
does not own the concrete proxy implementation.

- `usabarashi/home-agents` owns the delegation contract, consumer-side client
  integration, application-level approval and publication state, and consumer
  contract tests using a fake gateway.

Prefer existing middleware and supported extensions over a custom proxy.
Envoy with external authorization is a candidate, not a required
implementation. Envoy provides proxy mechanics, but it does not by itself mint
GitHub App installation tokens or validate GitHub repository/operation
semantics; any necessary GitHub-specific credential integration (for example a
small `ext_authz` adapter or an existing compatible service) belongs to the
infrastructure side of the boundary.

The gateway must not return GitHub credentials to consumers. The consumer
contract must preserve operation-level authorization, exact request binding,
and fail-closed behavior. Application-level approval does not replace
independently enforced gateway authorization. Repository separation alone does
not establish a security boundary; the migration and isolated-production
requirements below remain applicable regardless of implementation ownership.

This ADR does not require implementing or deploying the gateway. The current
stopping point remains `split-ready-design`.

### 2. Shared infrastructure, separate GitHub authority

Authenticate trusted callers to the gateway with workload identity (mTLS or an
equivalent verifiable mechanism), then bind each request to an
orchestrator-provisioned session policy:

```text
authenticated workload + session
  -> provider / installation
  -> permitted repository IDs
  -> permitted operations and constraints
  -> minimum upstream permissions
```

Never trust caller-supplied identity headers or placeholders as
authorization. Placeholders are compatibility plumbing for Git/HTTP clients,
not credentials. Bind sandbox traffic to its session policy through trusted
network placement or an identity-enforcing relay.

Commonize gateway infrastructure, not GitHub authority:

| Shared gateway infrastructure | GitHub-specific adapter |
| --- | --- |
| TLS / workload authentication | App JWT signing |
| routing / rate limiting | installation-token issuance/refresh |
| audit / observability | repository/operation semantic validation |
| policy-application interface | REST / Git permission constraints |
| deployment / configuration | App, installation, and permission selection |

Keep separate GitHub App identities for materially different privileges
(read-only, home-agents publication, runner administration). Centralizing key
custody must not collapse those levels into one omnipotent App. App-level
permissions and installation repository selection are the upper bound even
when a minted token is further scoped: token scoping cannot limit the blast
radius of a compromised App private key below that App's configured
permissions. A deployment unit holding multiple App keys aggregates their
permissions under compromise; where independent compromise resistance is
required, credentials must be separated into distinct credential domains.
The gateway owns keys, JWT signing, token issuance/caching with early expiry,
rotation, revocation, and audit; it exposes no endpoint that returns an
installation token to callers. Cache entries must be scoped by App identity,
installation, repository set, and effective permissions, and must never widen
privilege through reuse across callers or sessions. Rotation/revocation must
invalidate or stop serving affected cached tokens.

### 3. Fixed consumer contract now (future host-move boundary)

Settle the interface now so a later host move is configuration-only for
services that have migrated:

- **Endpoint**: configurable HTTPS base URL. Do not make localhost, a Unix
  socket, or a shared filesystem a mandatory consumer contract.
- **Identity/policy**: authenticated workload/session identity tied to
  repository/operation permissions provisioned by trusted orchestration.
- **Request binding**: authorization must apply to the exact upstream request.
  Routing, path normalization, header mutation, and subsequent gateway filters
  must not change the destination or operation after authorization; reject
  ambiguous requests, fail closed on authorization errors, and prohibit
  post-authorization route changes.
- **REST**: fixed GitHub API upstream plus an explicit operation allowlist;
  validate canonical repository identities, methods, paths, and
  security-relevant fields; no arbitrary upstream selection or redirects.
- **GraphQL**: initially deny; later only reviewed persisted operations with
  validated variables. Operation names alone are not authorization.
- **Git**: configurable Git remote base URL; read-only smart HTTP adapter
  allowing only expected discovery and `git-upload-pack` for authorized
  repositories. Deny `git-receive-pack` to untrusted workloads. Branch/ref
  restrictions cannot be enforced reliably from URL matching because ref
  updates are in the Git protocol body; do not expose general push access.
  `git-upload-pack` authorization is a repository-level read capability:
  workloads requiring branch/ref/path/snapshot-level confidentiality must not
  be granted this capability and must use a separately restricted retrieval or
  snapshot mechanism instead.
- **Publication**: dedicated typed publication operations from the trusted
  controller; PR creation and push are not generic sandbox Git/API access.
- **Credential secrecy**: App private keys, JWTs, and installation tokens are
  never returned to callers and never appear in responses, logs, or error
  bodies. Strip client-supplied authorization before forwarding.
- **Failure**: deny on missing policy, unknown identity, expired session,
  ambiguous authorization, gateway outage, or upstream error; no automatic
  direct GitHub connection or local token minting fallback.
- **Compatibility**: preserve existing `public-read-only` and prompt-only usage
  when the gateway is not configured.

Treat LFS, submodules, archives, release assets, and redirects as separate
explicit capabilities, not implicit side effects of repository read access.
The gateway placement can move by configuration only **after consumers have
migrated to this contract**; do not claim current local broker/token injection
is already moveable.

### 4. Preserve home-agents publication semantics

Keep three responsibilities distinct:

- **Publication controller** — decides whether an immutable change is
  approved, owns snapshot/approval/commit/publication state, and performs
  read-only reconciliation.
- **Credential gateway** — supplies GitHub authority only for the exact
  approved publication operations/parameters.
- **Sandbox** — produces untrusted proposed changes only.

If execution-host compromise is in scope, approval authority cannot ultimately
reside only on that compromised host. Move the publication controller or
independently verify authenticated approval evidence in the trusted domain.
Approval must bind a unique publication/operation ID, repository ID, expected
base SHA, destination ref, immutable content/commit identity, policy version,
and expiry. A valid signature or expiry alone does not prevent replay or
duplicate execution: the trusted domain must enforce single consumption per
unique publication ID and reject replayed approvals. When a network failure or
other ambiguous outcome leaves upstream state unknown, reconcile the exact
upstream state before any retry rather than re-executing blindly. Publication
stays default-off; the co-located prototype implements the boundary behind
explicit configuration and gateway policy, while acceptance and independent
trust-domain assurance remain pending.

#### Authorization boundary and trust assumptions for write expansion

The gateway is the final enforcement point for GitHub authority. The broker and
task-side components may decide whether an operation should be requested, but
the gateway independently authorizes the concrete repository, ref, object, and
operation against its configured policy. A consumer's own allowlist, naming
convention, or local approval record is not the security boundary.

Keep two classes of checks separate:

- **Operation invariants owned by home-agents**: immutable snapshot, path
  normalization, content identity, commit/tree construction, approval state,
  and reconciliation. For example, a draft-PR creation operation still requests
  a draft PR.
- **Permission and policy decisions owned by the gateway**: repository/ref/action
  allowlists, whether a branch may be created or updated, whether a PR may be
  merged, whether workflow paths may change, and what CI/mergeability evidence
  is required. Duplicated home-agents permission checks (for example rejecting
  `.github/workflows/**` solely as an authorization rule, or hardcoding
  `gateway-enforced-create-only` and one branch namespace as the only possible
  operation) must be removed only after the gateway enforces the equivalent rule
  across every write path. Relying only on GitHub App permissions is
  insufficient when a path or operation can be reached through another route.

Consequently, the Task, API, and broker are not allowed to carry
parallel GitHub authorization logic. They may retain only client-owned state:
the immutable Task snapshot and its digest, local checkout provenance, the
target repository/PR number, the expected old head SHA, the operation intent,
and operator approval state. They must not independently decide whether a
PR branch, workflow path, file mode, CI check, base SHA, head SHA, or merge
method is acceptable by re-fetching GitHub state outside the gateway. For
existing-PR head updates the broker prepares the snapshot and expected tree
locally and uses the gateway only for authoritative preparation
validation; the gateway resolves the PR identity, head/base refs, branch
policy, workflow paths, modes, and current head. Approval binds a canonical
delta digest, execution rejects a recomputed delta mismatch before any
mutation, and the gateway rejects mode changes against the parent Git tree
rather than trusting client-side mode checks. Client approval digests bind the local snapshot, expected tree,
commit message, repository/PR number, and expected old head, not
gateway-resolved GitHub metadata or policy digests. Mode changes are rejected
by the gateway, not by the client preparing the delta. The gateway still
revalidates all policy at execute time, so configuration changes between
approval and execution are evaluated against the current gateway policy.
Merge approval retains the operator-visible immutable PR/head/base/method
target as approval identity, not as permission enforcement; the gateway
independently resolves and revalidates PR state, CI, files, workflow paths,
and mergeability before merging.

The current co-located prototype treats the broker as a trusted approval
requester: mTLS authenticates the broker workload, and the broker's operator
socket records human approval. mTLS does not prove human approval, and a
compromised broker can request any operation the gateway policy permits. If
resistance to broker compromise is required, approval authority must be
independent of the broker (for example an operator-signed, digest-bound
approval verified by the gateway), with single-use and replay enforcement in
that trusted domain. Do not introduce a general capability platform or
signed-request system unless that threat model is required.

Write policy is configured per action and repository scope rather than
hardcoded as one publication mode; an arbitrary GitHub API proxy and a custom
policy language are not required. Merge authorization must be revalidated by
the gateway at execution time: it must fetch PR state, mergeability, and
required check results from GitHub for the approved head SHA rather than trust
broker observations, and bind approval to immutable repository ID, PR number,
head repository ID, head SHA, base ref and base SHA, operation, and merge
method. Unknown, incomplete, failed, or stale checks and base movement deny the
operation. GitHub's merge API with an expected head SHA does not make base
changes or CI status changes atomic; without repository rulesets that residual
TOCTOU risk must be documented and treated as requiring re-evaluation and
reapproval on base change. Workflow-change prohibition must be enforced by the
gateway over actual changed paths/content on every write path before the
home-agents snapshot duplicate is removed.

### 5. Assurance levels and stop point

| Level | State | Guarantee |
| --- | --- | --- |
| `current-local` | Current deployment | Per-service credential management; not isolated production |
| `split-ready-design` | **This stop point** | Future split contracts and responsibilities defined; runtime guarantees unchanged |
| `co-located-gateway` | Co-located deployment in a shared trust domain | Credential aggregation and reduced direct sandbox token distribution; not resistant to shared trust-domain compromise |
| `isolated-production` | Future independent deployment | Independently managed secrets/authorization and verified default-deny execution egress |

Independent deployment reduces direct reusable-key exposure; a compromised
execution host can still abuse operations permitted to its live sessions and
exfiltrate via permitted destinations. Do not describe `current-local` or
`co-located-gateway` as Ubie-style isolated production.

Independent placement alone does not make policy authority secure if
orchestration credentials or session-policy issuance remain on the execution
host. `isolated-production` additionally requires independently issued bounded
session/workload capabilities, revocation, independently hosted policy
issuance, and externally enforced default-deny execution egress. These
prerequisites apply to read-only access as well as publication.

A consumer is not considered migrated or isolated until its legacy local App
key copies, token-mining paths/timers/files, and sandbox token injection are
retired, old keys/credentials are rotated or revoked as appropriate, and the
new gateway path is verified from the actual execution environment.

Isolation is assessed across the execution-host compromise domain, not solely
per consumer. `isolated-production` requires that no remaining workload,
credential, or administrative capability accessible from that domain can
bypass the gateway policy for protected resources. Unrelated workloads may
remain unmigrated only where their privileges cannot undermine that policy.

#### Interim co-located operation

A co-located deployment at the `co-located-gateway` level is acceptable only as
an explicit, scope-limited intermediate risk acceptance, not as
`isolated-production` or as a guarantee against shared trust-domain compromise.
Until the migration criteria above are met:

- Limit write-capable App installation and gateway publication policy to the
  specifically intended repository or repositories; keep unrelated repositories
  on read-only credentials. Do not add repositories to a write-capable
  installation merely for convenience.
- Keep manual publication, merge, and existing-PR updates default-off,
  human-approved through the dedicated operator boundary, single-use, and scoped
  to the approved object; do not add automatic merge or admin/ruleset bypass.
  AI/tasks cannot self-approve. The explicit Task
  `publication.mode = "create_draft_pr"` flow is the only exception: it
  auto-approves only its own persisted automatic publication subject to gateway
  policy.
- Give the workspace only read-only repository access through the gateway and
  never give GitHub credentials to the task. Keep the gateway client key
  accessible only to the broker service user.
- Treat the local runner as a trusted-local-workspace exception. Do not run
  untrusted public-repository code on it, and apply the strongest available
  OS/container/network restrictions until per-task isolation and default-deny
  execution egress exist. Lack of those restrictions remains an explicit risk,
  especially for effects outside GitHub.
- Record the reduced assurance and migration plan, monitor/audit writes, and
  re-evaluate or stop write expansion if a host compromise or policy bypass is
  suspected. Expansion to merge or existing-PR updates still requires the
  gateway policy, independent execution-time validation, ADR revision, and
  negative tests described in ADR-0033 §4.1.

### Implementation status (co-located gateway prototype)

Driven by a later explicit user request, the first co-located prototype is
implemented in the infrastructure repository: Nginx terminates mTLS with an
exact client subject CN workload identity, and a small reverse-proxy GitHub
adapter resolves allowlisted repositories and proxies read-only Git smart HTTP
while holding the GitHub App key and cached installation tokens. Nginx was
selected for this host because it is existing host middleware with an available
cached package; Envoy remains the ADR candidate, but its pinned nixpkgs source
dependency failed to build in the current remote-build environment. A later
step added `githubBroker.mode = "gateway-publication"`: the broker keeps
bindings, immutable snapshot capture, local commit preparation, operator
approval, publication state, and reconciliation, but holds only a broker-only
gateway mTLS key and delegates typed GitHub write operations (draft-PR
creation, merge, and existing-PR updates) to the gateway. The gateway mints write tokens only inside that typed path and persists
publication request digests/idempotency state; no generic push route exists.
Legacy `public-read-only`, prompt-only, and API-direct `githubGateway` modes
remain separate.

For the current personal private test repository without GitHub rulesets, the
gateway configuration uses the reduced policy label
`gateway-enforced-create-only` for create-only draft-PR behavior (new branch
under the task namespace, base ref default branch, draft PR only, no branch
update/force-push/delete), while explicit per-repository `actions` can also
enable merge and existing-PR updates under their configured policies. This is
not equivalent to ruleset-backed publication and does not satisfy the ADR-0033
acceptance bar. Permission and workflow policy enforcement now live in the
gateway across publication creation, existing-PR update, and merge routes;
home-agents snapshot workflow rejection was removed. This remains a prototype
pending negative tests, real-environment verification, and acceptance.

The boundary was tightened so Task status/log/session/workspace-edit/resume
paths no longer perform live GitHub PR/head revalidation; they are local
lifecycle reads. Checkout provenance/target metadata remains attached to the
Task, while GitHub policy/state validation is owned by the gateway/broker at
operation execution. Workflow-path rejection was removed from the home-agents
snapshot implementation after gateway enforcement covered publication create,
existing-PR update, and merge routes; gateway capability actions replace the
literal publication policy-mode check. Automatic publication progression is
delegated to a single broker advance operation so the API no longer interprets
GitHub publication states.

An explicit Task `publication.mode = "create_draft_pr"` intent can now
automatically drive draft-PR creation after successful Task execution: the API
discovers/persists the immutable snapshot, the broker auto-approves the
prepared publication under the configured gateway repository action policy, and
the gateway remains the final enforcement point for action/workflow/branch
constraints. This delegated write authority is
limited to that explicit create-draft-PR Task flow and explicitly enabled
repository policy; the broker persists the opt-in intent and automatic
publication marker, rejects manual publications from automatic approval, and
enforces task-once publication with attempt matching and exposed `attempt_id`;
merge and existing-PR update approval semantics remain unchanged.

A later prototype step added read-only pull request Tasks bound to a fixed PR
identity and head SHA (`refs/pull/<n>/head` checkout after SHA verification),
typed CI evidence via separate repository-scoped checks/statuses read tokens,
explicit per-repository action policy with required merge checks, workflow-path
immutability enforced from the parent Git tree and complete PR file list, and an
operator-approved merge operation with gateway verify/execute, persisted
idempotency/outcome-unknown state with explicit operator reconciliation, and
fail-closed permission/CI/base/head/workflow checks.
Merge remains default-off per repository policy and is denied when the App lacks
Checks: Read / Commit statuses: Read permissions or evidence is incomplete; the
current deployment has not exercised a live merge. The home-agents snapshot
workflow rejection was removed from the Task snapshot layer and file-mode
rejection was removed from the broker update preparation layer so the gateway
is the single enforcement point. A further step adds
operator-approved existing-PR head updates through GitHub GraphQL
`createCommitOnBranch` with `expectedHeadOid`, binding approval to the fixed
repository/PR number, expected old head SHA, snapshot digest, expected tree SHA,
canonical delta digest, and commit message, with explicit outcome-unknown
reconciliation and no force-push or default-branch route. The gateway resolves
current PR head/base identity and policy at execution.

This prototype intentionally uses the adapter-as-reverse-proxy variant rather
than the preferred `ext_authz` gRPC candidate, so installation tokens never
traverse back through the middleware front. It is `co-located-gateway`, not
`isolated-production`: the gateway App key is write-capable for the prototype,
certificates are runtime-generated, host compromise is not resisted, and
network-enforced execution egress is not implemented. The gateway client key is
readable only by the broker service user, not the API/local-runner user;
local-runner task processes still run as the API user and can ask the broker for
permitted operations, so this is not per-task isolation. Publication remains
limited to explicitly configured repositories and ADR-0033/0034 remain
Proposed. The infrastructure implementation is deployed configuration only
after the normal commit/build/deploy flow; this status note does not claim live
activation or isolated assurance.

### 6. Deferred work (remaining stages)

- Envoy configuration, NixOS module, and gRPC `ext_authz` adapter implementation
- Cloudflare Worker measurement/comparison
- mTLS/SPIFFE or other workload-identity infrastructure selection
- Vault/OpenBao architecture or deployment (potential future key backend; not a
  gateway by itself)
- Consumer migrations, local key retirement, network/firewall changes
- Generic Git push gateway route (the prototype exposes typed GraphQL
  `createCommitOnBranch` update and merge operations behind action policy, not
  a general push route)
- Changes to other services' GitHub authentication/publication deployment

Future implementation stages:

1. **Inventory and policy definition** — document every GitHub App, key copy,
   token file, consumer, and required operation; define policy schema and
   negative-test matrix.
2. **Co-located gateway prototype** — Envoy/Nginx + GitHub adapter in a
   co-located deployment (or dedicated Cloudflare Worker evaluation) with
   explicit Git clone/fetch, allowlisted REST operations, and the reduced
   prototype write path described above; labeled prototype/co-located. The
   infrastructure repository now contains the Nginx/adapter prototype and it
   has been smoke-tested; it remains `co-located-gateway`, not
   `isolated-production`.
3. **Independent trust-domain deployment** — move the same deployment unit to an
   independent trust domain without changing the consumer contract.
4. **Default-deny execution egress** — test DNS, IPv6, direct IPs, alternate
   protocols, host networking, and internal service exposure.
5. **Publication migration** — move sensitive approval enforcement and write
   credentials to the trusted domain; enable explicit publication only after
   acceptance and real-environment tests. The co-located prototype now includes
   read-only existing-PR checkout, metadata/CI access, configurable gateway
   action policy, independent execution-time validation for merge and
   existing-PR update, and negative tests; ADR revision/acceptance and
   independent trust-domain deployment remain pending.
6. **Runner administration** — keep runner registration and GitHub Actions job
   credentials isolated from agent read/write identities.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Keep host-local broker and per-service key copies | Simple for one host, but keys are near execution environments, duplicated across services, and do not scale or survive host compromise |
| Central token-vending service returning installation tokens | Centralizes keys, but a compromised caller can still exfiltrate a reusable token and use it outside the gateway; rejected as the primary boundary |
| Legacy arbitrary-destination Cloudflare forward proxy with GitHub key added | Reuses existing worker infrastructure, but conflates arbitrary forwarding with credential injection; rejected; a dedicated fixed-upstream Worker is the only acceptable Worker variant |
| Envoy + custom adapter | Adds small GitHub-specific adapter code, but reuses middleware for TLS/auth/routing/streaming/observability and is portable across hosts; preferred candidate |
| Transparent TLS-intercepting proxy (e.g. mitmproxy) | Can inspect all HTTPS paths, but requires CA distribution and is more complex to operate safely; validation/prototype only |
| Vault/OpenBao alone | Centralizes secrets/token leases, but does not itself provide an egress-injecting gateway; possible backend later |
| One omnipotent GitHub App for all services | Simplifies key management, but collapses read-only, publication, and runner-administration blast radii; rejected |
| Replace ADR-0033 approval with generic gateway permissions | Loses immutable-snapshot, operator-approval, and reconciliation semantics; gateways authorize operations, not human publication approval |

## Consequences

- Multiple services can eventually share middleware infrastructure and policy
  while keeping per-service least-privilege GitHub permissions.
- The design can begin with a co-located prototype and move to an independent
  trust domain later without changing the consumer contract.
- A co-located gateway does not protect against compromise of its shared trust
  domain; it is an intermediate assurance level only.
- Multiple services' GitHub credential logic can be deleted after migration,
  removing injected sandbox tokens and duplicated PEM copies.
- Gateway unavailability denies access; no local fallback credentials remain.
- Audit records cover workload/session, repository ID, operation, policy
  version, decision, and upstream result, not secrets or sensitive bodies.
- Home-agents GitHub writes and publication remain default-off while ADR-0033
  and this ADR are Proposed; the configured co-located gateway prototype
  implements operator-approved publication/merge/update and the explicit
  `create_draft_pr` Task flow.

## Open questions

1. Which middleware candidate is selected after evaluation: Envoy Proxy +
   `ext_authz`, a dedicated fixed-upstream Cloudflare Worker, or another
   existing gateway (Kong/APISIX/Traefik)?
2. Which workload/session identity mechanism is required (mTLS, signed session
   tickets, trusted network placement), and how is it bound to a session
   policy?
3. What is the first read-only scope: REST operations, Git clone/fetch, or
   both? Is GraphQL needed at all?
4. Which independent trust-domain deployment (host, VM, or external service)
   will hold the gateway, and how are its secrets, backups, and network
   administered outside execution?
5. Where does home-agents publication approval authority live if execution-host
   compromise is in scope—controller moved to trusted domain or signed approval
   evidence verified by gateway?
6. How will direct egress from nspawn/CI/agent execution be denied and tested?
7. What migration/revocation procedure retires each local App key copy and
   token cache without breaking CI or drift detection?
8. Are other providers (LLM API keys, Datadog, Cloudflare) migrated behind the
   same gateway framework after GitHub read-only access?

## References

- Ubie cloud-agent architecture article:
  `https://zenn.dev/ubie_dev/articles/45501469c9c044`
- ADR-0004, GitHub token and resource defaults
- ADR-0008, Task egress isolation
- ADR-0011, Repository access boundary
- ADR-0027, Security-first scope decisions
- ADR-0033, GitHub App write broker and publication approval
