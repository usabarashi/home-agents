# ADR-0033: GitHub App write broker and publication approval

- Status: **Proposed**
- Date: 2026-12-15
- Credential-custody reconsideration: [ADR-0034](./0034-credential-aware-egress-and-trust-domains.md)
- Source: User request for a custom GitHub App to control editable repositories and publication
- Deciders: User (on acceptance)

> This ADR proposes one personal GitHub App, a host-side broker, and
> operator-approved publication. It does not accept GitHub writes or make the
> proposal an Accepted decision. ADR-0011's egress principle and ADR-0027's
> prohibitions remain in force unless explicitly enabled behind the default-off
> broker/gateway configuration. Publication stays default-off while this ADR is
> Proposed.
>
> Implementation status (current): the legacy local GitHub App broker mode in
> home-agents has been removed; implemented broker modes are `public-read-only`
> and `gateway-publication` (the external gateway holds GitHub App
> credentials). The configured `gateway-publication` broker implements
> operator-approved publication, read-only PR Tasks/CI evidence,
> operator-approved merge, and existing-PR head updates behind gateway action
> policy; explicit Task `publication.mode = "create_draft_pr"` auto-publishes
> one draft PR subject to gateway policy. Merge is never automatic. These paths
> remain default-off (`githubBroker.enable = false`) and this ADR remains
> Proposed pending acceptance and real-environment verification.

## Context

The current repository allowlist clones public HTTPS URLs on the host without
credentials. Private repositories cannot be cloned, and the HTTP API, MCP
adapter, and web UI have no path to push a task branch, open or update a pull
request, or merge. ADR-0011 separates repository read and write access and
places checkout and credentials outside the agent. ADR-0027 disables automatic
branch push and repository writes; ADR-0004 proposes fine-grained tokens and
delegates credential delivery to an egress proxy that is not implemented.

The user wants a personal, single-user service without manually issued PATs or
fine-grained tokens. One GitHub App should be installed on selected
repositories, and those selected repositories may be edited; other public
repositories are read-only research clones, and unselected private
repositories are not accessible. The user also wants publication of task
changes to GitHub with a separate human approval. The web UI currently edits a
local task workspace only.

The user delegated the remaining security decisions to the advisor and
implementation design. The confirmed personal-use decisions are:

- one GitHub App installed per organization or user with `Only select repositories`;
- no manual PAT or fine-grained token management;
- deployment-wide organization and installation authorization, not per-task or
  per-principal repository ACLs;
- an optional canonical GitHub repository URL on task creation; an omitted URL
  means a repository-independent research task;
- local workspace edits, builds, and tests are allowed even for read-only
  repositories; only GitHub writes and publication are prohibited;
- publication approval is initially an operator CLI or operator socket, with a
  web UI approval surface added later;
- the App private key is delivered only to the broker through systemd
  credentials, preferring `LoadCredentialEncrypted=` when provisioning and
  recovery are verified.

## Confirmed constraints

- Credentials and tokens never enter the task container, runner environment,
  workspace, logs, or audit records. Checkout and GitHub operations happen
  outside the agent.
- The default remains read-only repository access with human-controlled
  merges. No automatic push, automatic merge, or automatic pull-request
  approval is added.
- A task request cannot supply a GitHub token, approval, branch name, base
  branch, commit message, pull-request title, or pull-request body.
- One GitHub App is used. The App is installed with `Only select repositories`;
  `repository_selection = all` is rejected for publication eligibility.
- The App does not receive `Workflows`, `Secrets`, or write-level
  `Administration` permissions. `Contents: Write` is required for branch
  pushes, and `Pull requests: Write` is required for pull-request creation.
- A single App private key can mint tokens for every installation of that App.
  Organization isolation is enforced by matching the requested repository to
  an operator-authorized installation and numeric repository identity, not by
  trusting a submitted URL alone.
- Organization authorization is deployment-wide for this personal service.
  Installing the App on a new organization does not expand authorization until
  an operator adds that installation to the deployment configuration.
- Systemd credentials protect key delivery but do not protect against
  compromise of the broker itself. The broker is a trust boundary and must use
  a dedicated UID, a restricted peer-authenticated socket, `LimitCORE=0`, and
  no untrusted workspace code or Git hooks under the broker UID.
- Revoking an App key does not immediately invalidate already minted
  installation tokens. Incident handling must also stop publication, revoke
  outstanding tokens where possible, invalidate approvals, and suspend the
  installation when necessary.
- ADR-0027's prohibitions remain: no automatic push, no automatic merge,
  read-only default, narrow short-lived credentials, explicit audit, and a
  separate decision before enabling writes.

## Proposal

This is a proposal, not a decision. Implementation is kept narrow, default-off,
and gated by explicit configuration, gateway action policy, and operator
approval (or the explicit `create_draft_pr` Task intent); acceptance still
requires the real-environment checks in this ADR.

### 1. GitHub App, repository capability, and authorization

Use one GitHub App. Its permissions are:

| Permission | Level | Use |
| --- | --- | --- |
| Metadata | Read | Mandatory repository metadata |
| Contents | Read and write | Clone/fetch with a read token; push a task branch with a write token |
| Pull requests | Read and write | Read PR state; create or update the publication PR |
| Administration | Read only | Policy-verification token only; never included in clone, push, or PR tokens |

No `Workflows`, `Secrets`, or write-level `Administration` permission is
granted.

Repository capability is determined from the installation and the repository
state:

| Repository state | Capability |
| --- | --- |
| Installed with `Only select repositories` and selected | Editable; publication is possible after operator approval |
| Not selected and public | Read-only research clone without authentication |
| Not selected and private | Rejected; no clone and no tokens |

Task creation accepts an optional canonical URL
`https://github.com/<owner>/<repo>`. When omitted, the task runs in a
per-task workspace without cloning a repository and without GitHub tokens. When
present, the server resolves the repository through GitHub and checks the
deployment's authorized organization and installation set, the numeric GitHub
repository ID, the canonical owner/name, and the App's selected-repository
state. Rename, transfer, same-name recreation, identity mismatch, or an
unapproved installation fails closed.

The server fetches the repository's default branch at task creation and fixes
it for the task. The task branch is `home-agents/<task-id>`. A default-branch
change is detected and becomes a conflict requiring reapproval. There is no
client-selected base branch.

Workspace editing, builds, and tests inside the per-task workspace are allowed
even when the GitHub repository is read-only. Read-only repositories have no
push, pull-request, or publication path. A selected task whose installation is
removed, whose repository selection is removed, or whose organization
authorization is removed is stopped for execution, reading, and publication,
even if the repository is currently public. It is not silently downgraded to
an anonymous public research task; a new anonymous research task is required.
Conversely, an anonymous public research task never becomes editable merely
because the repository is later selected.

### 2. Credentials and broker separation

The App private key is delivered only to a dedicated broker systemd unit with a
separate user/unit and restricted Unix socket. The source is a runtime path
outside the Nix store, not a Nix path value or interpolated content. Prefer
`LoadCredentialEncrypted=` with tested TPM-backed provisioning and recovery;
otherwise use a root-owned `0400` source file with `LoadCredential=`. The
broker reads only `$CREDENTIALS_DIRECTORY`. The key, App JWT, and installation
tokens never appear in environment variables, arguments, generated unit files,
workspace, runner environment, logs, or audit records.

The API and runner cannot read the broker key, the broker socket, or another
task's workspace. The broker independently enforces repository capability,
installation identity, approval, snapshot, ref, and policy checks instead of
trusting the API. Runner isolation also prohibits access to broker operator
sockets, systemd credentials, host Git credentials, and the host SSH agent.

Tokens are minted per operation and restricted to the target repository with
`repository_ids` or equivalent repository identity:

| Operation | Minimal token permission |
| --- | --- |
| Clone or fetch | `Contents: Read` |
| Branch push | `Contents: Write` |
| PR create or update | `Pull requests: Write` |
| PR state reconciliation | `Pull requests: Read` |
| Ruleset and protection verification | `Administration: Read`, target repository only |

Every token's expiry, repository scope, and granted permission is checked
before use. Token lifecycle, rotation, revocation, and compromise handling are
fixed requirements: rotation requires an explicit broker restart (a reload does
not refresh systemd credentials), validation of the new key before revoking the
old key, and an incident procedure that stops publication, revokes App keys and
outstanding tokens, invalidates approvals, and writes an audit event.

### 3. Publication request and operator approval

Publication is not automatic except for the explicit Task `publication.mode = "create_draft_pr"` opt-in, which auto-approves only its own persisted automatic publication subject to gateway policy; manual publication, merge, and update require operator approval and merge is never automatic. The manual requester path is:

- `POST /v1/tasks/{task_id}/publications`
- MCP `request_publication(task_id)`

The request body is empty or a strictly empty object. Unknown fields are
rejected. The requester cannot supply title, body, commit message, branch,
base, SHA, or approval data. An in-progress request for the same task is not
duplicated, and publication state transitions are serialized. A success
request captures and materializes an immutable workspace snapshot under the
task workspace lock and creates a pending publication attempt; commit
construction from that immutable snapshot runs asynchronously in the broker
and must complete before the attempt becomes approvable. An interrupted snapshot
capture fails closed instead of recapturing the live workspace; commit
preparation resumes from the immutable snapshot after restart. It does not
write to GitHub.

Human approval and rejection are available only through an operator CLI or
operator socket authenticated directly to the broker. A web UI approval
surface, when added later, calls the same broker approval boundary and is not
written by the API itself. API, MCP, and the task agent cannot create or
consume approval.

The broker owns the approval store. The operator view shows the broker-generated
diff (an API- or agent-supplied diff is untrusted), repository, branch, base,
parent and merge-base SHAs, and snapshot digest. Approval binds:

- operation and idempotency IDs;
- repository and installation IDs;
- task and attempt IDs;
- destination branch, base SHA, parent SHA, merge-base SHA, and expected old
  remote SHA or absence;
- permitted write phases, snapshot digest, payload hashes, and expiry.

The broker atomically consumes the single-use approval and creates a durable
publication attempt before the first external write. An approval is not usable
for another snapshot or commit. A workspace mutation changes the snapshot
digest and invalidates approval. Only a succeeded, non-interrupted task with no
live runner is publishable. Locks are acquired in this order: task/workspace/
publication lock; verify runner absence, state, attempt, and authorization;
snapshot; verify approval; revalidate repository, installations, ref, and
policy; execute; persist; release. Resume, delete, and retention obey the same
lock rules.

#### Diffs and base advancement

Incremental diff means previous published tree to proposed tree. PR diff means
the merge-base of current base and proposed head to proposed tree, matching
GitHub's PR comparison semantics. The merge-base SHA is bound to approval.
Update approval presents both diffs.

Base advancement invalidates the approval and snapshot. The broker recomputes
ancestry, merge-base, both diffs, and mergeability, and requires fresh approval.
No automatic rebase, silent upstream incorporation, or upstream overwrite
occurs. For an update, the snapshot is always built against the last published
tree and the commit parent remains the last published SHA; upstream changes are
never included in the agent commit. For a first publication, the snapshot is a
change set relative to the approved base SHA; if the base advances before the
first push, the old workspace is not overlaid on the new base, and a new
task/workspace initialized from the current base is required (or a separate
explicit rebase decision with conflict checks). Ambiguous ancestry or merge
conflicts become `publication_conflict` and are not automatically resolved.

#### Fixed commit and pull-request payloads

Prompts and diffs are not summarized into commit or PR text, to avoid secret
leakage, unintended mentions, automatic issue closing, and Markdown injection.

```text
Commit: home-agents: publish task <task-id> revision <n>
PR title: home-agents: task <task-id>
PR body:
Changes submitted through home-agents.
Task: <task-id>
Review the changes before merging.
```

`<task-id>` is a server-generated opaque ID; `n` is a broker-managed integer.
The initial publication creates a draft PR. Updates add a commit to the
existing branch only and do not modify title, body, or draft state, so operator
edits on GitHub are not overwritten. Initial approval covers the exact commit
and PR-creation payload; update approval covers the commit and the target PR's
identity and expected head/base. The broker does not merge, mark ready for
review, request reviewers, or change labels. Read-only Task checkout of an existing PR branch is resolved through the
read-only gateway contract without operator approval. Operator-approved merge
and existing-PR update are a separate extension described in §4.1; they are
implemented behind gateway action policy as gated prototypes, not as an
Accepted decision.

### 4. Branch, ref, PR, and race handling

One task has one branch and one PR. The branch is `home-agents/<task-id>`; the
base is the task's fixed default branch. A branch colliding with the base or
default branch is rejected. The first push requires the branch to be absent;
updates require the expected old remote SHA to equal the last broker-recorded
SHA. Use a server-enforced atomic compare-and-swap on the exact expected old
OID, including zero/absence for creation, plus an independent fast-forward
check. Do not rely on a client-side lease or on a GitHub REST `force: false`
flag alone; if the chosen transport cannot enforce expected-old identity,
refuse the update. Reject other refs, tags, deletion, force push, and
divergence.

Before and after PR creation and update pushes, verify the known PR ID (required
for updates), open state, head/base repository and ref, expected head SHA,
creator equal to the App/bot identity, and approved payload. A closed, merged,
retargeted, mismatched, or externally moved PR becomes `publication_conflict`,
blocks further publication, and requires operator reconciliation. PR lookup
also checks repository IDs, refs, expected SHA, creator, and operation marker;
ambiguous matches are rejected and a known PR ID is preferred. A closed or
merged PR or a deleted branch requires a new task.

Base SHA is verified before and after each external write. If a base change is
detected after a side effect, persist the exact branch/PR state, transition to
`publication_conflict`, forbid further writes, and require fresh approval; never
auto-rollback. Multi-ref TOCTOU between final verification and GitHub writes is
explicitly documented in this ADR.

After a write succeeds, persist the approval and exact intended operation
beforehand and keep a `post_write_verification_pending` state (or document that
the existing recovery state covers it) until post-write verification finishes.
No subsequent write is allowed during that state. On restart, API failure,
authentication loss, or broker crash, perform read-only reconciliation of the
side effect and base SHA. Mismatch becomes `publication_conflict`; inability to
verify leaves the operation blocked for operator reconciliation. Existing
no-write-retry and unknown-outcome rules apply.

Publication attempt records include operation/idempotency key, approval ID,
snapshot digest, expected old SHA, intended commit/tree SHA, phase, PR
ID/number, and sanitized error. An unknown push or PR result is queried before
retry; an inconclusive lookup stays blocked and never triggers a blind retry or
duplicate PR. If push succeeded before a later PR phase loses authorization,
keep `pushed_pending_approval` and require fresh approval for the PR phase.
Recovery may use available authorized read credentials without new write
authorization and may resume only the exact operation and phases with the
immutable snapshot/commit after renewed checks. Approvals cannot be reused.

### Addendum: public-read-only broker mode

The broker may run without GitHub App credentials when configured explicitly as
`public-read-only`. In that mode, canonical public GitHub repository URLs are
resolved through unauthenticated GitHub API reads, checked out anonymously as
read-only bindings, and revalidated with fail-closed identity/visibility checks.
Private or missing repositories, API rate limits, and errors are denied without
falling back to credentials. No App JWT, installation token, private key loader,
operator socket, or publication preparation worker is initialized; publication,
inclusion, approval, push, PR creation, and operator mutations are rejected.
Existing editable bindings or pending publication records from GitHub App mode
do not regain write authority. This mode follows ADR-0011's public read-only
boundary and ADR-0027's default read-only policy; publication is disabled in
public-read-only mode, and read-only does not make untrusted repository code
safe on the trusted local runner.

### 4.1 Existing pull-request tasks and operator-approved merge (proposed extension)

This section is a proposed extension with prototype implementations now present:
the broker supports read-only existing-PR Task checkout/inspection without
operator approval, plus typed merge and existing-PR update paths behind
deployment/gateway action policy and operator approval. Their use remains
policy-gated and default-off; the runtime prototype implements them behind
gateway action policy, while ADR-0033 and ADR-0034 remain Proposed and the
gateway policy and negative tests below still require acceptance.

- **Read-only PR Task first.** Task creation may reference an existing pull
  request only through a gateway-mediated contract that fixes the immutable
  repository ID, PR number, base SHA, and head SHA. The workspace receives a
  read-only checkout and PR metadata/CI results through typed gateway
  operations; no GitHub credential enters the workspace. PR metadata, check
  results, and logs are observations for the Task, not authorization.
- **Gateway as final authorization point.** Whether a repository, ref, PR, or
  operation is permitted is decided by configurable gateway policy, not by
  home-agents path checks or branch naming hardcodes. Home-agents keeps snapshot
  identity, path normalization, content identity, approval lifecycle, and
  reconciliation invariants; permission checks there are removed only after
  the gateway enforces the equivalent rule on every write path. Workflow-path
  prohibition must be enforced by the gateway over actual changed files on
  every write path; relying only on GitHub App permissions is insufficient.
  Workflow updates remain out of scope for this extension.
- **Operator-approved merge, never automatic.** Merging an existing PR requires
  a fresh single-use operator approval bound to immutable repository ID, PR
  number, head repository ID, head SHA, base ref, base SHA, operation, and merge
  method. The gateway independently fetches PR state, mergeability, and required
  check results from GitHub for that exact head SHA; unknown, incomplete,
  failed, stale, or wrongly scoped checks deny the merge. It revalidates
  immediately before calling GitHub, passes the expected head SHA to the merge
  API, rejects admin/ruleset bypass, and treats any base movement or head change
  as invalidating approval. GitHub's merge API does not make base movement or
  CI changes atomic; without rulesets, that residual TOCTOU risk and the need
  to re-evaluate on base change must be documented. Approval cannot be reused
  for another PR, repository, SHA, or operation.
- **Conflict and CI fixes.** A Task may fix conflicts or CI failures either by
  creating a replacement PR through the existing draft-PR publication path
  or, if separately enabled, by a normal push to the existing PR head restricted
  to the allowed repository and bot-owned branch. Existing-PR head updates use
  an expected-old-SHA compare-and-swap and fast-forward check, forbid force
  push and direct default-branch pushes, require explicit operator approval,
  and reconcile ambiguous upstream outcomes before retry. Do not add a generic
  GitHub API proxy, custom policy language, or general capability platform.
- **Staged enablement and acceptance tests.** Enable in order: (1) read-only PR
  Task checkout and metadata/CI access; (2) configurable gateway operation
  allowlist with deny tests; (3) operator-approved merge with SHA/CI/base
  revalidation, first verified on one non-conflicting library-update PR; (4)
  limited existing-PR head updates if needed. Required negative tests include:
  a broker request for a disallowed operation is rejected by the gateway;
  head/base changes after approval; failing/pending/missing checks; workflow
  changes in an existing PR; replayed, concurrent, or cross-repository/PR
  approvals; and ambiguous upstream state after a successful write. Enabling
  merge requires revisiting the ruleset assumptions in §6 rather than granting
  the App an admin bypass.
- **Interim co-located deployment.** A co-located gateway used as an
  intermediate step is acceptable only under the explicit scope and hardening
  conditions in ADR-0034 ("Interim co-located operation"). It remains a
  temporary reduced-assurance deployment, not `isolated-production`; the first
  merge verification stays limited to a single simple library-update PR before
  broader enablement.

### 5. Snapshot, files, and GitHub Actions boundary

The broker ignores the workspace `.git` directory and never trusts workspace
Git config, hooks, refs, objects, index, or `.gitignore` as publication
authority. It builds a fresh commit on the required parent from a validated
working-tree snapshot. Only changes or deletions of files tracked in the
trusted parent tree and new files explicitly included in an inclusion manifest
or individually approved are candidates. `.gitignore` and the agent Git index
never authorize inclusion. Every added, modified, deleted, or renamed file is
listed with path, hash, and executable mode in the approval diff and must match
the pushed tree.

An isolated workspace filesystem or equivalent hardlink protection is required.
Reject hardlinks (`nlink > 1`), symlinks, special files, nested `.git` or
nested repositories, submodules/gitlinks, traversal or outside-workspace
references, and invalid paths. In the initial implementation a write-enabled
repository must contain no symlink, submodule, or nested repository anywhere in
the trusted base tree or snapshot; otherwise publication is disabled for that
repository. Existing `.github/workflows/**` files are inherited unchanged from
the trusted parent tree; any addition, modification, deletion, or rename there
is rejected.

Use descriptor-relative no-follow traversal to read regular files from opened
file descriptors, and materialize an immutable broker-owned snapshot before
hashing. Include canonical paths and executable mode in digest, diff, and tree.
Enforce file-count, per-file, total-size, and path-length limits, plus a secret
path denylist and scanning as defense in depth. Credentialed Git never runs in
the agent-controlled workspace; the broker uses a clean temporary repository
with system/global/local config and hooks disabled and the configured canonical
URL and ref only.

A repository is not publication-eligible merely because `.github/workflows/**`
is unchanged: existing workflows can run modified build scripts, local actions,
or dependency configuration. Workflows triggered by broker pushes or PRs,
including local/composite actions and indirect downstream workflows, must treat
submitted code as untrusted: no secrets or privileged tokens exposed to
submitted code, isolated ephemeral runners with no persistent state, and no
privileged downstream path. Draft PRs are not a security boundary. Disable
publication for repositories where these conditions cannot be established.

### 6. Rulesets, merge control, and policy verification

Under the base scope of this proposal, the broker never merges automatically;
the separate operator-approved merge extension in §4.1 is implemented only
behind explicit gateway action policy and fresh approval, remains default-off,
and requires acceptance that revisits these ruleset assumptions so any permitted
merge path is compatible with GitHub-side enforcement and does not rely on a
bypass. Publication requires verified
GitHub-side controls for every target repository:

- base/default branch rules deny the App all update and merge paths, including
  when normal merge conditions would otherwise be satisfied;
- force-push and branch-deletion prohibitions have no App bypass;
- `home-agents/**` restrict-updates may have a scoped exception only for the App
  to update task branches, and only if the supported GitHub plan/feature allows
  it without weakening base protection, force-push, or deletion rules;
- the namespace exception and the force-push/deletion prohibitions are separate
  rulesets so a bypass actor on one cannot weaken the other;
- the App is not a bypass actor for base/default, force-push, or deletion
  protections; `Contents: Write` can act on arbitrary branches and tags, so
  constraints and residual risk for refs outside the task namespace are
  documented;
- real-environment acceptance tests verify the effective behavior, including
  that a scoped namespace exception does not weaken base protection or
  deletion/force-push rules.

The App has only `Administration: Read` for policy verification, and the
verification token is restricted to the target repository. A separate trusted
provisioning/verification path uses it to inspect repository/organization
rulesets, legacy branch protection, enforcement, and bypass actors. Missing
information, API errors, unsupported rule types, or inability to verify fail
closed; lack of read visibility is never interpreted as “no bypass.” The App's
own API verification is not an independent security boundary; GitHub-side
enforcement is the boundary, and the API check detects misconfiguration. If
effective control cannot be verified, write publication is denied/default-off
for that repository. Before every external write, query the latest effective policy
through this path with no cached verification for writes. If verification and
the GitHub write cannot be atomic, the TOCTOU residual risk is documented and
the broker still blocks on inability to verify.

### 7. Revocation, network, and audit

Bounded authorization leases apply to running tasks and streams. Revalidate the
deployment's organization/installation authorization, selected-repository
state, App installation suspension/removal, and principal/session status on
refresh. Denial stops affected tasks, closes affected log/workspace/artifact
streams and pending requests, invalidates approvals, and blocks retained access.
Fail closed when authorization cannot be refreshed beyond the TTL. Every
polling/read endpoint reauthorizes. Already-read data cannot be revoked.

Single-App revocation impacts are:

| Revocation | Read / execution | Publication |
| --- | --- | --- |
| App installation removed or suspended | Stop | Forbidden |
| Repository selection removed | Stop | Forbidden |
| Organization authorization removed | Stop | Forbidden |
| Approval expired | Existing task unaffected | Forbidden until fresh approval |

Private GitHub-backed execution is disabled by default until the nspawn runner
and egress isolation exist and a model-provider data policy is approved (M4 or
an approved equivalent). The local-runner exception applies only to already
accepted trusted local workspaces, not to cloned private GitHub repositories,
unless a separate trusted-local exception ADR is accepted. A runner cannot
reach broker sockets, systemd credentials, other task workspaces, host Git
credentials, or the host SSH agent. Private workspace, log, and artifact
retention/deletion rules are documented; local cleanup never deletes remote
branches or PRs.

The broker keeps append-only audit records inaccessible to the agent and
workspace API. Records include authenticated requester IDs, operator IDs,
approval/consumption/revocation times, repository/App/installation IDs, snapshot
digests, every external operation result, and recovery/reconciliation results;
no tokens, keys, or secrets appear. The audit path is explicit as required by
ADR-0027.

### 8. ADR relationships and rollout

ADR-0011's egress principle remains: the broker is the controlled GitHub egress
path and the task never receives GitHub credentials. ADR-0004's
credential-delivery mechanism is amended to host-broker delivery rather than
container/egress-proxy injection. ADR-0027's prohibitions remain, except that
this ADR proposes a narrow operator-approved broker publication path plus the
explicit `create_draft_pr` Task flow. Runtime availability is default-off and
requires explicit broker enablement, gateway policy, and operator approval
apart from that explicit Task flow; this ADR remains Proposed and the runtime
implementation does not mark the decision Accepted.

The staged rollout described here was: (1) private read-only/public research
clone and task repository resolution, publication still disabled; (2) broker
publication with operator approval, real-environment ruleset acceptance tests,
and an explicit enablement decision; (3) optional operator web UI calling the
same broker approval boundary and PR status/review loop integration. The
current implementation consolidates broker access through the external gateway
(ADR-0034) and keeps the runtime default-off; stage (2) remains pending
acceptance.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Manually issued PAT or fine-grained token | Familiar, but requires manual token issuance, scoping, rotation, and storage; rejected by user |
| Separate read and write GitHub Apps | Stronger blast-radius separation, but user wants one App; selected-repository scope and organization authorization limit the risk |
| Let the agent push directly with a token in the container | Simplest implementation, but exposes credentials to untrusted code and cannot enforce branch/approval boundaries outside the agent; rejected |
| Inject a token through the future egress proxy | Fits container egress, but leaves token exfiltration and branch-policy enforcement hard and still needs an approval/broker layer |
| Use 1Password at broker runtime | Avoids a key file, but gives the broker broader vault authentication capability; kept optional for operator provisioning/escrow only |
| Plain broker-readable private-key file | Simple, but lacks unit-scoped credential delivery; systemd credentials narrow exposure |
| Automatic push/PR on task success | Matches some agent products, but violates ADR-0027's human approval and explicit decision boundary; rejected |
| Automatic broker merge or merge without fresh operator approval | Rejected; ordinary human-controlled merge remains required. A separate operator-approved merge extension is proposed in §4.1 only after ADR revision and negative tests |

## Consequences

- Selected repositories can be cloned privately and published to task branches
  after operator approval; unselected private repositories cannot be cloned and
  unselected public repositories remain read-only research clones.
- The single App key can mint tokens across all installations of that App. The
  selected-repository installation, deployment-wide organization authorization,
  broker policy checks, systemd credential isolation, and GitHub-side rulesets
  are all required to bound that blast radius.
- The broker becomes a dedicated, security-sensitive service and adds durable
  publication attempts, approval storage, snapshot storage, audit records, and
  reconciliation state.
- Runtime GitHub writes are default-off (`githubBroker.enable = false`) while
  this ADR is Proposed. When explicitly configured, the gateway-backed broker
  implements operator-approved publication/merge/update and explicit Task
  `create_draft_pr` draft-PR publication; merge is never automatic and manual
  publications still require operator approval.
- Workspace edits and local verification remain available for read-only
  repositories, but cannot be pushed or published.
- Real GitHub API visibility, ruleset enforcement, plan limitations, and egress
  isolation remain acceptance prerequisites; this ADR does not claim they are
  verified.
- The repository access contract changes from allowlist IDs plus
  `research_repository` to an optional canonical repository URL plus
  deployment-wide organization/installation configuration.

## Open questions

- Which GitHub plans and organizations support the required scoped
  `home-agents/**` ruleset, non-bypassable force-push/deletion rules, effective
  bypass visibility, and merge denial by the App? Write/merge policy remains
  denied or default-off for any repository whose real-environment acceptance
  test cannot confirm them.
- What are the concrete TTL, lease, snapshot-size, file-count, and total-size
  limits for a personal deployment? These are configuration values and do not
  block the design.
- Which nspawn/egress isolation implementation and model-provider data policy
  will be accepted for private GitHub-backed execution? Until then, only
  trusted local workspaces may use the local-runner exception.

## References

- ADR-0002, HTTP API and MCP contract
- ADR-0004, GitHub token and resource defaults
- ADR-0005, Pi invocation contract
- ADR-0006, Container launch method
- ADR-0008, Task egress isolation
- ADR-0011, Repository access boundary
- ADR-0022, nspawn resume lifecycle and retention
- ADR-0027, Security-first scope decisions
- ADR-0029, Web workspace editing
- ADR-0031, Web chat logs and model override
- `docs/implementation-plan.md`
