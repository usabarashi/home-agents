# Architecture Decision Records

This directory records design decisions for home-agents. Per the implementation brief, proposals and decisions must not be mixed.

## Status

| Status | Meaning |
| --- | --- |
| `Proposed` | A proposal. Not confirmed by the user. Implementation may depend on it, but it is still not a decision |
| `Accepted` | Confirmed by the user |
| `Rejected` | Not adopted |
| `Superseded` | Replaced by another ADR. The replacement is named |

- Items the source memo marks as undecided, under consideration, or needing confirmation must not become `Accepted` here.
- If temporary implementation is necessary, state "temporary" and "not a decision" in the ADR and in code comments.
- To change a decision, do not rewrite the old ADR. Add a new ADR or mark the old one `Superseded`.

## Index

| Number | Title | Status | Phase |
| --- | --- | --- | --- |
| [0001](./0001-task-state-machine.md) | Task state machine | Accepted | Pre-holiday / (e) |
| [0002](./0002-http-mcp-contract.md) | HTTP API and MCP contract | Accepted | Pre-holiday / (a) |
| [0003](./0003-build-toolchain.md) | Build and toolchain | Accepted | Pre-holiday / (a) |
| [0004](./0004-github-token-and-resource-defaults.md) | GitHub token and resource defaults | Accepted | Pre-holiday / (b)(d) |
| [0005](./0005-pi-invocation.md) | Pi invocation contract | Accepted | (a) / M1-0 |
| [0006](./0006-container-launch-method.md) | Container launch method | Accepted | (b) |
| [0007](./0007-remote-mcp-authentication.md) | Remote MCP authentication boundary | Proposed | (c) |
| [0008](./0008-egress-isolation.md) | Task egress isolation | Proposed | (d) |
| [0009](./0009-metadata-and-log-storage.md) | Metadata and log storage | Accepted | (e) |
| [0010](./0010-pi-optchat-evaluation.md) | pi-optchat evaluation | Rejected | (g) |
| [0011](./0011-repository-access-boundary.md) | Repository access boundary | Accepted | Repository preparation |
| [0012](./0012-session-identity.md) | Session identity and read boundary | Accepted | (e) |
| [0013](./0013-startup-restart-policy.md) | Startup restart policy | Accepted | (e) |
| [0014](./0014-web-ui-first-slice.md) | Web UI first slice | Accepted | (f) |
| [0015](./0015-web-session-list.md) | Web session list | Accepted | (f) |
| [0016](./0016-web-task-logs.md) | Web task logs | Accepted | (f) |
| [0017](./0017-web-task-cancel.md) | Web task cancellation | Accepted | (f) |
| [0018](./0018-web-task-resume.md) | Web task resume | Accepted | (f) |
| [0019](./0019-web-task-creation.md) | Web task creation | Accepted | (f) |
| [0020](./0020-elm-client-generation-evaluation.md) | Elm client generation evaluation | Rejected | (f) |
| [0021](./0021-nspawn-resume-spike.md) | nspawn resume spike | Superseded | (e) |
| [0022](./0022-nspawn-resume-lifecycle.md) | nspawn resume lifecycle and retention | Accepted | (e) |
| [0023](./0023-retention-cleanup-dry-run.md) | Retention cleanup dry run | Accepted | (e) |
| [0024](./0024-retention-deletion-records.md) | Retention deletion records and resume blocking | Accepted | M5 retention |
| [0025](./0025-operator-retention-deletion.md) | Operator retention deletion command | Accepted | M5 retention |
| [0026](./0026-failed-retention-recovery.md) | Failed retention recovery | Accepted | M5 retention |
| [0027](./0027-security-first-scope.md) | Security-first scope decisions | Accepted | Cross-phase |
| [0028](./0028-web-follow-up-instructions.md) | Web follow-up instructions | Accepted | (f) |
| [0029](./0029-web-workspace-editing.md) | Web workspace editing | Accepted | (f) |
| [0030](./0030-web-conversation-layout.md) | Web conversation layout | Accepted | (f) |
| [0031](./0031-web-chat-logs-and-model-override.md) | Web chat logs and model override | Accepted | (f) |
| [0032](./0032-web-task-urls.md) | Web task URLs | Accepted | (f) |
| [0033](./0033-github-app-write-broker.md) | GitHub App write broker and publication approval | Proposed | GitHub App integration |
| [0034](./0034-credential-aware-egress-and-trust-domains.md) | Credential-aware GitHub egress and independent trust domains | Proposed | GitHub App integration / infrastructure |

ADR-0027 records the security-first scope review. Accepted entries are the current operating contract within that scope. ADR-0007 and ADR-0008 remain Proposed because infrastructure-owned ingress authentication and egress enforcement cannot be verified in the current environment. ADR-0033 is Proposed; its implemented paths are a default-off (`githubBroker.enable = false`) public-read-only broker and a gateway-backed `gateway-publication` broker supporting PR Tasks, CI evidence, publication, operator-approved merge, and existing-PR updates behind explicit gateway action policy and operator approval. The explicit Task `publication.mode = "create_draft_pr"` flow auto-approves only its own persisted automatic publication; merge is never automatic. The legacy local GitHub App broker mode was removed from inner-loop; the gateway owns GitHub App credentials. ADR-0034 is Proposed and reconsiders GitHub credential custody and the egress boundary; its middleware-first, split-ready contract is consumed by inner-loop as an external gateway consumer mode and by the broker `gateway-publication` mode. A co-located Nginx/adapter prototype is implemented in the infrastructure repository with per-repository action policy (`read`, `create_draft_pr`, `merge_pull_request`, `update_pull_request_head`); the current deployment has not exercised a live merge and uses reduced policy where rulesets are absent. Runtime availability depends on explicit configuration and gateway policy, not on ADR acceptance; ADR-0033/0034 remain Proposed and their acceptance conditions and real-environment verification are still pending. Temporary co-located operation is bounded by the explicit scope and hardening conditions in ADR-0034; it does not claim isolated production or per-task isolation and carries documented residual shared-trust-domain and egress risks.

Add later ADRs when a phase needs them.

## Template

```markdown
# ADR-NNNN: Title

- Status: Proposed
- Date: YYYY-MM-DD
- Source: Section in the implementation brief or source memo
- Deciders: User (on acceptance)

## Context

## Confirmed constraints

Only facts settled by the brief or source memo. Do not infer.

## Proposal

State clearly that this is not a decision.

## Alternatives

## Consequences

## Open questions

## References
```
