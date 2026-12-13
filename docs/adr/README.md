# Architecture Decision Records

This directory records design decisions for inner-loop. Per the implementation brief, proposals and decisions must not be mixed.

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
| [0001](./0001-task-state-machine.md) | Task state machine | Proposed | Pre-holiday / (e) |
| [0002](./0002-http-mcp-contract.md) | HTTP API and MCP contract | Proposed | Pre-holiday / (a) |
| [0003](./0003-build-toolchain.md) | Build and toolchain | Proposed | Pre-holiday / (a) |
| [0004](./0004-github-token-and-resource-defaults.md) | GitHub token and resource defaults | Proposed | Pre-holiday / (b)(d) |
| [0005](./0005-pi-invocation.md) | Pi invocation contract | Proposed | (a) / M1-0 |
| [0006](./0006-container-launch-method.md) | Container launch method | Proposed | (b) |
| [0007](./0007-remote-mcp-authentication.md) | Remote MCP authentication boundary | Proposed | (c) |
| [0008](./0008-egress-isolation.md) | Task egress isolation | Proposed | (d) |
| [0009](./0009-metadata-and-log-storage.md) | Metadata and log storage | Proposed | (e) |
| [0010](./0010-pi-optchat-evaluation.md) | pi-optchat evaluation | Proposed | (g) |
| [0011](./0011-repository-access-boundary.md) | Repository access boundary | Proposed | Repository preparation |
| [0012](./0012-session-identity.md) | Session identity and read boundary | Accepted | (e) |
| [0013](./0013-startup-restart-policy.md) | Startup restart policy | Accepted | (e) |
| [0014](./0014-web-ui-first-slice.md) | Web UI first slice | Proposed | (f) |
| [0015](./0015-web-session-list.md) | Web session list | Proposed | (f) |
| [0016](./0016-web-task-logs.md) | Web task logs | Proposed | (f) |
| [0017](./0017-web-task-cancel.md) | Web task cancellation | Proposed | (f) |
| [0018](./0018-web-task-resume.md) | Web task resume | Accepted | (f) |
| [0019](./0019-web-task-creation.md) | Web task creation | Accepted | (f) |
| [0020](./0020-elm-client-generation-evaluation.md) | Elm client generation evaluation | Proposed | (f) |
| [0021](./0021-nspawn-resume-spike.md) | nspawn resume spike | Proposed | (e) |
| [0022](./0022-nspawn-resume-lifecycle.md) | nspawn resume lifecycle and retention | Proposed | (e) |
| [0023](./0023-retention-cleanup-dry-run.md) | Retention cleanup dry run | Proposed | (e) |
| [0024](./0024-retention-deletion-records.md) | Retention deletion records and resume blocking | Proposed | M5 retention |
| [0025](./0025-operator-retention-deletion.md) | Operator retention deletion command | Proposed | M5 retention |
| [0026](./0026-failed-retention-recovery.md) | Failed retention recovery | Proposed | M5 retention |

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
