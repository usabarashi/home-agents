# ADR-0027: Security-first scope decisions

- Status: **Accepted**
- Date: 2026-12-13
- Source: ADR status review and security-first advisor review
- Deciders: User (security-first scope decision)

## Context

Most implemented behavior was still described by `Proposed` ADRs, so readers
could not tell whether a document was an unconfirmed option or the current
operating contract. At the same time, several open items concerned irreversible
or externally visible behavior: task-ID reuse, automatic deletion, runtime
instruction injection, credentials, and public CI runners. Leaving those as
implicit defaults makes the system harder to audit than making an explicit
security-first decision.

## Decision

### 1. Public release gate

The self-hosted runner must be restricted to trusted workflows and refs before
this repository becomes public. A workflow `if` condition is not access control
because a pull request can change the workflow itself. If the runner group
cannot be restricted, remove this repository's access to the self-hosted runner
instead. Until the restriction is verified by the administrator, the repository
must remain private.

Accepting this ADR records the policy. It does not verify the external GitHub
setting.

### 2. Task identity

Never intentionally reuse a task ID after deletion, retention recovery, or a
failed task. The current generator derives IDs from a process-local counter and
timestamp and checks only the live task store. The nspawn helper now rejects a
fresh start when a retention record exists for the task ID. The local runner
has no retention namespace, and a future explicit-ID creation path must still
reject an ID with a retention record or any retained artifact. Until every
creation path enforces that check, non-reuse remains a policy as well as a
partial invariant.

### 3. Automatic retention deletion

TTL is a candidate filter only. Do not delete automatically when a TTL expires.
Deletion remains a single-task operator command with an explicit generation and
confirmation.

### 4. Reconciliation

A claimed, started, or otherwise ambiguous task is reconciled manually. Do not
relaunch it automatically. The operator must stop or confirm the old process,
verify that no writer remains, record the reason, and move the attempt to a
failed terminal state. Re-execution is a new task or an explicit resume after
the old writer is proven gone.

### 5. Audit

Record security-relevant operations in a local append-only audit stream
separate from task logs. Start with a 90-day retention period. If the start
record for a destructive operation cannot be persisted, refuse the operation.
A result-record failure leaves a visible investigation marker.

Audit records include the actor that can be identified, time, operation, target
IDs, reason, operation ID, start, and result. They must not include credentials,
authorization headers, full prompts, full model output, or file contents.

A local file is not a tamper-proof audit trail. It is an implementation boundary
that can be replaced by an off-host sink later.

The CLI now writes a local audit start record and refuses destructive work when
it cannot be persisted. Acceptance remains a design decision, not authorization
for production use: deployment verification of the audit path and retention is
still required.

### 6. Web and instruction surface

Use polling for log updates. Do not add SSE now.

Do not add a runtime additional-instruction API. Use a new task or the explicit
resume path when a new instruction is required. This is superseded for
terminal-task follow-ups by ADR-0028; live steering of a running task remains
prohibited.

### 7. Local persistence and external stores

SQLite plus local JSONL logs are the accepted store for the current
single-host deployment. nixpkgs `haskellPackages` is the accepted build
toolchain; `haskell.nix` is evaluated but not adopted. Cloud Logging, GCS, Firestore, managed volumes, and
hosted `Store` implementations are deferred. They require a separate decision
about credentials, tenancy, data classification, and failure behavior.

### 8. GitHub writes

Automatic branch push and repository writes remain disabled. The default is
read-only repository access with human-controlled merges. Enabling writes
requires a separate decision with a narrow token scope, short lifetime, and an
explicit audit path.

### 9. Module boundaries

`API.hs` and `Cleanup.hs` are not split as a standalone refactor. Split them
during the next relevant feature change so authorization, deletion, and
recovery behavior are re-tested with the change rather than in a large
behavior-neutral rewrite.

### 10. ADR status review

The following ADRs are accepted as the current operating contract, subject to
the scope limits above:

- 0001, 0002, 0003, 0004, 0005, 0006, 0009, 0011, 0014, 0015, 0016, 0017,
  0022, 0023, 0024, 0025, 0026.

ADR-0010 and ADR-0020 are rejected for adoption. Their evaluations remain
recorded, but `pi-optchat` and generated Elm clients are not adopted. ADR-0021
is superseded by ADR-0022.

ADR-0007 and ADR-0008 remain Proposed because they depend on infrastructure-owned
ingress authentication and egress enforcement that cannot be verified in the
current environment.

## Implementation status (later)

The security-first decisions above remain the default posture. Later explicit
requests implemented GitHub write paths behind default-off configuration:
`githubBroker.enable = false` by default, `public-read-only` anonymous access,
and `gateway-publication` through the external credential gateway (ADR-0033 /
ADR-0034). Manual publication, merge, and existing-PR updates require operator
approval, gateway action policy, and (for merge/update) additional policy;
merge is never automatic. An explicit Task `publication.mode =
"create_draft_pr"` intent auto-approves only its own persisted automatic
publication after success. The legacy local GitHub App broker mode was removed,
so home-agents no longer holds GitHub App keys. Automatic TTL deletion, hosted
stores, and production audit verification remain as stated above.

## Consequences

- Implemented behavior and the documented contract now agree for the accepted
  ADRs.
- The policy prohibits intentional ID reuse, automatic deletion, runtime
  instruction injection, background writes, and external stores. Current
  enforcement covers live task-store collisions and nspawn fresh starts with a
  retention record; local creation does not check retained artifacts.
- The public-release gate depends on an external GitHub runner-group setting;
  this repository cannot complete it.
- The local audit start/result path is implemented for CLI deletion and
  recovery; retention pruning is implemented as an explicit operator command
  with a recovery backup. Deployment verification remains.
- A manual reconciliation runbook and a local `home-agents-reconcile` command
  are implemented. The command only accepts the retained `queued`/
  `resume_launch` attempt under the metadata lock; proving the old writer is
  gone remains an operator prerequisite.
- Infrastructure-owned ingress authentication and egress isolation remain the
  only open decisions in this set.

## Addendum: audit retention pruning

`audit-prune` is a separate destructive command, not an automatic TTL job. It
requires an explicit cutoff, an operator, and a matching confirmation. It keeps
the audit start/result contract: a start event is appended before the rewrite,
and a failed result remains as an investigation marker.

The rewrite is in place under the exclusive audit lock, so the append path and
the prune path cannot overlap. The original bytes are written to a recovery
backup first. A failed rewrite attempts to restore the original bytes. After a successful rewrite or restoration, the backup is unlinked and the
directory is synchronized. If restoration or unlinking fails, the backup
remains and subsequent audit appends fail with `backup_exists`. If directory
synchronization fails after unlinking, the command reports an error because
removal durability cannot be guaranteed. A retained backup prevents any event
after the recovery point from being lost. A retained backup can also
prevent the failed-result event from being appended; the start event and the
backup are then the visible investigation markers. Future cutoffs are rejected.
The local file is still not a tamper-proof audit trail.

## References

- `docs/development.md`, self-hosted runner warning
- ADR-0004, resource and GitHub-token boundary
- ADR-0006, container launch method
- ADR-0009, metadata and log storage
- ADR-0011, repository access boundary
- ADR-0022, nspawn resume lifecycle
- ADR-0023 through ADR-0026, retention cleanup, deletion, and recovery
